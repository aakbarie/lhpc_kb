# Choosing the quoted sentence, offline, on the harder set.
#
#   Rscript eval/rerank/quote_lab.R
#
# For each answerable question: search (shipped options) picks the letters;
# the candidate sentences are those of the first letter's best three
# passages and the second letter's best two (as the quote box draws on).
# Then:
#   ceiling   how often any candidate sentence holds the answer (>= 60% of
#             the answer's words), which no scorer can beat;
#   scorers   how often each way of scoring puts such a sentence first.
# Sentence vectors from both embedding models are cached in
# eval/results/rerank/sentences.rds, so scorers can be tried quickly.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/search.R"))
qs <- utils::read.csv("eval/hard/questions.csv", colClasses = "character")
qs <- qs[qs$target != "NOT_IN_LETTERS", ]
idx <- apl_index()
invisible(search_letters("warm up", idx))
words_of <- function(x) setdiff(unique(tolower(unlist(strsplit(gsub("<[^>]+>", " ", x %||% ""), "[^A-Za-z0-9]+")))),
                                c("", "the", "and", "for", "that", "with", "this", "are", "must", "any", "its", "their", "all", "not", "from", "has", "have", "will", "shall", "may"))
gemma_model <- lane_model(idx$cfg, "gemma")
emb <- function(x, model = NULL, prefix = "") {
  if (!length(x)) return(matrix(numeric(), 0, 0))
  out <- lapply(split(x, ceiling(seq_along(x) / 64)), function(b) embed_question(paste0(prefix, b), idx$cfg, model))
  do.call(rbind, out)
}
cos <- function(m, v) as.numeric(m %*% v) / (sqrt(rowSums(m^2)) * sqrt(sum(v^2)))

cache_f <- "eval/results/rerank/sentences.rds"
if (file.exists(cache_f)) {
  S <- readRDS(cache_f)
} else {
  opts <- search_opts(excerpt = FALSE, w_title = 0, k_rrf = 10)
  S <- lapply(seq_len(nrow(qs)), function(i) {
    res <- search_letters(qs$input[i], idx, k = 8, opts = opts)
    L <- res$letters
    if (is.null(L) || !nrow(L)) return(NULL)
    norm <- normalize_question(clean_query(qs$input[i]), idx)$text
    # passages: letter 1's best 3, letter 2's best 2, by the main lane
    qv <- embed_question(norm, idx$cfg)[1, ]
    v <- vector_lane(idx, qv)
    v <- v[order(v$d), ]
    pick <- do.call(rbind, lapply(seq_len(min(2, nrow(L))), function(r) {
      x <- v[v$id == L$id[r], ][seq_len(if (r == 1) 3 else 2), ]
      x <- x[!is.na(x$id), ]
      if (nrow(x)) data.frame(rank = r, x[, c("id", "doc_id", "chunk_id", "page", "d")]) else NULL
    }))
    pick$text <- passage_text(idx, pick[, c("doc_id", "chunk_id")])
    sents <- do.call(rbind, lapply(seq_len(nrow(pick)), function(j) {
      g <- page_segments(pick$text[j], pick$page[j])
      do.call(rbind, lapply(seq_along(g$text), function(k) {
        s <- as.character(split_sentences(g$text[k]))
        if (!length(s)) return(NULL)
        data.frame(letter_rank = pick$rank[j], passage = j, passage_d = pick$d[j], id = pick$id[j],
                   page = g$page[k], pos = seq_along(s), sentence = s)
      }))
    }))
    sents <- sents[lengths(strsplit(sents$sentence, "\\s+")) >= 8, ]
    if (!nrow(sents)) return(NULL)
    # neighbours, for scoring a sentence in context
    sents$context <- vapply(seq_len(nrow(sents)), function(k) {
      same <- sents$passage == sents$passage[k] & abs(sents$pos - sents$pos[k]) <= 1
      paste(sents$sentence[same], collapse = " ")
    }, "")
    aw <- words_of(qs$answer_quote[i])
    sents$answers <- vapply(sents$sentence, function(s) length(aw) > 0 && mean(aw %in% words_of(s)) >= 0.6, TRUE)
    sents$answers_ctx <- vapply(sents$context, function(s) length(aw) > 0 && mean(aw %in% words_of(s)) >= 0.6, TRUE)
    list(id = qs$id[i], question = norm, type = qs$type[i],
         qv_nomic = qv, qv_gemma = embed_question(paste0(LANE_SPECS$gemma$query_prefix, norm), idx$cfg, gemma_model)[1, ],
         sents = sents,
         sv_nomic = emb(sents$sentence), sv_gemma = emb(sents$sentence, gemma_model, LANE_SPECS$gemma$doc_prefix),
         cv_nomic = emb(sents$context))
  })
  S <- Filter(Negate(is.null), S)
  saveRDS(S, cache_f)
}

lex <- function(q, s) { t <- unique(stem_terms(content_terms(q))); vapply(s, function(x) if (!length(t)) 0 else mean(t %in% stem_terms(content_terms(x))), 0) }
asks_number <- function(q) grepl("(?i)\\b(how (many|long|much|soon|often|quickly)|what (date|time|day|year|deadline|percent)|when|by when|deadline|within|days?|hours?|timeframe|time frame|percent|rate|amount|threshold|limit)\\b", q, perl = TRUE)
has_number <- function(s) grepl("(?i)\\b(\\d+|one|two|three|four|five|six|seven|ten|fourteen|thirty|sixty|ninety)\\b.{0,20}\\b(days?|hours?|months?|years?|weeks?|percent|%|business|calendar)|\\b(january|february|march|april|may|june|july|august|september|october|november|december)\\s+\\d|\\d+\\s*%|\\$\\s?\\d", s, perl = TRUE)

# A sentence's similarity averaged with its neighbours' (same passage), at
# no cost beyond the sentence vectors already computed.
nbr <- function(x, sem) vapply(seq_along(sem), function(k) {
  same <- x$sents$passage == x$sents$passage[k] & abs(x$sents$pos - x$sents$pos[k]) <= 1
  mean(sem[same])
}, 0)
scorers <- list(
  "sentence + neighbours, nomic"  = function(x) { e <- cos(x$sv_nomic, x$qv_nomic); e + nbr(x, e) + 0.3 * lex(x$question, x$sents$sentence) },
  "neighbours, both models + number" = function(x) { e <- cos(x$sv_nomic, x$qv_nomic) + cos(x$sv_gemma, x$qv_gemma)
                                      e + nbr(x, e) + 0.3 * lex(x$question, x$sents$sentence) + 0.15 * (asks_number(x$question) & has_number(x$sents$sentence)) },
  "nomic + 0.3 lexical (shipped)" = function(x) cos(x$sv_nomic, x$qv_nomic) + 0.3 * lex(x$question, x$sents$sentence),
  "gemma + 0.3 lexical"           = function(x) cos(x$sv_gemma, x$qv_gemma) + 0.3 * lex(x$question, x$sents$sentence),
  "nomic + gemma + 0.3 lexical"   = function(x) cos(x$sv_nomic, x$qv_nomic) + cos(x$sv_gemma, x$qv_gemma) + 0.3 * lex(x$question, x$sents$sentence),
  "nomic in context + 0.3 lex"    = function(x) cos(x$cv_nomic, x$qv_nomic) + 0.3 * lex(x$question, x$sents$context),
  "sentence + context, nomic"     = function(x) cos(x$sv_nomic, x$qv_nomic) + cos(x$cv_nomic, x$qv_nomic) + 0.3 * lex(x$question, x$sents$context),
  "shipped + number match"        = function(x) cos(x$sv_nomic, x$qv_nomic) + 0.3 * lex(x$question, x$sents$sentence) +
                                      0.1 * (asks_number(x$question) & has_number(x$sents$sentence)),
  "both models + context + number" = function(x) cos(x$sv_nomic, x$qv_nomic) + cos(x$sv_gemma, x$qv_gemma) + cos(x$cv_nomic, x$qv_nomic) +
                                      0.3 * lex(x$question, x$sents$context) + 0.15 * (asks_number(x$question) & has_number(x$sents$sentence)))
prefer_top <- function(f, w2 = 0.9) function(x) f(x) * ifelse(x$sents$letter_rank == 1, 1, w2)

n <- nrow(qs)
cat(sprintf("%d of %d questions have candidates. Ceiling (any candidate sentence holds the answer): %.2f; with its neighbours: %.2f\n",
            length(S), n, sum(vapply(S, function(x) any(x$sents$answers), TRUE)) / n,
            sum(vapply(S, function(x) any(x$sents$answers_ctx), TRUE)) / n))
cat(sprintf("Ceiling from the first letter's passages only: %.2f\n",
            sum(vapply(S, function(x) any(x$sents$answers[x$sents$letter_rank == 1]), TRUE)) / n))
rows <- lapply(names(scorers), function(nm) {
  r <- vapply(S, function(x) {
    s1 <- scorers[[nm]](x); s2 <- prefer_top(scorers[[nm]])(x)
    c(x$sents$answers[which.max(s1)], x$sents$answers_ctx[which.max(s1)], x$sents$answers[which.max(s2)], x$sents$answers_ctx[which.max(s2)])
  }, logical(4))
  data.frame(scorer = nm, `quote holds answer` = round(sum(r[1, ]) / n, 2), `with next sentence` = round(sum(r[2, ]) / n, 2),
             `top letter x0.9 others` = round(sum(r[3, ]) / n, 2), `... with next` = round(sum(r[4, ]) / n, 2), check.names = FALSE)
})
print(do.call(rbind, rows), row.names = FALSE)
