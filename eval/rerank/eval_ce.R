# Measure a cross-encoder reranker on top of search.
#
#   Rscript eval/rerank/eval_ce.R <set: hard|default> <scores.csv> [config]
#
# <scores.csv> is score_ce.py's output for that set's candidates
# (dump_candidates.R). For each question, search runs with `config` (see
# CONFIGS) and returns its first 30 letters; each letter's reranker score is
# its best passage's. Reported: search alone, the reranker alone over the
# first N letters, and the two fused by reciprocal rank at several weights.
# Also: how often the reranker's best passage of the target letter is on the
# target page (harder set), against search's own page choice.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/search.R"))
a <- commandArgs(TRUE)
set <- a[1] %||% "hard"; scores_f <- a[2]; config <- a[3] %||% "best"
CONFIGS <- list(
  shipped = list(),
  best = list(w_title = 0, vector_lanes = c("main", "gemma"), k_rrf = 20))
opts <- do.call(search_opts, c(CONFIGS[[config]], list(excerpt = FALSE)))

qs <- utils::read.csv(if (set == "hard") "eval/hard/questions.csv" else "eval/questions.csv", colClasses = "character")
qs <- qs[qs$target != "NOT_IN_LETTERS", ]
qs$targets <- lapply(qs$target, function(t) trimws(strsplit(t, ";")[[1]]))
lenient <- NULL
if (set == "hard") {
  J <- utils::read.csv("eval/hard/judgments.csv", colClasses = "character")
  lenient <- lapply(seq_len(nrow(qs)), function(i) unique(c(qs$targets[[i]], J$letter[J$id == qs$id[i] & J$verdict == "answers"])))
}
cand <- utils::read.csv(sprintf("eval/results/rerank/candidates-%s.csv", set), colClasses = c(qid = "character", id = "character"))
sc <- utils::read.csv(scores_f, colClasses = c(qid = "character"))
cand <- merge(cand[, c("qid", "doc_id", "chunk_id", "id", "page")], sc, by = c("qid", "doc_id", "chunk_id"))

idx <- apl_index()
invisible(search_letters("warm up", idx))
res <- lapply(qs$input, function(q) search_letters(q, idx, k = 30, opts = opts)$letters)
first <- lapply(res, function(l) l$id %||% character())
search_page <- vapply(seq_len(nrow(qs)), function(i) {
  l <- res[[i]]; j <- match(qs$targets[[i]][1], l$id)
  if (is.na(j)) NA else as.numeric(identical(as.integer(l$page[j]), as.integer(qs$page[i])))
}, 0)

score <- function(ids, tg) {
  r <- match(tg, ids)
  c(first = as.numeric(length(ids) && ids[1] %in% tg), top3 = as.numeric(any(!is.na(r) & r <= 3)),
    top8 = as.numeric(any(!is.na(r) & r <= 8)), mrr = if (all(is.na(r))) 0 else 1 / min(r, na.rm = TRUE))
}
rank_with <- function(i, n, w, k = 20) {
  ids <- first[[i]]
  if (!length(ids)) return(ids)
  head_ids <- utils::head(ids, n)
  c_i <- cand[cand$qid == qs$id[i] & cand$id %in% head_ids, ]
  ce <- tapply(c_i$score, c_i$id, max)
  ce <- ce[head_ids]; ce[is.na(ce)] <- -Inf; names(ce) <- head_ids
  ce_rank <- rank(-ce, ties.method = "first")
  s <- if (is.infinite(w)) -ce_rank else 1 / (k + seq_along(head_ids)) + w / (k + ce_rank)
  c(head_ids[order(-s)], ids[-seq_along(head_ids)])
}
variants <- list("search alone" = function(i) first[[i]])
for (n in c(10, 20, 30)) variants[[sprintf("reranker alone, first %d", n)]] <- local({ n <- n; function(i) rank_with(i, n, Inf) })
for (n in c(10, 20)) for (w in c(0.5, 1, 2)) variants[[sprintf("fused w %.1f, first %d", w, n)]] <- local({ n <- n; w <- w; function(i) rank_with(i, n, w) })

rows <- lapply(names(variants), function(v) {
  m <- t(vapply(seq_len(nrow(qs)), function(i) {
    ids <- variants[[v]](i)
    c(score(ids, qs$targets[[i]]), if (!is.null(lenient)) score(ids, lenient[[i]]) else rep(NA, 4))
  }, numeric(8)))
  cm <- round(colMeans(m), 2)
  data.frame(variant = v, first = cm[1], top3 = cm[2], top8 = cm[3], MRR = cm[4],
             `first (len)` = cm[5], `top3 (len)` = cm[6], check.names = FALSE)
})
cat(sprintf("\n%s set, %d questions, search config '%s'\n", set, nrow(qs), config))
print(do.call(rbind, rows), row.names = FALSE)

if (set == "hard") {
  # The page: the reranker's best passage of the target letter, against
  # the vector lane's best (what search links to now).
  pg <- vapply(seq_len(nrow(qs)), function(i) {
    c_i <- cand[cand$qid == qs$id[i] & cand$id == qs$targets[[i]][1], ]
    if (!nrow(c_i)) return(c(NA, NA))
    c(ce = c_i$page[which.max(c_i$score)] == as.integer(qs$page[i]), n = nrow(c_i))
  }, numeric(2))
  ok <- !is.na(pg[1, ])
  both <- ok & !is.na(search_page)
  cat(sprintf("\nTarget letter among candidates: %d of %d. Where search also returns it (%d), its best passage is on the target page: reranker %.2f, search %.2f\n",
              sum(ok), nrow(qs), sum(both), mean(pg[1, both]), mean(search_page[both])))
}
