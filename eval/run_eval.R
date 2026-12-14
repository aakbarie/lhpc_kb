# Score search on a question set, and measure what each ranking step is worth.
#
#   Rscript eval/run_eval.R                   every configuration, then timings
#   Rscript eval/run_eval.R --quick           the shipped configuration only
#   Rscript eval/run_eval.R --set hard [...]  the harder set in eval/hard/
#   Rscript eval/run_eval.R --set reviewed    readers' own questions (eval/reviewed/)
#
# Each question names the letter(s) a good answer rests on (`target`). For
# each configuration this reports, over the answerable questions:
#
#   hit@1     the first letter shown is a target
#   recall@3  share of targets among the first three letters
#   recall@8  share of targets among the first eight
#   MRR       mean reciprocal rank of the first target
#
# and, for the two unanswerable questions, whether search said so (a fake
# letter number is named as not existing; an off-topic question is flagged
# as a weak match). No language model is involved anywhere.
#
# The default questions come from apl_agent's evaluation set (45 questions
# written against the same letters), so results here are comparable with it.
#
# The harder set (eval/hard/README.md) also knows the page each answer is
# on, so for the shipped configuration it reports, in addition:
#
#   page linked   the answer's letter is in the first three and the answer
#                 page is among the page links shown for it
#   quote letter  the quote at the top comes from the answer's letter
#   quote page    ... and from the answer's page
#   quote answers ... and contains most of the answer's words
#
# and "lenient" letter scores, which also accept a letter judged to answer
# the question as well (eval/hard/judgments.csv), for questions that more
# than one letter answers.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
source("R/search.R")

argv <- commandArgs(TRUE)
set <- if ("--set" %in% argv) argv[match("--set", argv) + 1] else "default"
qfile <- if (set == "default") "eval/questions.csv" else file.path("eval", set, "questions.csv")
if (!file.exists(qfile)) stop("no question set at ", qfile,
  if (set == "reviewed") " (build it from the app's log: Rscript eval/reviewed/build.R)", call. = FALSE)
qs <- utils::read.csv(qfile, colClasses = "character")
if (!nrow(qs)) stop(qfile, " has no questions yet", call. = FALSE)
qs$targets <- lapply(qs$target, function(t) trimws(strsplit(t, ";")[[1]]))
# Letters judged to answer a question as well as its target (harder set).
jfile <- "eval/hard/judgments.csv"
judged <- if (set == "hard" && file.exists(jfile)) utils::read.csv(jfile, colClasses = "character") else NULL
qs$lenient <- lapply(seq_len(nrow(qs)), function(i) {
  extra <- if (is.null(judged)) character() else judged$letter[judged$id == qs$id[i] & judged$verdict == "answers"]
  unique(c(qs$targets[[i]], extra))
})
answerable <- qs$target != "NOT_IN_LETTERS"

idx <- apl_index()
if (is.null(idx$con)) stop("no index: build it first (see README)", call. = FALSE)
invisible(search_letters("warm up", idx))   # load the embedding model before timing anything

score_one <- function(res, targets) {
  ids <- res$letters$id %||% character()
  r <- match(targets, ids)
  c(hit1 = as.numeric(length(ids) > 0 && ids[1] %in% targets),
    r3 = mean(!is.na(r) & r <= 3), r8 = mean(!is.na(r) & r <= 8),
    mrr = if (all(is.na(r))) 0 else 1 / min(r, na.rm = TRUE))
}

run_config <- function(name, opts) {
  rows <- lapply(seq_len(nrow(qs)), function(i) {
    res <- search_letters(qs$input[i], idx, opts = opts)
    s <- if (answerable[i]) score_one(res, qs$targets[[i]]) else c(hit1 = NA, r3 = NA, r8 = NA, mrr = NA)
    # A warning: no letter speaks to it directly, or it names something the
    # letters never mention. On an unanswerable question that is the right
    # answer; on an answerable one, a false alarm.
    warned <- any(grepl("^There is no ", res$statement %||% "")) || isTRUE(res$low_match) || length(res$absent) > 0
    declined <- if (!answerable[i]) warned else NA
    false_alarm <- if (answerable[i]) warned else NA
    data.frame(config = name, id = qs$id[i], type = qs$type[i], t(s), declined = declined, false_alarm = false_alarm,
               first = res$letters$id[1] %||% NA, top3 = paste(utils::head(res$letters$id, 3), collapse = ";"),
               ms = res$trace$total_ms %||% NA,
               best_d = res$trace$best_distance %||% NA)
  })
  do.call(rbind, rows)
}

base <- search_opts()
off <- list(w_title = 0, use_bm25 = FALSE, normalize = FALSE, superseded_weight = 1, recency = 0,
            graph_spread = 0, use_as_of = FALSE, pins = FALSE, programs = FALSE, excerpt = FALSE,
            vector_lanes = "main")
step <- function(...) do.call(search_opts, utils::modifyList(off, list(...)))
both <- c("main", "gemma")
configs <- list(
  "vector only (nomic)"      = step(),
  "+ EmbeddingGemma"         = step(vector_lanes = both),
  "+ passage BM25"           = step(vector_lanes = both, use_bm25 = TRUE),
  "+ normalise"              = step(vector_lanes = both, use_bm25 = TRUE, normalize = TRUE),
  "+ named letters pinned"   = step(vector_lanes = both, use_bm25 = TRUE, normalize = TRUE, pins = TRUE),
  "+ currency and as-of"     = step(vector_lanes = both, use_bm25 = TRUE, normalize = TRUE, pins = TRUE,
                                    superseded_weight = 0.6, recency = 0.3, use_as_of = TRUE),
  "+ program map (shipped)"  = search_opts(excerpt = FALSE),
  "  before (titles, k 60, nomic only)" = search_opts(w_title = 1, k_rrf = 60, vector_lanes = "main", as_of_first = FALSE, excerpt = FALSE),
  "  with title BM25"        = search_opts(w_title = 1, excerpt = FALSE),
  "  fusion k 60"            = search_opts(k_rrf = 60, excerpt = FALSE),
  "  nomic only"             = search_opts(vector_lanes = "main", excerpt = FALSE),
  "  without passage BM25"   = search_opts(use_bm25 = FALSE, excerpt = FALSE),
  "  graph spread 0.25"      = search_opts(graph_spread = 0.25, excerpt = FALSE),
  "  + citation prior 0.2"   = search_opts(graph_prior = 0.2, excerpt = FALSE))
# An experiment embedding (scripts/embed_experiment.R), fused with the rest.
if (file.exists(file.path(dirname(idx$cfg$store_path), "experiments", "nomic-prefixed.duckdb")))
  configs[["  + nomic with prefixes"]] <- search_opts(vector_lanes = c(both, "nomic-prefixed"), excerpt = FALSE)
# all-MiniLM-L6-v2 lanes (eval/finetune): beside both models, and in place of EmbeddingGemma.
for (tag in c("minilm", "minilm-apl")) if (file.exists(file.path(dirname(idx$cfg$store_path), "experiments", paste0(tag, ".duckdb")))) {
  label <- if (tag == "minilm") "MiniLM" else "MiniLM tuned"
  configs[[paste("  +", label)]] <- search_opts(vector_lanes = c(both, tag), excerpt = FALSE)
  configs[[paste(" ", label, "in place of EmbeddingGemma")]] <- search_opts(vector_lanes = c("main", tag), excerpt = FALSE)
  # Hosts with no model server (Posit Connect Cloud): the one lane small enough to run inside R.
  if (tag == "minilm-apl") configs[["  MiniLM tuned alone"]] <- search_opts(vector_lanes = tag, excerpt = FALSE)
}
configs[["  words only (no embeddings)"]] <- search_opts(vector_lanes = character(), excerpt = FALSE)
if ("--quick" %in% argv) configs <- configs["+ program map (shipped)"]
if (set != "default") configs <- configs[!grepl("graph spread|citation prior", names(configs))]

all <- do.call(rbind, lapply(names(configs), function(n) { message(n); run_config(n, configs[[n]]) }))

summ <- do.call(rbind, lapply(split(all, factor(all$config, levels = names(configs))), function(d) {
  a <- d[!is.na(d$hit1), ]
  data.frame(config = d$config[1], n = nrow(a), `hit@1` = round(mean(a$hit1), 2),
             `recall@3` = round(mean(a$r3), 2), `recall@8` = round(mean(a$r8), 2),
             MRR = round(mean(a$mrr), 2), declined = sprintf("%d/%d", sum(d$declined, na.rm = TRUE), sum(!is.na(d$declined))),
             `false alarms` = sprintf("%d/%d", sum(d$false_alarm, na.rm = TRUE), sum(!is.na(d$false_alarm))),
             check.names = FALSE)
}))
cat("\nRetrieval, all answerable questions\n")
print(summ, row.names = FALSE)

shipped <- all[all$config == "+ program map (shipped)", ]
by_type <- do.call(rbind, lapply(split(shipped[!is.na(shipped$hit1), ], shipped$type[!is.na(shipped$hit1)]), function(d)
  data.frame(type = d$type[1], n = nrow(d), `hit@1` = round(mean(d$hit1), 2), `recall@8` = round(mean(d$r8), 2), check.names = FALSE)))
cat("\nShipped configuration, by question type\n")
print(by_type, row.names = FALSE)
miss <- shipped[!is.na(shipped$hit1) & shipped$hit1 == 0, c("id", "type", "first", "r8")]
cat("\nMissed at rank 1 (shipped):\n"); print(miss, row.names = FALSE)

# The full pipeline as the app runs it (quote included), warm: timings and,
# where the set knows answer pages, page and quote scores.
words_of <- function(x) setdiff(unique(tolower(unlist(strsplit(gsub("<[^>]+>", " ", x %||% ""), "[^A-Za-z0-9]+")))),
                                c("", "the", "and", "for", "that", "with", "this", "are", "must", "any", "its", "their", "all", "not", "from", "has", "have", "will", "shall", "may"))
# Timed as a question asked for the first time: the configurations above
# embedded every question already, and search keeps recent questions' vectors.
.search_cache$qvec <- NULL
full <- lapply(seq_len(nrow(qs)), function(i) {
  res <- search_letters(qs$input[i], idx)
  out <- data.frame(id = qs$id[i], ms = res$trace$total_ms)
  if (!is.null(qs$page))
    out[c("page_linked", "quote_letter", "quote_page", "quote_answers", "hit1_lenient", "found3_lenient", "mrr_lenient")] <- NA
  if (!is.null(qs$page) && qs$target[i] != "NOT_IN_LETTERS") {
    tg <- qs$targets[[i]]; ans_page <- suppressWarnings(as.integer(qs$page[i]))
    top <- utils::head(res$letters, 3); k <- match(tg[1], top$id)
    shown <- if (is.na(k)) integer() else c(top$page[k], as.integer(strsplit(top$more_pages[k] %||% "", ",")[[1]]))
    ex <- res$excerpt; aw <- words_of(qs$answer_quote[i])
    # A reviewed question may know its letter but not its page, and has no
    # answer quote: those scores are then missing, not zero.
    out$page_linked <- if (is.na(ans_page)) NA else !is.na(k) && ans_page %in% shown
    out$quote_letter <- !is.null(ex) && ex$id %in% tg
    out$quote_page <- if (is.na(ans_page)) NA else out$quote_letter && identical(as.integer(ex$page), ans_page)
    out$quote_answers <- if (!length(aw)) NA else out$quote_letter && mean(aw %in% words_of(ex$html)) >= 0.6
    out$hit1_lenient <- length(res$letters$id) > 0 && res$letters$id[1] %in% qs$lenient[[i]]
    r <- match(qs$lenient[[i]], res$letters$id)
    out$found3_lenient <- any(!is.na(r) & r <= 3)
    out$mrr_lenient <- if (all(is.na(r))) 0 else 1 / min(r, na.rm = TRUE)
  }
  out
})
full <- do.call(rbind, full)
tm <- full$ms
if ("page_linked" %in% names(full)) {
  f <- full[!is.na(full$hit1_lenient), ]
  f$type <- qs$type[match(f$id, qs$id)]
  m <- function(x) if (all(is.na(x))) NA else round(mean(x, na.rm = TRUE), 2)
  pq <- function(d) data.frame(n = nrow(d), `hit@1 lenient` = m(d$hit1_lenient),
    `top3 lenient` = m(d$found3_lenient), `MRR lenient` = m(d$mrr_lenient),
    `page linked` = m(d$page_linked), `quote letter` = m(d$quote_letter),
    `quote page` = m(d$quote_page), `quote answers` = m(d$quote_answers), check.names = FALSE)
  cat("\nShipped, full pipeline: lenient letter scores, pages and the quote\n")
  print(cbind(type = "all", pq(f)), row.names = FALSE)
  print(do.call(rbind, lapply(split(f, f$type), function(d) cbind(type = d$type[1], pq(d)))), row.names = FALSE)
  all <- merge(all, full[, setdiff(names(full), "ms")], by = "id", all.x = TRUE)
}
cat(sprintf("\nFull search, warm, %d questions: median %.0f ms, p90 %.0f ms, max %.0f ms\n",
            length(tm), stats::median(tm), stats::quantile(tm, 0.9), max(tm)))
.search_cache$qvec <- NULL
res <- search_letters(qs$input[1], idx)
cat("Stages for one question, asked for the first time (ms):", paste(sprintf("%s %s", sub("_ms$", "", grep("_ms$", names(res$trace), value = TRUE)),
    unlist(res$trace[grep("_ms$", names(res$trace))])), collapse = ", "), "\n")

out <- file.path("eval", "results")
dir.create(out, showWarnings = FALSE)
f <- file.path(out, format(Sys.time(), paste0(if (set == "default") "eval" else set, "-%Y%m%d-%H%M.csv")))
utils::write.csv(all, f, row.names = FALSE)
cat("\nPer-question results:", f, "\n")
