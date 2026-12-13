# The quote box on the harder set, for several search configurations.
#
#   Rscript eval/rerank/eval_quote.R
#
# Scored as eval/run_eval.R scores it: the quote is from the target letter,
# on the answer's page, and holds at least 60% of the answer's words. Also:
# the target letter's linked pages include the answer's page (top three), and
# the median time of the whole search, quote included.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/search.R"))
qs <- utils::read.csv("eval/hard/questions.csv", colClasses = "character")
qs <- qs[qs$target != "NOT_IN_LETTERS", ]
qs$targets <- lapply(qs$target, function(t) trimws(strsplit(t, ";")[[1]]))
J <- utils::read.csv("eval/hard/judgments.csv", colClasses = "character")
qs$lenient <- lapply(seq_len(nrow(qs)), function(i) unique(c(qs$targets[[i]], J$letter[J$id == qs$id[i] & J$verdict == "answers"])))
idx <- apl_index()
invisible(search_letters("warm up", idx))

words_of <- function(x) setdiff(unique(tolower(unlist(strsplit(gsub("<[^>]+>", " ", x %||% ""), "[^A-Za-z0-9]+")))),
                                c("", "the", "and", "for", "that", "with", "this", "are", "must", "any", "its", "their", "all", "not", "from", "has", "have", "will", "shall", "may"))

quote_scores <- function(opts) {
  m <- t(vapply(seq_len(nrow(qs)), function(i) {
    res <- search_letters(qs$input[i], idx, opts = opts)
    tg <- qs$targets[[i]]; ans_page <- as.integer(qs$page[i])
    top <- utils::head(res$letters, 3); k <- match(tg[1], top$id)
    shown <- if (is.na(k)) integer() else c(top$page[k], as.integer(strsplit(top$more_pages[k] %||% "", ",")[[1]]))
    ex <- res$excerpt; aw <- words_of(qs$answer_quote[i])
    ql <- !is.null(ex) && ex$id %in% tg
    c(first = as.numeric(length(res$letters$id) > 0 && res$letters$id[1] %in% tg),
      page_linked = !is.na(k) && ans_page %in% shown,
      quote_letter = ql, quote_page = ql && identical(as.integer(ex$page), ans_page),
      quote_answers = ql && length(aw) > 0 && mean(aw %in% words_of(ex$html)) >= 0.6,
      quote_lenient_letter = !is.null(ex) && ex$id %in% qs$lenient[[i]],
      ms = res$trace$total_ms)
  }, numeric(7)))
  c(round(colMeans(m[, 1:6]), 2), median_ms = round(stats::median(m[, 7])))
}

if (sys.nframe() == 0) {
  configs <- list(
    "before (titles, k 60, nomic only)" = list(w_title = 1, k_rrf = 60, vector_lanes = "main"),
    "shipped ranking, quote as before"  = list(),
    "quote from top 1, 3 passages"      = list(excerpt_letters = 1, excerpt_passages = 3),
    "top 2, 2 passages, decay .9"       = list(excerpt_letters = 2, excerpt_passages = 2, excerpt_decay = 0.9),
    "top 3, decay .85"                  = list(excerpt_decay = 0.85),
    "top 2, decay .9"                   = list(excerpt_letters = 2, excerpt_decay = 0.9))
  out <- do.call(rbind, lapply(names(configs), function(n) {
    message(n)
    data.frame(config = n, t(quote_scores(do.call(search_opts, configs[[n]]))), check.names = FALSE)
  }))
  print(out, row.names = FALSE)
}
