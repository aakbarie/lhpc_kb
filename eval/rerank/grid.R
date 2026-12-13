# Score search configurations on both question sets, side by side.
#
#   Rscript eval/rerank/grid.R
#
# Each configuration is a set of search options (see SEARCH_OPTS). Reports,
# per set: first, first three, first eight and MRR (harder set: strict and
# lenient, using eval/hard/judgments.csv), so a change that helps one set and
# hurts the other shows at once. The quote is not computed (excerpt = FALSE).

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/search.R"))
idx <- apl_index()
invisible(search_letters("warm up", idx))

load_set <- function(f) {
  q <- utils::read.csv(f, colClasses = "character")
  q <- q[q$target != "NOT_IN_LETTERS", ]
  q$targets <- lapply(q$target, function(t) trimws(strsplit(t, ";")[[1]]))
  q
}
sets <- list(original = load_set("eval/questions.csv"), harder = load_set("eval/hard/questions.csv"))
J <- utils::read.csv("eval/hard/judgments.csv", colClasses = "character")
sets$harder$lenient <- lapply(seq_len(nrow(sets$harder)), function(i)
  unique(c(sets$harder$targets[[i]], J$letter[J$id == sets$harder$id[i] & J$verdict == "answers"])))

score <- function(ids, tg) {
  r <- match(tg, ids)
  c(first = as.numeric(length(ids) && ids[1] %in% tg), top3 = as.numeric(any(!is.na(r) & r <= 3)),
    top8 = as.numeric(any(!is.na(r) & r <= 8)), mrr = if (all(is.na(r))) 0 else 1 / min(r, na.rm = TRUE))
}

run_grid <- function(configs) {
  out <- lapply(names(configs), function(n) {
    opts <- do.call(search_opts, c(configs[[n]], list(excerpt = FALSE)))
    row <- list(config = n)
    for (s in names(sets)) {
      q <- sets[[s]]
      m <- t(vapply(seq_len(nrow(q)), function(i) {
        ids <- search_letters(q$input[i], idx, opts = opts)$letters$id %||% character()
        c(score(ids, q$targets[[i]]), if (!is.null(q$lenient)) score(ids, q$lenient[[i]]) else rep(NA, 4))
      }, numeric(8)))
      cm <- round(colMeans(m), 2)
      if (s == "original") row[c("orig first", "orig top8")] <- cm[c(1, 3)]
      else row[c("hard first", "hard top3", "hard top8", "hard MRR", "hard first (len)", "hard top3 (len)")] <- cm[c(1, 2, 3, 4, 5, 6)]
    }
    message(n); as.data.frame(row, check.names = FALSE)
  })
  do.call(rbind, out)
}

if (sys.nframe() == 0) {
  configs <- list(
    "shipped"                             = list(),
    "no title lane"                       = list(w_title = 0),
    "title lane at 0.5"                   = list(w_title = 0.5),
    "no title, no passage BM25"           = list(w_title = 0, use_bm25 = FALSE),
    "no title, vector weight 3"           = list(w_title = 0, w_vector = 3),
    "no title, + gemma"                   = list(w_title = 0, vector_lanes = c("main", "gemma")),
    "no title, + gemma + prefixed"        = list(w_title = 0, vector_lanes = c("main", "gemma", "nomic-prefixed")),
    "title 0.5, + gemma"                  = list(w_title = 0.5, vector_lanes = c("main", "gemma")),
    "no title, + gemma, k 20"             = list(w_title = 0, vector_lanes = c("main", "gemma"), k_rrf = 20))
  print(run_grid(configs), row.names = FALSE)
}
