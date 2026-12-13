# Does the graph help once it knows about time?
#
#   Rscript eval/graph/time_grid.R
#
# Spreading activation (personalised PageRank from the top letters over the
# citation and supersession links) was measured before without dates and did
# not help, so it is off. These configurations give it time three ways:
#
#   tau      a link between letters issued t years apart counts exp(-t/tau)
#   slice    only letters in force at the question's date (today, unless it
#            names one) may gain
#   forward  activation flows from a letter to the later letters that cite
#            or replace it, never back
#
# Each is scored on both question sets against the shipped search, with
# per-question wins and losses at rank 1, so a change that moves a few
# questions each way is not mistaken for a gain. Results: eval/graph/README.md.

sys.source(file.path("eval", "rerank", "grid.R"), envir = (G <- new.env()))
idx <- G$idx; sets <- G$sets; score <- G$score

configs <- list(
  "shipped"                                  = list(),
  "date: fuller date wins (before)"          = list(as_of_first = FALSE),
  "graph, no time (ppr 0.25)"                = list(graph_spread = 0.25),
  "graph, no time (lift 0.25)"               = list(graph_spread = 0.25, graph_mode = "lift"),
  "time-weighted links, tau 2"               = list(graph_spread = 0.25, graph_tau = 2),
  "time-weighted links, tau 5"               = list(graph_spread = 0.25, graph_tau = 5),
  "in force only (slice)"                    = list(graph_spread = 0.25, graph_slice = TRUE),
  "tau 3 + slice"                            = list(graph_spread = 0.25, graph_tau = 3, graph_slice = TRUE),
  "forward in time"                          = list(graph_spread = 0.25, graph_forward = TRUE),
  "forward + slice"                          = list(graph_spread = 0.25, graph_forward = TRUE, graph_slice = TRUE),
  "forward + tau 3 + slice"                  = list(graph_spread = 0.25, graph_forward = TRUE, graph_tau = 3, graph_slice = TRUE),
  "lift + tau 3 + slice"                     = list(graph_spread = 0.25, graph_mode = "lift", graph_tau = 3, graph_slice = TRUE),
  "tau 3 + slice, weight 0.5"                = list(graph_spread = 0.5, graph_tau = 3, graph_slice = TRUE),
  "tau 3 + slice, weight 0.1"                = list(graph_spread = 0.1, graph_tau = 3, graph_slice = TRUE))

per_q <- function(cfg) {
  opts <- do.call(search_opts, c(cfg, list(excerpt = FALSE)))
  lapply(sets, function(q) {
    t(vapply(seq_len(nrow(q)), function(i) {
      ids <- search_letters(q$input[i], idx, opts = opts)$letters$id %||% character()
      tg <- if (!is.null(q$lenient)) q$lenient[[i]] else q$targets[[i]]
      c(score(ids, q$targets[[i]]), lenient_first = as.numeric(length(ids) && ids[1] %in% tg))
    }, numeric(5)))
  })
}

R <- lapply(configs, function(cfg) { r <- per_q(cfg); message("."); r })
base <- R[["shipped"]]
hard_type <- sets$harder$type
rows <- lapply(names(R), function(n) {
  r <- R[[n]]
  d_h <- r$harder[, "first"] - base$harder[, "first"]
  d_o <- r$original[, "first"] - base$original[, "first"]
  data.frame(config = n,
    `orig first` = mean(r$original[, "first"]), `orig top8` = mean(r$original[, "top8"]),
    `hard first` = mean(r$harder[, "first"]), `hard top3` = mean(r$harder[, "top3"]),
    `hard top8` = mean(r$harder[, "top8"]), `hard MRR` = mean(r$harder[, "mrr"]),
    `as_of first` = mean(r$harder[hard_type == "as_of", "first"]),
    `won/lost (hard)` = sprintf("%d/%d", sum(d_h > 0), sum(d_h < 0)),
    `won/lost (orig)` = sprintf("%d/%d", sum(d_o > 0), sum(d_o < 0)),
    check.names = FALSE)
})
out <- do.call(rbind, rows)
num <- vapply(out, is.numeric, TRUE); out[num] <- lapply(out[num], round, 2)
print(out, row.names = FALSE)
dir.create("eval/results", showWarnings = FALSE)
saveRDS(R, file.path("eval", "results", "graph_time_grid.rds"))
