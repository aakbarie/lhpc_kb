# Score search on eval/questions.csv, and measure what each ranking step is worth.
#
#   Rscript eval/run_eval.R              every configuration, then timings
#   Rscript eval/run_eval.R --quick      the shipped configuration only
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
# The questions come from apl_agent's evaluation set (45 questions written
# against the same letters), so results here are comparable with it.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
source("R/search.R")

argv <- commandArgs(TRUE)
qs <- utils::read.csv("eval/questions.csv", colClasses = "character")
qs$targets <- lapply(qs$target, function(t) trimws(strsplit(t, ";")[[1]]))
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
    declined <- if (!answerable[i]) {
      any(grepl("^There is no ", res$statement %||% "")) || isTRUE(res$low_match)
    } else NA
    data.frame(config = name, id = qs$id[i], type = qs$type[i], t(s), declined = declined,
               first = res$letters$id[1] %||% NA, ms = res$trace$total_ms %||% NA,
               best_d = res$trace$best_distance %||% NA)
  })
  do.call(rbind, rows)
}

base <- search_opts()
off <- list(w_title = 0, use_bm25 = FALSE, normalize = FALSE, superseded_weight = 1, recency = 0,
            graph_spread = 0, use_as_of = FALSE, pins = FALSE, programs = FALSE, excerpt = FALSE)
step <- function(...) do.call(search_opts, utils::modifyList(off, list(...)))
configs <- list(
  "vector only"              = step(),
  "+ title BM25"             = step(w_title = 1),
  "+ passage BM25"           = step(w_title = 1, use_bm25 = TRUE),
  "+ normalise"              = step(w_title = 1, use_bm25 = TRUE, normalize = TRUE),
  "+ named letters pinned"   = step(w_title = 1, use_bm25 = TRUE, normalize = TRUE, pins = TRUE),
  "+ currency and as-of"     = step(w_title = 1, use_bm25 = TRUE, normalize = TRUE, pins = TRUE,
                                    superseded_weight = 0.6, recency = 0.1, use_as_of = TRUE),
  "+ program map"            = step(w_title = 1, use_bm25 = TRUE, normalize = TRUE, pins = TRUE,
                                    superseded_weight = 0.6, recency = 0.1, use_as_of = TRUE, programs = TRUE),
  "+ graph (shipped)"        = search_opts(excerpt = FALSE),
  "  graph raw PPR"          = search_opts(graph_mode = "ppr", excerpt = FALSE),
  "  graph spread 0.25"      = search_opts(graph_spread = 0.25, excerpt = FALSE),
  "  graph spread 1.0"       = search_opts(graph_spread = 1, excerpt = FALSE),
  "  + citation prior 0.2"   = search_opts(graph_prior = 0.2, excerpt = FALSE),
  "  without passage BM25"   = search_opts(use_bm25 = FALSE, excerpt = FALSE))
# Other embedding models, alone and fused with the index's own (needs
# scripts/embed_experiment.R to have written their side tables).
for (lane in setdiff(names(VECTOR_LANES), "main")) {
  if (!file.exists(file.path(dirname(idx$cfg$store_path), "experiments", paste0(lane, ".duckdb")))) next
  configs[[paste0("  vector: ", lane)]] <- search_opts(vector_lanes = lane, excerpt = FALSE)
  configs[[paste0("  vector: main + ", lane)]] <- search_opts(vector_lanes = c("main", lane), excerpt = FALSE)
  configs[[paste0("  vector only: ", lane)]] <- do.call(search_opts, utils::modifyList(off, list(vector_lanes = lane)))
}
if (length(grep("^  vector: ", names(configs))) >= 4)
  configs[["  vector: all three"]] <- search_opts(vector_lanes = names(VECTOR_LANES), excerpt = FALSE)
if ("--quick" %in% argv) configs <- configs["+ graph (shipped)"]

all <- do.call(rbind, lapply(names(configs), function(n) { message(n); run_config(n, configs[[n]]) }))

summ <- do.call(rbind, lapply(split(all, factor(all$config, levels = names(configs))), function(d) {
  a <- d[!is.na(d$hit1), ]
  data.frame(config = d$config[1], n = nrow(a), `hit@1` = round(mean(a$hit1), 2),
             `recall@3` = round(mean(a$r3), 2), `recall@8` = round(mean(a$r8), 2),
             MRR = round(mean(a$mrr), 2), declined = sprintf("%d/%d", sum(d$declined, na.rm = TRUE), sum(!is.na(d$declined))),
             check.names = FALSE)
}))
cat("\nRetrieval, all answerable questions\n")
print(summ, row.names = FALSE)

shipped <- all[all$config == "+ graph (shipped)", ]
by_type <- do.call(rbind, lapply(split(shipped[!is.na(shipped$hit1), ], shipped$type[!is.na(shipped$hit1)]), function(d)
  data.frame(type = d$type[1], n = nrow(d), `hit@1` = round(mean(d$hit1), 2), `recall@8` = round(mean(d$r8), 2), check.names = FALSE)))
cat("\nShipped configuration, by question type\n")
print(by_type, row.names = FALSE)
miss <- shipped[!is.na(shipped$hit1) & shipped$hit1 == 0, c("id", "type", "first", "r8")]
cat("\nMissed at rank 1 (shipped):\n"); print(miss, row.names = FALSE)

# Timing: the full pipeline as the app runs it (excerpt included), warm.
tm <- vapply(qs$input, function(q) search_letters(q, idx)$trace$total_ms, 0)
cat(sprintf("\nFull search, warm, %d questions: median %.0f ms, p90 %.0f ms, max %.0f ms\n",
            length(tm), stats::median(tm), stats::quantile(tm, 0.9), max(tm)))
res <- search_letters(qs$input[1], idx)
cat("Stages for one question (ms):", paste(sprintf("%s %s", sub("_ms$", "", grep("_ms$", names(res$trace), value = TRUE)),
    unlist(res$trace[grep("_ms$", names(res$trace))])), collapse = ", "), "\n")

out <- file.path("eval", "results")
dir.create(out, showWarnings = FALSE)
f <- file.path(out, format(Sys.time(), "eval-%Y%m%d-%H%M.csv"))
utils::write.csv(all, f, row.names = FALSE)
cat("\nPer-question results:", f, "\n")
