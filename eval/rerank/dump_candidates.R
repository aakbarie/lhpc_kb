# Write each question's candidate passages, from every retrieval lane, for
# scoring by models outside R (rerankers, other BM25s).
#
#   Rscript eval/rerank/dump_candidates.R [default|hard] [per_lane]
#
# One row per (question, passage): the passage's letter, page and text, and
# its rank in each lane that found it (NA where a lane did not). Lanes: the
# index's embeddings (nomic), the two experiment embeddings (nomic with
# prefixes, EmbeddingGemma) and passage BM25, `per_lane` passages each
# (default 60). Questions about a past date keep only letters issued by then,
# as search does. Output: eval/results/rerank/candidates-<set>.csv

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/search.R"))
a <- commandArgs(TRUE)
set <- a[1] %||% "hard"; per_lane <- as.integer(a[2] %||% 60)
qs <- utils::read.csv(if (set == "hard") "eval/hard/questions.csv" else "eval/questions.csv", colClasses = "character")
idx <- apl_index()
invisible(search_letters("warm up", idx))

rows <- lapply(seq_len(nrow(qs)), function(i) {
  q <- clean_query(qs$input[i])
  norm <- normalize_question(q, idx)
  as_of <- question_as_of(q)
  max_issued <- if (!is.null(as_of)) format(as_of[2]) else NULL
  lanes <- list()
  for (lane in names(VECTOR_LANES)) {
    spec <- VECTOR_LANES[[lane]]
    v_q <- embed_question(paste0(spec$query_prefix, norm$text), idx$cfg, lane_model_for(spec, idx$cfg))
    if (is.null(v_q)) next
    v <- if (lane == "main") vector_lane(idx, v_q[1, ], max_issued) else side_lane(idx, lane, v_q[1, ], max_issued)
    if (is.null(v) || !nrow(v)) next
    v <- utils::head(v[order(v$d), ], per_lane)
    lanes[[lane]] <- data.frame(doc_id = v$doc_id, chunk_id = v$chunk_id, id = v$id, page = v$page,
                                lane = lane, rank = seq_len(nrow(v)), score = 1 - v$d)
  }
  bm <- bm25_lane(idx, norm$text, per_lane)
  if (!is.null(bm)) {
    if (!is.null(max_issued)) bm <- bm[bm$id %in% idx$letters$id[!is.na(idx$letters$issued) & idx$letters$issued <= max_issued], ]
    if (nrow(bm)) lanes$bm25 <- data.frame(doc_id = bm$doc_id, chunk_id = bm$chunk_id, id = bm$id, page = bm$page,
                                           lane = "bm25", rank = seq_len(nrow(bm)), score = bm$s)
  }
  long <- do.call(rbind, lanes)
  wide <- stats::reshape(long[, c("doc_id", "chunk_id", "id", "page", "lane", "rank")], idvar = c("doc_id", "chunk_id", "id", "page"),
                         timevar = "lane", direction = "wide")
  wide$qid <- qs$id[i]; wide$question <- q; wide$normalized <- norm$text
  wide$as_of_to <- max_issued %||% ""
  wide
})
cand <- do.call(rbind, lapply(rows, function(d) { for (c in paste0("rank.", c(names(VECTOR_LANES), "bm25"))) if (!c %in% names(d)) d[[c]] <- NA; d }))
cand$text <- strip_headers(passage_text(idx, cand[, c("doc_id", "chunk_id")]))
out <- file.path("eval", "results", "rerank"); dir.create(out, recursive = TRUE, showWarnings = FALSE)
f <- file.path(out, sprintf("candidates-%s.csv", set))
utils::write.csv(cand[, c("qid", "question", "normalized", "as_of_to", "doc_id", "chunk_id", "id", "page",
                          grep("^rank\\.", names(cand), value = TRUE), "text")], f, row.names = FALSE)
message(sprintf("wrote %s: %d candidates for %d questions (%.0f per question)", f, nrow(cand), nrow(qs), nrow(cand) / nrow(qs)))
