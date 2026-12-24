# Second embedding lanes: every passage embedded again with another model,
# kept beside the index in data/lanes/<tag>.duckdb, and searched alongside
# the index's own vectors (see VECTOR_LANES in R/search.R).
#
# Two models that were trained differently miss different things. Measured
# on the harder question set (eval/hard), adding EmbeddingGemma to
# nomic-embed-text took the right letter in the first eight from 0.80 to
# 0.89; see eval/rerank/README.md.
#
# A lane is keyed by passage (doc_id, chunk_id) and stores a hash of the text
# it embedded. Rebuilding embeds only passages that are new or changed, so
# it runs after every ingest at little cost. The lane also records the
# model and when the index it matches was written; search ignores a lane
# that does not match the index it is searching, rather than return vectors
# for the wrong passages.

suppressPackageStartupMessages({ library(DBI); library(duckdb) })

# Sourced on its own (the Status panel's recovery command is
# source("R/lanes.R"); build_lane("gemma")), it needs the configuration and
# the common helpers, as the other entry points load them.
local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d)
    d <- dirname(d)
  for (f in c("fetch_common.R", "config.R")) source(file.path(d, "R", f))
})

#' The lanes this installation builds. The model is KB_EMBED_MODEL_2; set it
#' to "none" to build none. The prefixes are what the model's card asks for.
LANE_SPECS <- list(
  gemma = list(doc_prefix = "title: none | text: ", query_prefix = "task: search result | query: "))

lane_path <- function(cfg, tag) file.path(dirname(cfg$store_path), "lanes", paste0(tag, ".duckdb"))

#' The model questions are embedded with, named with its provider, as the
#' sentence store records it.
main_embed_model <- function(cfg) {
  m <- cfg$embed_model %||% ""
  if (!nzchar(m)) m <- switch(cfg$embed_provider %||% "ollama",
    azure = "text-embedding-3-large", openai = "text-embedding-3-small", "nomic-embed-text")
  paste0(cfg$embed_provider %||% "ollama", ":", m)
}

#' The model a lane should be built with, or "" when the lane is switched off.
lane_model <- function(cfg, tag) {
  if (identical(tag, "gemma")) {
    m <- cfg$embed_model_2 %||% ""
    if (tolower(m) %in% c("none", "off", "0", "false")) "" else m
  } else ""
}

#' A lane's own record: model, prefix, passages, and the index it matches.
#' NULL when the file is missing or unreadable.
lane_meta <- function(path) {
  if (!file.exists(path)) return(NULL)
  con <- tryCatch(suppressMessages(dbConnect(duckdb(), path, read_only = TRUE)), error = function(e) NULL)
  if (is.null(con)) return(NULL)
  on.exit(dbDisconnect(con, shutdown = TRUE))
  m <- tryCatch(dbGetQuery(con, "SELECT * FROM meta"), error = function(e) NULL)
  if (is.null(m) || !nrow(m)) NULL else as.list(m[1, , drop = FALSE])
}

#' Whether a lane can be searched with this index and model, and why not.
lane_fresh <- function(cfg, tag, meta = lane_meta(lane_path(cfg, tag))) {
  model <- lane_model(cfg, tag)
  if (!nzchar(model)) return(list(ok = FALSE, detail = "switched off (KB_EMBED_MODEL_2=none)"))
  if (is.null(meta)) return(list(ok = FALSE, detail = "not built"))
  if (!identical(meta$model, model))
    return(list(ok = FALSE, detail = sprintf("built with %s, but KB_EMBED_MODEL_2 is %s", meta$model, model)))
  if (!file.exists(cfg$store_path) || as.numeric(file.mtime(cfg$store_path)) > meta$store_mtime + 1)
    return(list(ok = FALSE, detail = "older than the index"))
  list(ok = TRUE, detail = sprintf("%s, %s passages", model, format(meta$passages, big.mark = ",")))
}

#' Embed the index's passages into a lane. Passages whose text has not
#' changed since the last build keep their vectors.
#'
#'   Rscript -e 'source("R/lanes.R"); build_lane("gemma")'
build_lane <- function(tag, model = lane_model(cfg, tag), prefix = LANE_SPECS[[tag]]$doc_prefix %||% "",
                       cfg = kb_config(), batch = 32L) {
  if (!nzchar(model)) { message(tag, ": switched off, nothing to build"); return(invisible(NULL)) }
  if (!file.exists(cfg$store_path)) stop("No index at ", cfg$store_path, ". Run ingest_all() first.", call. = FALSE)
  store_mtime <- as.numeric(file.mtime(cfg$store_path))
  con <- dbConnect(duckdb(), cfg$store_path, read_only = TRUE)
  ch <- dbGetQuery(con, "SELECT e.doc_id, e.chunk_id, e.context, d.text[e.start:e.end] AS text
                           FROM embeddings e JOIN documents d USING (doc_id) ORDER BY e.doc_id, e.chunk_id")
  dbDisconnect(con, shutdown = TRUE)
  input <- paste0(prefix, ch$context, "\n", ch$text)
  ch$md5 <- vapply(input, digest::digest, "", algo = "md5", serialize = FALSE, USE.NAMES = FALSE)

  path <- lane_path(cfg, tag)
  old <- NULL
  meta <- lane_meta(path)
  if (!is.null(meta) && identical(meta$model, model) && identical(meta$prefix, prefix)) {
    oc <- dbConnect(duckdb(), path, read_only = TRUE, array = "matrix")
    old <- dbGetQuery(oc, "SELECT doc_id, chunk_id, md5, embedding FROM emb")
    dbDisconnect(oc, shutdown = TRUE)
  }
  key <- paste(ch$doc_id, ch$chunk_id, ch$md5)
  reuse <- if (is.null(old)) rep(NA_integer_, nrow(ch)) else match(key, paste(old$doc_id, old$chunk_id, old$md5))
  todo <- which(is.na(reuse))
  message(sprintf("%s (%s): %d passages, %d to embed", tag, model, nrow(ch), length(todo)))

  embed <- function(x) httr2::request(paste0(sub("/+$", "", cfg$ollama_base_url), "/api/embed")) |>
    httr2::req_body_json(list(model = model, input = as.list(x), keep_alive = -1, truncate = TRUE)) |>
    httr2::req_timeout(600) |> httr2::req_retry(max_tries = 3) |>
    httr2::req_perform() |> httr2::resp_body_json(simplifyVector = TRUE)
  vecs <- vector("list", nrow(ch))
  if (!is.null(old)) {
    em <- as.matrix(old$embedding)
    vecs[!is.na(reuse)] <- lapply(reuse[!is.na(reuse)], function(r) em[r, ])
  }
  t0 <- Sys.time()
  for (b in split(todo, ceiling(seq_along(todo) / batch))) {
    e <- embed(input[b])$embeddings
    for (k in seq_along(b)) vecs[[b[k]]] <- e[k, ]
    done <- match(b[length(b)], todo)
    if (done %% (batch * 50) < batch)
      message(sprintf("%s: %d/%d, %.1f min", tag, done, length(todo), as.numeric(Sys.time() - t0, units = "mins")))
  }
  dims <- length(vecs[[1]])

  # Written beside the old file and moved over it, so a running app never
  # attaches a half-written lane.
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  tmp <- paste0(path, ".building")
  unlink(c(tmp, paste0(tmp, ".wal")))
  oc <- dbConnect(duckdb(), tmp)
  dbExecute(oc, sprintf("CREATE TABLE emb (doc_id INTEGER, chunk_id INTEGER, md5 VARCHAR, embedding FLOAT[%d])", dims))
  df <- data.frame(doc_id = ch$doc_id, chunk_id = ch$chunk_id, md5 = ch$md5)
  df$embedding <- vecs
  duckdb::duckdb_register(oc, "tmp", df)
  dbExecute(oc, sprintf("INSERT INTO emb SELECT doc_id, chunk_id, md5, embedding::FLOAT[%d] FROM tmp", dims))
  dbWriteTable(oc, "meta", data.frame(model = model, prefix = prefix, passages = nrow(ch), dims = dims,
                                      store_mtime = store_mtime, built = format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
  dbDisconnect(oc, shutdown = TRUE)
  file.rename(tmp, path)
  message(sprintf("%s: %d embedded, %d kept, %.1f min -> %s", tag, length(todo), nrow(ch) - length(todo),
                  as.numeric(Sys.time() - t0, units = "mins"), path))
  invisible(path)
}

#' The sentence store: one vector per sentence search may quote, made with
#' the model that embeds questions, keyed by a hash of the sentence. Without
#' it, choosing the quote embeds 25-30 sentences while the reader waits,
#' about two thirds of a search's time; with it, a search embeds only its
#' question. The vectors are the ones search would have made, so quotes do
#' not change. Sentences already stored keep their vectors, so after an
#' ingest only a new letter's sentences are embedded.
#'
#'   Rscript -e 'source("R/lanes.R"); build_sentences()'
build_sentences <- function(cfg = kb_config(), batch = 64L) {
  if (!exists("excerpt_sentences", mode = "function")) {
    d <- normalizePath(getwd(), winslash = "/")
    while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
    source(file.path(d, "R", "search.R"))
  }
  if (!file.exists(cfg$store_path)) stop("No index at ", cfg$store_path, ". Run ingest_all() first.", call. = FALSE)
  model <- main_embed_model(cfg)
  con <- dbConnect(duckdb(), cfg$store_path, read_only = TRUE)
  ch <- dbGetQuery(con, "SELECT e.page, d.text[e.start:e.end] AS text
                           FROM embeddings e JOIN documents d USING (doc_id) ORDER BY e.doc_id, e.chunk_id")
  dbDisconnect(con, shutdown = TRUE)
  s <- unique(unlist(lapply(seq_len(nrow(ch)), function(j) {
    x <- excerpt_sentences(ch$text[j], ch$page[j])$s
    x[lengths(strsplit(x, "\\s+")) >= QUOTE_MIN_WORDS]
  })))
  key <- sentence_key(s)

  path <- lane_path(cfg, "sentences")
  old <- NULL
  meta <- lane_meta(path)
  if (!is.null(meta) && identical(meta$model, model)) {
    oc <- dbConnect(duckdb(), path, read_only = TRUE, array = "matrix")
    old <- dbGetQuery(oc, "SELECT md5, embedding FROM sent")
    dbDisconnect(oc, shutdown = TRUE)
  }
  reuse <- if (is.null(old)) rep(NA_integer_, length(s)) else match(key, old$md5)
  todo <- which(is.na(reuse))
  message(sprintf("sentences (%s): %d to quote from, %d to embed", model, length(s), length(todo)))

  # The same call search makes for a question, so the vectors are the same.
  embed <- if (identical(cfg$embed_provider, "ollama")) {
    m <- sub("^ollama:", "", model)
    function(x) httr2::request(paste0(sub("/+$", "", cfg$ollama_base_url), "/api/embed")) |>
      httr2::req_body_json(list(model = m, input = as.list(x), keep_alive = -1)) |>
      httr2::req_timeout(600) |> httr2::req_retry(max_tries = 3) |>
      httr2::req_perform() |> httr2::resp_body_json(simplifyVector = TRUE) |> _$embeddings
  } else kb_embedder(cfg)
  em <- NULL
  if (!is.null(old) && any(!is.na(reuse))) {
    o <- as.matrix(old$embedding)
    em <- matrix(NA_real_, length(s), ncol(o))
    em[!is.na(reuse), ] <- o[reuse[!is.na(reuse)], , drop = FALSE]
  }
  t0 <- Sys.time()
  for (b in split(todo, ceiling(seq_along(todo) / batch))) {
    e <- embed(s[b])
    if (is.null(em)) em <- matrix(NA_real_, length(s), ncol(e))
    em[b, ] <- e
    done <- match(b[length(b)], todo)
    if (done %% (batch * 100) < batch)
      message(sprintf("sentences: %d/%d, %.1f min", done, length(todo), as.numeric(Sys.time() - t0, units = "mins")))
  }
  dims <- ncol(em)

  # Written beside the old file and moved over it, as a lane is.
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  tmp <- paste0(path, ".building")
  unlink(c(tmp, paste0(tmp, ".wal")))
  oc <- dbConnect(duckdb(), tmp)
  dbExecute(oc, sprintf("CREATE TABLE sent (md5 VARCHAR, embedding FLOAT[%d])", dims))
  df <- data.frame(md5 = key)
  df$embedding <- lapply(seq_len(nrow(em)), function(i) em[i, ])
  duckdb::duckdb_register(oc, "tmp", df)
  dbExecute(oc, sprintf("INSERT INTO sent SELECT md5, embedding::FLOAT[%d] FROM tmp", dims))
  # A search looks up 25-30 sentences by hash: 0.6 ms with this index, 27
  # without (the scan reads every vector to return a few).
  dbExecute(oc, "CREATE UNIQUE INDEX sent_md5 ON sent (md5)")
  dbWriteTable(oc, "meta", data.frame(model = model, sentences = length(s), dims = dims,
                                      built = format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
  dbDisconnect(oc, shutdown = TRUE)
  file.rename(tmp, path)
  message(sprintf("sentences: %d embedded, %d kept, %.1f min -> %s", length(todo), length(s) - length(todo),
                  as.numeric(Sys.time() - t0, units = "mins"), path))
  invisible(path)
}

#' Every lane this installation builds, and the sentence store, after an
#' ingest. A lane that fails
#' (Ollama down, model not pulled) is reported and skipped: search works
#' without it, a little less well.
build_lanes <- function(cfg = kb_config()) {
  for (tag in names(LANE_SPECS)) {
    if (!nzchar(lane_model(cfg, tag))) next
    tryCatch(build_lane(tag, cfg = cfg), error = function(e)
      message(sprintf("%s lane not built: %s. Search runs without it; build it later with build_lane(\"%s\").",
                      tag, conditionMessage(e), tag)))
  }
  tryCatch(build_sentences(cfg), error = function(e)
    message(sprintf("Sentence store not built: %s. Search runs without it, slower; build it later with build_sentences().",
                    conditionMessage(e))))
}
