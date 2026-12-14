# Readiness: what this installation has, what it lacks, and what that costs.
#
# A fresh clone has code and nothing else. The letters, the chunk store and
# the graph are built locally and gitignored; the embedding model and any
# language model run on the user's own machine. The search app must start
# without any of them and must SAY what is missing. A missing index and a
# search that found nothing are different facts, and a reader cannot tell
# them apart unless the app does.
#
# Each check reports:
#
#   status   ok | missing | optional
#   detail   what was found, in numbers where there are numbers
#   affects  what degrades, and how
#   fix      the command that resolves it
#
# Checks are cheap (file stats, a few COUNT queries, one local HTTP call)
# and run once at app start; the Status panel can re-run them.

suppressPackageStartupMessages({ library(DBI); library(duckdb) })

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d)
    d <- dirname(d)
  for (f in c("fetch_common.R", "config.R", "lanes.R")) source(file.path(d, "R", f))
})

kb_data_dir <- function() dirname(kb_paths()$catalog)

readiness_row <- function(id, label, status, detail, affects, fix, reader = NA_character_)
  data.frame(id = id, label = label, status = status, detail = detail,
             affects = affects, fix = fix, reader = reader, stringsAsFactors = FALSE)

#' Run a query against a DuckDB file without holding it open. NULL on any
#' failure: a store that exists but cannot be read is reported as unreadable,
#' not as empty.
duck_count <- function(path, sql) {
  if (!file.exists(path)) return(NULL)
  con <- tryCatch(suppressMessages(
    dbConnect(duckdb(), path, read_only = TRUE, array = "matrix")),
    error = function(e) NULL)
  if (is.null(con)) return(NULL)
  on.exit(dbDisconnect(con, shutdown = TRUE))
  tryCatch(dbGetQuery(con, sql), error = function(e) NULL)
}

#' Is the embedding model reachable? Search embeds every question, so without
#' it the meaning lane is off and search falls back to words alone.
kb_embed_status <- function(cfg = kb_config()) {
  if (identical(cfg$embed_provider, "openai"))
    return(list(ok = nzchar(Sys.getenv("OPENAI_API_KEY")),
                detail = if (nzchar(Sys.getenv("OPENAI_API_KEY"))) "OpenAI embeddings"
                         else "KB_EMBED_PROVIDER=openai but OPENAI_API_KEY is not set"))
  if (identical(cfg$embed_provider, "azure"))
    return(list(ok = nzchar(Sys.getenv("AZURE_OPENAI_API_KEY")),
                detail = "Azure OpenAI embeddings"))
  model <- if (nzchar(cfg$embed_model)) cfg$embed_model else "nomic-embed-text"
  tags <- tryCatch(
    httr2::request(paste0(sub("/+$", "", cfg$ollama_base_url), "/api/tags")) |>
      httr2::req_timeout(3) |> httr2::req_perform() |> httr2::resp_body_json(),
    error = function(e) NULL)
  if (is.null(tags))
    return(list(ok = FALSE, detail = sprintf("Ollama is not answering at %s", cfg$ollama_base_url)))
  have <- vapply(tags$models, function(m) m$name %||% "", "")
  ok <- any(have == model | sub(":latest$", "", have) == model)
  list(ok = ok, detail = if (ok) sprintf("Ollama, %s", model)
                         else sprintf("Ollama is running but has no %s model", model))
}

#' Run every check. Returns a data frame, one row per component.
kb_readiness <- function(cfg = kb_config()) {
  data_dir <- dirname(cfg$catalog)
  root <- kb_root()
  rows <- list()
  # Paths as the operator will recognise them: relative to the project when
  # inside it, in full when LHPC_DATA_DIR or KB_STORE points elsewhere.
  shown <- function(path) {
    path <- normalizePath(path, winslash = "/", mustWork = FALSE)
    r <- paste0(normalizePath(root, winslash = "/"), "/")
    if (startsWith(path, r)) substring(path, nchar(r) + 1) else path
  }

  # --- the index --------------------------------------------------------------
  st <- duck_count(cfg$store_path, "SELECT count(*) AS n, count(DISTINCT policy_number) AS letters
                                      FROM chunks WHERE plan_id = 'dhcs_apl'")
  rows$store <- readiness_row("store", "Search index",
    if (!is.null(st) && st$n[1] > 0) "ok" else "missing",
    if (!is.null(st) && st$n[1] > 0)
      sprintf("%s passages from %s letters", format(st$n[1], big.mark = ","), st$letters[1])
    else if (file.exists(cfg$store_path)) "the index file exists but has no readable passages"
    else paste(shown(cfg$store_path), "not found"),
    "Search has nothing to search. Questions return a notice instead of results.",
    "Rscript -e 'source(\"R/fetch.R\"); fetch_all(\"dhcs_apl\")'  then  Rscript -e 'source(\"R/ingest.R\"); ingest_all()'")

  # --- the embedding model --------------------------------------------------
  em <- kb_embed_status(cfg)
  # Reachable is not enough. Embed one fixed phrase: it must come back, and
  # at the length the index was built with. A key with no credits, or a .env
  # naming another model, passes the check above and fails every search.
  if (em$ok) {
    pr <- kb_embed_probe(cfg)
    bad <- if (pr$ok) kb_embed_mismatch(
      kb_embed_dim_of(duck_count(cfg$store_path, KB_EMBED_DIM_SQL)$data_type), pr$dim, cfg)
    if (!pr$ok) em <- list(ok = FALSE, detail = pr$detail, fix = pr$fix)
    else if (!is.null(bad)) em <- list(ok = FALSE, detail = bad$detail, fix = bad$fix)
  }
  rows$embed <- readiness_row("embed", "Embedding model",
    if (em$ok) "ok" else "missing", em$detail,
    "Search matches on words only, so questions worded differently from the letters find less.",
    em$fix %||% sprintf("Install and start Ollama (https://ollama.com), then: ollama pull nomic-embed-text. It is expected at %s; set KB_OLLAMA_URL if it runs elsewhere.", cfg$ollama_base_url))

  # --- the second embedding model (optional) --------------------------------
  model2 <- lane_model(cfg, "gemma")
  if (nzchar(model2)) {
    lf <- lane_fresh(cfg, "gemma")
    rows$lane <- readiness_row("lane", "Second embedding model (optional)",
      if (lf$ok) "ok" else "optional", lf$detail,
      "Search uses one embedding model instead of two, and finds the right letter first less often (0.54 against 0.63 on the harder question set).",
      sprintf("ollama pull %s  then  Rscript -e 'source(\"R/lanes.R\"); build_lane(\"gemma\")'  (about 15 minutes on a laptop; ingest_all() keeps it current after that)", model2))
  }

  # --- the sentence store (optional) ------------------------------------------
  sp <- lane_path(cfg, "sentences")
  sm <- lane_meta(sp)
  s_ok <- !is.null(sm) && identical(sm$model, main_embed_model(cfg))
  rows$sentences <- readiness_row("sentences", "Sentence store (optional)",
    if (s_ok) "ok" else "optional",
    if (s_ok) sprintf("%s sentences, %s", format(sm$sentences, big.mark = ","), sub("^[^:]+:", "", sm$model))
    else if (is.null(sm)) "not built"
    else sprintf("built with %s, but questions are embedded with %s", sm$model, main_embed_model(cfg)),
    "Each search embeds the sentences it may quote while the reader waits, about a quarter of a second more per search.",
    "Rscript -e 'source(\"R/lanes.R\"); build_sentences()'  (about 5 minutes on a laptop; ingest_all() keeps it current after that)")

  # --- the graph ------------------------------------------------------------
  gp <- file.path(data_dir, "lhpc_graph.duckdb")
  g <- duck_count(gp, "SELECT (SELECT count(*) FROM nodes) AS nodes,
                              (SELECT count(*) FROM edges) AS edges,
                              (SELECT count(*) FROM edges WHERE relationship_type = 'supersedes') AS sup")
  rows$graph <- readiness_row("graph", "Letter graph",
    if (!is.null(g) && g$edges[1] > 0) "ok" else "missing",
    if (!is.null(g) && g$edges[1] > 0)
      sprintf("%s nodes, %s links, %s supersessions",
              format(g$nodes[1], big.mark = ","), format(g$edges[1], big.mark = ","),
              format(g$sup[1], big.mark = ","))
    else if (file.exists(gp)) paste(shown(gp), "exists but cannot be read; rebuild it")
    else paste(shown(gp), "not found"),
    "Letters are shown without status: nothing can say which letter replaced which, or whether one is current.",
    "Rscript -e 'source(\"R/graph.R\"); build_graph()'  (needs the index)")

  # --- the PDFs -------------------------------------------------------------
  pdfs <- if (dir.exists(file.path(cfg$pdf_dir, "dhcs_apl")))
    list.files(file.path(cfg$pdf_dir, "dhcs_apl"), pattern = "\\.pdf$", ignore.case = TRUE)
  else character()
  # With the PDFs, letters open from this server (KB_VIEWER=auto); without
  # them, from dhcs.ca.gov, and the PDFs are only read to build the index.
  # Only KB_VIEWER=local makes them required.
  local_viewer <- identical(kb_viewer(cfg), "local")
  rows$pdfs <- readiness_row("pdfs", "Letter PDFs",
    if (length(pdfs)) "ok" else if (local_viewer) "missing" else "optional",
    paste0(if (length(pdfs)) sprintf("%s PDFs", format(length(pdfs), big.mark = ","))
           else paste0(shown(file.path(cfg$pdf_dir, "dhcs_apl")), "/ is empty"),
           if (local_viewer) "; letters open from this server" else "; letters open from the DHCS site"),
    if (local_viewer) "Results cannot open the letter at the cited page (KB_VIEWER=local)."
    else "The index cannot be built or refreshed here. Reading is unaffected: letters open from the DHCS site.",
    "Rscript -e 'source(\"R/fetch.R\"); fetch_all(\"dhcs_apl\")'")

  # --- currency: letters DHCS lists that the index does not have -------------
  man <- file.path(root, "plans", "manifests", "dhcs_apl_archive.json")
  if (file.exists(man)) {
    docs <- jsonlite::fromJSON(man, simplifyDataFrame = TRUE)$documents
    have <- vapply(seq_len(nrow(docs)), function(i) file.exists(file.path(cfg$pdf_dir, "dhcs_apl",
      paste0(safe_name(paste(docs$policy_number[i], docs$title[i])), ".pdf"))), logical(1))
    lacking <- docs[!have & !nzchar(docs$archive_url), , drop = FALSE]
    rows$apl_current <- readiness_row("apl_current", "Newest letters",
      if (!nrow(lacking)) "ok" else "behind",
      if (!nrow(lacking)) sprintf("every letter DHCS lists is here (%d)", sum(have))
      else {
        top <- lacking[order(lacking$date_published, lacking$policy_number, decreasing = TRUE), ][1, ]
        sprintf("%d letter%s DHCS has issued %s not in the Internet Archive yet, so fetching cannot get %s; the newest is %s, issued %s",
                nrow(lacking), if (nrow(lacking) == 1) "" else "s", if (nrow(lacking) == 1) "is" else "are",
                if (nrow(lacking) == 1) "it" else "them",
                top$policy_number, sub(" 0", " ", format(as.Date(top$date_published), "%b %d, %Y")))
      },
      "Search cannot draw on these letters. A letter they replace still shows as superseded, by name.",
      sprintf("Save the PDFs from DHCS into %s/, then fetch_all(\"dhcs_apl\") and ingest_all(). python3 scripts/refresh_apl_manifest.py lists the links.",
              shown(Sys.getenv("KB_APL_INBOX", file.path(data_dir, "inbox")))),
      reader = if (nrow(lacking)) {
        top <- lacking[order(lacking$date_published, lacking$policy_number, decreasing = TRUE), ][1, ]
        sprintf("%d of DHCS's newest letters cannot be searched here yet; the newest is %s, issued %s. Where one replaces a letter shown here, the result says so and links to it on the DHCS site.",
                nrow(lacking), top$policy_number, sub(" 0", " ", format(as.Date(top$date_published), "%b %d, %Y")))
      } else NA_character_)
  }

  # --- the language model (optional) ----------------------------------------
  # Optional when no model is named; missing when one is named but cannot
  # be used (no key, not pulled), since the operator meant it to work.
  chat <- kb_chat_status(cfg)
  named <- nzchar(cfg$chat_model)
  rows$llm <- readiness_row("llm", if (named && !chat$ok) "Language model" else "Language model (optional)",
    if (chat$ok) "ok" else if (named) "missing" else "optional", chat$detail,
    paste("Search works without it. With it, the app can write a short answer that cites the letters search found.",
          if (own_model_allowed()) "Readers can also bring their own model and key in Answer settings." else ""),
    "In .env set KB_CHAT_PROVIDER (ollama, openai, anthropic, google or azure), KB_CHAT_MODEL and the provider's key")

  out <- do.call(rbind, unname(rows))
  attr(out, "checked_at") <- Sys.time()
  out
}

#' Is one component usable?
ready <- function(r, id) isTRUE(r$status[r$id == id] == "ok")

#' Print warnings to the console. Called at app start so someone running
#' from a terminal sees the same facts as someone looking at the banner.
readiness_report <- function(r, app = "search") {
  miss <- r[r$status == "missing", ]
  behind <- r[r$status == "behind", ]
  if (!nrow(miss)) message("[", app, "] readiness: all components present.")
  else message("[", app, "] readiness: ", nrow(miss), " of ", nrow(r),
               " components missing. The app will run with reduced features.")
  for (i in seq_len(nrow(miss)))
    message(sprintf("  ! %-26s %s\n      fix: %s", miss$label[i], miss$detail[i], miss$fix[i]))
  for (i in seq_len(nrow(behind)))
    message(sprintf("  ~ %-26s %s\n      fix: %s", behind$label[i], behind$detail[i], behind$fix[i]))
  invisible(r)
}

# --- UI ----------------------------------------------------------------------

#' One line across the top of the app. A missing component is a warning:
#' some feature is off. Letters DHCS has issued that are not indexed yet is
#' a notice: everything works, but the newest guidance cannot be searched,
#' and a reader should know that. NULL when neither applies.
readiness_banner <- function(r) {
  # The language model is not part of search: a broken one shows in the
  # Status panel and the console, not as a reduced-mode banner to readers.
  miss <- r[r$status == "missing" & r$id != "llm", ]
  behind <- r[r$status == "behind", ]
  if (nrow(miss)) return(shiny::div(
    class = "alert alert-warning py-2 px-3 mb-3 d-flex justify-content-between gap-3 small", role = "status",
    shiny::div(shiny::strong("Reduced mode. "), paste0("Missing: ", paste(miss$label, collapse = ", "), ".")),
    shiny::actionLink("show_status", "Details")))
  if (nrow(behind)) return(shiny::div(
    class = "alert alert-light border py-2 px-3 mb-3 d-flex justify-content-between gap-3 small", role = "status",
    shiny::div(shiny::strong("Newest letters. "), if (is.na(behind$reader[1])) paste0(behind$detail[1], ".") else behind$reader[1]),
    shiny::actionLink("show_status", "Details")))
  NULL
}

#' Inline notice shown where a feature would have been.
readiness_notice <- function(r, id, what = NULL) {
  row <- r[r$id == id, ]
  if (!nrow(row) || row$status == "ok") return(NULL)
  shiny::div(class = "alert alert-secondary small mb-3", role = "status",
    shiny::strong(row$label, " is not available. "), what %||% row$affects,
    shiny::div(class = "mt-1", "To enable: ", shiny::tags$code(row$fix)))
}

#' The Status panel: every component, ready or not.
readiness_panel <- function(r) {
  badge <- function(s) shiny::span(
    class = paste("badge", switch(s, ok = "text-bg-success", missing = "text-bg-warning",
                                  behind = "text-bg-info", optional = "text-bg-secondary")),
    switch(s, ok = "ready", missing = "missing", behind = "behind", optional = "optional"))
  shiny::tagList(
    shiny::p(class = "small text-body-secondary",
      "What this installation has built, and what each missing piece costs. ",
      "Data is built locally and is not stored in git. Checked ",
      format(attr(r, "checked_at") %||% Sys.time(), "%H:%M:%S"), "."),
    shiny::tags$ul(class = "list-group mb-3", lapply(seq_len(nrow(r)), function(i)
      shiny::tags$li(class = "list-group-item",
        shiny::div(class = "d-flex justify-content-between align-items-start gap-2",
          shiny::div(shiny::strong(r$label[i]),
            shiny::div(class = "small text-body-secondary", r$detail[i])),
          badge(r$status[i])),
        if (r$status[i] != "ok") shiny::div(class = "small mt-2",
          shiny::div(r$affects[i]),
          shiny::div(class = "mt-1", shiny::tags$code(r$fix[i])))))),
    shiny::actionButton("readiness_recheck", "Re-check", class = "btn-outline-primary btn-sm"))
}
