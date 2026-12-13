# Readiness: what this installation has, what it lacks, and what that costs.
#
# A fresh clone has code and nothing else. The corpus (PDFs, chunk store,
# graph), the Synthea member cohort and the NIST catalog are all built
# locally and gitignored, and an LLM key is the user's own. Both apps must
# start without any of them, and must SAY what is missing rather than show
# blank panels that look like "no results". A missing store and an empty
# search result are different facts, and an operator cannot tell them apart
# unless the instrument does.
#
# One check list, shared by both apps, so the instrument and the analytics
# app cannot disagree about whether the corpus is built. Each check reports:
#
#   status   ok | missing | optional
#   detail   what was found, in numbers where there are numbers
#   affects  which feature degrades, and how
#   fix      the command that resolves it
#
# Checks are cheap (file stats, two COUNT queries) and run once at app
# start; the Status page can re-run them.

suppressPackageStartupMessages({ library(DBI); library(duckdb) })

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d)
    d <- dirname(d)
  for (f in c("fetch_common.R", "config.R")) source(file.path(d, "R", f))
})

kb_data_dir <- function() dirname(kb_paths()$catalog)

readiness_row <- function(id, label, status, detail, affects, fix, apps)
  data.frame(id = id, label = label, status = status, detail = detail,
             affects = affects, fix = fix, apps = paste(apps, collapse = ","),
             stringsAsFactors = FALSE)

#' Count rows in a DuckDB file without holding it open. NULL on any failure:
#' a store that exists but cannot be read is reported as unreadable, not as
#' empty.
duck_count <- function(path, sql) {
  if (!file.exists(path)) return(NULL)
  con <- tryCatch(suppressMessages(
    dbConnect(duckdb(), path, read_only = TRUE, array = "matrix")),
    error = function(e) NULL)
  if (is.null(con)) return(NULL)
  on.exit(dbDisconnect(con, shutdown = TRUE))
  tryCatch(dbGetQuery(con, sql), error = function(e) NULL)
}

#' Run every check. Returns a data frame, one row per component.
kb_readiness <- function(cfg = kb_config()) {
  data_dir <- dirname(cfg$catalog)
  root <- kb_root()
  rows <- list()

  # --- policy corpus: chunk store -------------------------------------------
  st <- duck_count(cfg$store_path,
                   "SELECT count(*) AS n, count(DISTINCT plan_id) AS plans FROM chunks")
  rows$store <- readiness_row("store", "Policy corpus (chunk store)",
    if (!is.null(st) && st$n[1] > 0) "ok" else "missing",
    if (!is.null(st) && st$n[1] > 0)
      sprintf("%s passages across %d plans", format(st$n[1], big.mark = ","), st$plans[1])
    else if (file.exists(cfg$store_path)) "store file exists but has no readable chunks"
    else "data/lhpc.ragnar.duckdb not found",
    "Instrument: gate text on Apply, the Policy Search page and the Assist passages are empty.",
    "Fetch and ingest the corpus: Rscript -e 'source(\"R/fetch.R\"); fetch_all()' then Rscript -e 'source(\"R/ingest.R\"); ingest_all()'",
    "instrument")

  # --- APL currency: letters DHCS lists that the corpus does not have --------
  man <- file.path(root, "plans", "manifests", "dhcs_apl_archive.json")
  if (file.exists(man)) {
    docs <- jsonlite::fromJSON(man, simplifyDataFrame = TRUE)$documents
    have <- vapply(seq_len(nrow(docs)), function(i) file.exists(file.path(cfg$pdf_dir, "dhcs_apl",
      paste0(safe_name(paste(docs$policy_number[i], docs$title[i])), ".pdf"))), logical(1))
    lacking <- docs[!have & !nzchar(docs$archive_url), , drop = FALSE]
    newest <- if (nrow(lacking)) max(lacking$date_published) else ""
    rows$apl_current <- readiness_row("apl_current", "Newest All Plan Letters",
      if (!nrow(lacking)) "ok" else "missing",
      if (!nrow(lacking)) sprintf("every letter DHCS lists is in the corpus (%d)", sum(have))
      else sprintf("%d letter(s) DHCS lists are not in the corpus, the newest issued %s (%s)",
                   nrow(lacking), newest, paste(utils::head(rev(sort(lacking$policy_number)), 3), collapse = ", ")),
      "Answers and search cannot draw on these letters; a letter they supersede still shows as superseded, by name.",
      "Save the PDFs from DHCS into data/inbox/, then fetch_all(\"dhcs_apl\") and ingest_all(). python3 scripts/refresh_apl_manifest.py lists the links.",
      "instrument")
  }

  # --- source PDFs ----------------------------------------------------------
  pdfs <- if (dir.exists(cfg$pdf_dir))
    list.files(cfg$pdf_dir, pattern = "\\.pdf$", recursive = TRUE, ignore.case = TRUE)
  else character()
  rows$pdfs <- readiness_row("pdfs", "Source PDFs",
    if (length(pdfs)) "ok" else "missing",
    if (length(pdfs)) sprintf("%s PDFs in %d plan folders",
                              format(length(pdfs), big.mark = ","),
                              length(unique(dirname(pdfs))))
    else "data/pdf/ is empty",
    "Instrument: OPEN PDF links are hidden, because there is no document to open.",
    "Rscript -e 'source(\"R/fetch.R\"); fetch_all()'",
    "instrument")

  # --- policy graph ---------------------------------------------------------
  gp <- file.path(data_dir, "lhpc_graph.duckdb")
  g <- duck_count(gp, "SELECT (SELECT count(*) FROM nodes) AS nodes,
                              (SELECT count(*) FROM edges) AS edges")
  rows$graph <- readiness_row("graph", "Policy graph",
    if (!is.null(g) && g$edges[1] > 0) "ok" else "missing",
    if (!is.null(g) && g$edges[1] > 0)
      sprintf("%s nodes, %s edges", format(g$nodes[1], big.mark = ","),
              format(g$edges[1], big.mark = ","))
    else "data/lhpc_graph.duckdb not found",
    "Instrument: no 'Applicable plan policies' on Apply; Policy Search cannot mark letters Superseded.",
    "Rscript -e 'source(\"R/graph.R\"); build_graph()'  (needs the chunk store)",
    "instrument")

  # --- language model -------------------------------------------------------
  chat <- kb_chat_status(cfg)
  rows$llm <- readiness_row("llm", "Language model",
    if (chat$ok) "ok" else "missing",
    chat$detail,
    "Instrument Assist returns passages but no answer; the Analytics Reading page cannot interpret.",
    if (identical(cfg$chat_provider, "ollama"))
      paste0("ollama pull ", if (nzchar(cfg$chat_model)) cfg$chat_model else "<model>",
             "  (and set KB_CHAT_MODEL in .env)")
    else "In .env set OPENAI_API_KEY=...  or run locally: KB_CHAT_PROVIDER=ollama and KB_CHAT_MODEL=<model>",
    c("instrument", "analytics"))

  # --- member cohort --------------------------------------------------------
  cp <- file.path(root, "analytics", "data", "member_cohort.csv")
  nco <- if (file.exists(cp)) tryCatch(nrow(utils::read.csv(cp)), error = function(e) 0L) else 0L
  rows$cohort <- readiness_row("cohort", "Synthea member cohort",
    if (nco > 0) "ok" else "missing",
    if (nco > 0) sprintf("%d synthetic members", nco)
    else "analytics/data/member_cohort.csv not found",
    "Analytics and the ledger seeder use a built-in parametric cohort instead (labelled on screen).",
    "python3 analytics/scripts/build_member_cohort.py <synthea_fhir_dir>",
    c("analytics"))

  # --- decision ledger ------------------------------------------------------
  lp <- Sys.getenv("KB_LEDGER", file.path(data_dir, "ledger.duckdb"))
  le <- duck_count(lp, "SELECT count(*) AS n,
                           count(DISTINCT case_id) FILTER (WHERE event_type = 'case.created') AS cases
                         FROM ledger")
  ncase <- if (is.null(le)) 0L else le$cases[1]
  rows$ledger <- readiness_row("ledger", "Decision ledger history",
    if (ncase > 0) "ok" else "missing",
    if (!is.null(le)) sprintf("%s events, %s cases", format(le$n[1], big.mark = ","),
                              format(ncase, big.mark = ","))
    else "no ledger yet (created on first write)",
    "Analytics: the 'Instrument ledger' data source has no cases to analyse.",
    "Rscript instrument/scripts/seed_history.R",
    c("analytics"))

  # --- NIST catalog ---------------------------------------------------------
  np <- file.path(data_dir, "nist_800_53.json")
  rows$nist <- readiness_row("nist", "NIST SP 800-53 catalog",
    if (file.exists(np)) "ok" else "optional",
    if (file.exists(np)) "data/nist_800_53.json present" else "not built (not needed by the apps)",
    "Only the command-line Control Passport report needs it.",
    "python3 scripts/build_nist_catalog.py <oscal_content_dir>",
    c("instrument"))

  out <- do.call(rbind, unname(rows))
  attr(out, "checked_at") <- Sys.time()
  out
}

#' The rows that matter to one app.
readiness_for <- function(r, app) r[vapply(strsplit(r$apps, ","), function(a) app %in% a, TRUE), ]

#' Is one component usable?
ready <- function(r, id) isTRUE(r$status[r$id == id] == "ok")

#' Print warnings to the console. Called at app start so someone running
#' from a terminal sees the same facts as someone looking at the banner.
readiness_report <- function(r, app) {
  r <- readiness_for(r, app)
  miss <- r[r$status == "missing", ]
  if (!nrow(miss)) {
    message("[", app, "] readiness: all components present.")
    return(invisible(r))
  }
  message("[", app, "] readiness: ", nrow(miss), " of ", nrow(r),
          " components missing. The app will run with reduced features.")
  for (i in seq_len(nrow(miss)))
    message(sprintf("  ! %-28s %s\n      fix: %s", miss$label[i], miss$detail[i], miss$fix[i]))
  invisible(r)
}

# --- UI ----------------------------------------------------------------------

#' Banner across the top of the app. NULL when nothing is missing.
readiness_banner <- function(r, app, status_tab = "Status") {
  r <- readiness_for(r, app)
  miss <- r[r$status == "missing", ]
  if (!nrow(miss)) return(NULL)
  shiny::div(class = "cau-strip p-2 mb-3 d-flex justify-content-between align-items-start gap-3",
    style = "font-size:13px;",
    shiny::div(
      shiny::strong(sprintf("Reduced mode: %d of %d components missing. ", nrow(miss), nrow(r))),
      paste(miss$label, collapse = " · "), ". ",
      "Features that need them show a warning in place of their content."),
    shiny::tags$a(href = "#", class = "cau-badge",
      style = paste0("background:", CAU$strip_fg, ";color:#fff;text-decoration:none;"),
      onclick = sprintf(paste0(
        "var l=[].slice.call(document.querySelectorAll('a.nav-link'))",
        ".filter(function(a){return a.textContent.trim()==='%s'})[0];",
        "if(l){l.click();}return false;"), status_tab),
      "SEE STATUS"))
}

#' Inline warning shown where a feature would have been.
readiness_notice <- function(r, id, what = NULL) {
  row <- r[r$id == id, ]
  if (!nrow(row) || row$status == "ok") return(NULL)
  shiny::div(class = "cau-strip p-3 mb-3", style = "font-size:13px;",
    eyebrow(paste(row$label, "· not available")),
    shiny::div(class = "mt-1", what %||% row$affects),
    shiny::div(class = "mt-2", style = "font-size:12px;",
      shiny::strong("To enable: "), shiny::tags$code(style = paste0("color:", CAU$strip_fg, ";"), row$fix)))
}

#' The full Status page.
readiness_panel <- function(r, app) {
  r <- readiness_for(r, app)
  badge <- function(s) cau_badge(switch(s, ok = "ready", missing = "missing", optional = "optional"),
                                 switch(s, ok = "done", missing = "warn", optional = "pending"))
  shiny::tagList(
    shiny::div(class = "d-flex justify-content-between align-items-end mb-2",
      shiny::div(eyebrow(pulse = TRUE, "Installation status"),
        shiny::div(style = paste0("font-size:13px;color:", CAU$ink_soft, ";margin-top:4px;max-width:80ch;"),
          "What this installation has built, and what each missing piece costs. ",
          "Data files are built locally and are not stored in git; see the User Guide, ",
          "chapter 5, for the full build.")),
      shiny::div(style = paste0("font-family:", CAU$mono, ";font-size:11px;color:", CAU$ink_soft, ";"),
        "checked ", format(attr(r, "checked_at") %||% Sys.time(), "%H:%M:%S"))),
    shiny::div(class = "cau-panel", lapply(seq_len(nrow(r)), function(i)
      shiny::div(class = "p-3 border-bottom",
        shiny::div(class = "d-flex justify-content-between align-items-start",
          shiny::div(shiny::strong(r$label[i]),
            shiny::div(style = paste0("font-size:12.5px;color:", CAU$ink_soft, ";"), r$detail[i])),
          badge(r$status[i])),
        if (r$status[i] != "ok") shiny::div(class = "mt-2", style = "font-size:12.5px;",
          shiny::div(r$affects[i]),
          shiny::div(class = "mt-1", shiny::tags$code(r$fix[i])))))),
    shiny::div(class = "mt-3", shiny::actionButton("readiness_recheck", "Re-check", class = "btn-primary")))
}
