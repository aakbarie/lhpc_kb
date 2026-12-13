# Install the R packages this project uses, then report what is built.
#
#   Rscript install.R            # packages for the two apps and the tests
#   Rscript install.R --all      # also the corpus pipeline (fetch, ingest, graph)
#
# Installs only what is missing, from CRAN. Safe to re-run. Ends with the
# same readiness report the apps print at startup, so you can see straight
# away which data components still need building (see docs/USER_GUIDE.md,
# chapter 5).

if (getRversion() < "4.3.0")
  stop("R 4.3 or later is required (found ", getRversion(), ").", call. = FALSE)

APPS <- c(
  "shiny", "bslib", "htmltools",        # the two Shiny apps
  "DBI", "duckdb",                      # ledger, chunk store and graph
  "jsonlite", "yaml", "digest", "uuid", # specs, ledger hashing
  "httr2",                              # every network call
  "ellmer",                             # assistant and interpreter (OpenAI)
  "DiagrammeR",                         # the causal diagram
  "MatchIt",                            # propensity score matching
  "testthat")                           # the three test suites

PIPELINE <- c(
  "ragnar",                             # chunk store: vector + BM25
  "pdftools",                           # PDF text by page
  "dplyr",
  "igraph",                             # small-world analysis
  "xml2")                               # sitemap crawling

want <- if ("--all" %in% commandArgs(TRUE)) c(APPS, PIPELINE) else APPS
missing <- want[!vapply(want, requireNamespace, logical(1), quietly = TRUE)]

if (length(missing)) {
  repos <- getOption("repos")
  if (is.null(repos) || identical(unname(repos["CRAN"]), "@CRAN@"))
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  message("Installing ", length(missing), " package(s): ", paste(missing, collapse = ", "))
  install.packages(missing)
  still <- missing[!vapply(missing, requireNamespace, logical(1), quietly = TRUE)]
  if (length(still))
    stop("These packages did not install: ", paste(still, collapse = ", "),
         ". Read the messages above; on Linux, pdftools needs libpoppler-cpp-dev.",
         call. = FALSE)
} else {
  message("All ", length(want), " packages are already installed.")
}

if (!"--all" %in% commandArgs(TRUE)) {
  pipe_missing <- PIPELINE[!vapply(PIPELINE, requireNamespace, logical(1), quietly = TRUE)]
  if (length(pipe_missing))
    message("\nTo build the policy corpus you will also need: ",
            paste(pipe_missing, collapse = ", "), "\n  Rscript install.R --all")
}

message("")
source(file.path("R", "readiness.R"))
r <- kb_readiness()
readiness_report(r, "instrument")
readiness_report(r, "analytics")
message("\nStart an app with:  Rscript run.R instrument   (or: Rscript run.R analytics)")
