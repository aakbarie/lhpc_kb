# Install the R packages this project uses, then report what is built.
#
#   Rscript install.R            # packages for the search app and the tests
#   Rscript install.R --all      # also the build pipeline (fetch, ingest, graph)
#
# Installs only what is missing, from CRAN. Safe to re-run. Ends with the
# same readiness report the app prints at startup, so you can see straight
# away which data components still need building (see docs/USER_GUIDE.md).

if (getRversion() < "4.3.0")
  stop("R 4.3 or later is required (found ", getRversion(), ").", call. = FALSE)

APPS <- c(
  "shiny", "bslib", "htmltools",        # the search app
  "DBI", "duckdb",                      # the index and the graph
  "ragnar",                             # the index: vectors and BM25
  "igraph",                             # graph ranking
  "jsonlite", "yaml", "digest",         # manifests, registry, file pins
  "httr2",                              # Ollama and every download
  "ellmer",                             # the optional answer writer
  "testthat")                           # the test suite

PIPELINE <- c(
  "pdftools",                           # PDF text by page
  "dplyr",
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
    message("\nTo build the index yourself you will also need: ",
            paste(pipe_missing, collapse = ", "), "\n  Rscript install.R --all")
}

message("")
source(file.path("R", "readiness.R"))
r <- kb_readiness()
readiness_report(r)
message("\nStart the app with:  Rscript run.R")
