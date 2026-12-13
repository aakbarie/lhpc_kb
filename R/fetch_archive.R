# Archive fetcher: documents downloaded from the Internet Archive's copies.
#
# For sources that challenge every scripted request (DHCS's All Plan Letters
# sit behind Incapsula), the manifest fetcher needs a browser session cookie,
# and that cannot be committed or expected of someone who has just cloned the
# repository. The Internet Archive has already captured these PDFs, so this
# fetcher reads its copies instead and never requests the challenged site.
#
# The manifest (plans/manifests/<manifest>, built by
# scripts/build_apl_archive_manifest.py) records, per document, the archive
# capture that holds a whole PDF and the SHA-256 of those bytes. Every file
# must start %PDF (not a challenge or error page) and end %%EOF (some
# captures stop at exactly 1 MiB, and a truncated PDF ingests as a short
# document with no error). The SHA-256 pin then says whether the bytes are
# the ones the manifest describes; see archive_get().
#
# A local mirror can stand in for the download: set KB_APL_MIRROR to a folder
# laid out as the manifest's `mirror_path` (apl_agent's v2/data/pdfs/ is),
# and files there are copied when they match the pin. The bytes are identical
# to an archive download, so the result is too — it just takes seconds
# rather than the ~8 minutes the archive's polite rate allows.

archive_manifest_path <- function(plan)
  file.path(kb_root(), "plans", "manifests",
            plan$manifest %||% paste0(plan$plan_id, "_archive.json"))

#' Does a raw vector contain a byte string? Matching on raw bytes, because a
#' PDF is binary and converting it to a character string fails in UTF-8
#' locales on the first invalid byte.
raw_has <- function(x, pat) length(grepRaw(charToRaw(pat), x, fixed = TRUE)) > 0

#' Is this file a whole PDF? %PDF at the start and %%EOF near the end.
pdf_whole <- function(path) {
  if (!file.exists(path) || file.size(path) < 64) return(FALSE)
  con <- file(path, "rb"); on.exit(close(con))
  head <- readBin(con, "raw", 1024)
  seek(con, max(0, file.size(path) - 2048))
  tail <- readBin(con, "raw", 2048)
  raw_has(head, "%PDF") && raw_has(tail, "%%EOF")
}

sha256_file <- function(path) digest::digest(file = path, algo = "sha256")

archive_catalog <- function(plan) {
  path <- archive_manifest_path(plan)
  if (!file.exists(path))
    stop("[", plan$plan_id, "] no archive manifest at ", path,
         " — build it with scripts/build_apl_archive_manifest.py")
  m <- fromJSON(path, simplifyDataFrame = FALSE)
  message("[", plan$plan_id, "] archive manifest of ", length(m$documents),
          " documents (harvested ", m$harvested %||% "?", ")")
  lob_default <- paste(plan$lines_of_business %||% "medi-cal", collapse = ",")
  rows <- lapply(m$documents, function(d) catalog_row(
    plan_id          = plan$plan_id,
    line_of_business = d$line_of_business %||% lob_default,
    doc_id           = sub("^https?://", "", d$source_url),
    policy_number    = d$policy_number %||% "",
    title            = d$title %||% "",
    department       = d$department %||% "Unspecified",
    date_published   = d$date_published %||% "",
    doc_kind         = d$doc_kind %||% "policy",
    # The DHCS address, not the archive's: the catalog records where the
    # document is published, and the archive is only how it was obtained.
    source_url       = d$source_url,
    filename         = paste0(safe_name(paste(d$policy_number %||% "", d$title %||% "")), ".pdf")))
  cat <- do.call(rbind, rows)
  cat$.archive_url <- vapply(m$documents, function(d) d$archive_url %||% "", "")
  cat$.sha256 <- vapply(m$documents, function(d) d$sha256 %||% "", "")
  cat$.mirror <- vapply(m$documents, function(d) d$mirror_path %||% "", "")
  dedupe_filenames(cat)
}

#' Get one document into `dest`, from the mirror if it has the pinned copy,
#' otherwise from the archive. TRUE when a whole PDF is on disk afterwards.
#'
#' The pin decides more for the mirror than for a download. A mirror file
#' with different bytes is the wrong file, so it is skipped. A download with
#' different bytes is the archive serving the capture differently, which
#' happens; a whole PDF is still kept, with a warning naming it, because the
#' %PDF/%%EOF guard is what protects the ingest.
archive_get <- function(url, sha256, mirror_file, dest, delay = 1, refresh = FALSE) {
  pinned <- function(p) pdf_whole(p) && (!nzchar(sha256) || identical(sha256_file(p), sha256))
  if (!refresh && pdf_whole(dest)) return(TRUE)

  if (nzchar(mirror_file) && pinned(mirror_file))
    return(file.copy(mirror_file, dest, overwrite = TRUE))

  tmp <- paste0(dest, ".part")
  on.exit(unlink(tmp))
  ok <- tryCatch({
    kb_request(url, UA_DEFAULT, delay) |> req_perform(path = tmp)
    TRUE
  }, error = function(e) {
    warning("failed ", basename(dest), ": ", conditionMessage(e), call. = FALSE); FALSE
  })
  if (!ok) return(FALSE)
  if (!pdf_whole(tmp)) {
    warning("not a whole PDF from the archive: ", basename(dest), call. = FALSE)
    return(FALSE)
  }
  if (nzchar(sha256) && !identical(sha256_file(tmp), sha256))
    warning("bytes differ from the manifest pin (kept; it is a whole PDF): ",
            basename(dest), call. = FALSE)
  file.rename(tmp, dest)
}

#' The inbox: PDFs saved by hand from DHCS, for letters the archive has not
#' captured. Matched by the APL id in the file name, whatever DHCS called it
#' ("APL26-005.pdf", "apl-26-005.pdf", "APL 26-005 (1).pdf").
inbox_dir <- function() Sys.getenv("KB_APL_INBOX", file.path(dirname(kb_paths()$catalog), "inbox"))

inbox_file <- function(policy_number, dir = inbox_dir()) {
  if (!dir.exists(dir)) return("")
  id <- sub("^APL\\s*", "", policy_number)                     # "26-005"
  rx <- sprintf("(?i)apl[ _-]?%s[ _-]?%s(?![0-9])", substr(id, 1, 2), substr(id, 4, 6))
  f <- list.files(dir, pattern = "\\.pdf$", ignore.case = TRUE, full.names = TRUE)
  f <- f[grepl(rx, basename(f), perl = TRUE)]
  f <- f[vapply(f, pdf_whole, logical(1))]
  if (length(f)) f[1] else ""
}

archive_fetch <- function(plan, limit = NULL, refresh = FALSE) {
  cat <- archive_catalog(plan)
  if (!is.null(limit)) cat <- head(cat, limit)
  dir <- file.path(kb_paths()$pdf, plan$plan_id)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  mirror <- Sys.getenv("KB_APL_MIRROR")
  delay <- plan$crawl_delay %||% 1
  message("[", plan$plan_id, "] ", nrow(cat), " documents into ", dir,
          if (nzchar(mirror)) paste0(" (mirror: ", mirror, ")")
          else sprintf(" from web.archive.org, about %.0f min at %gs per request",
                       nrow(cat) * delay / 60, delay))

  keep <- logical(nrow(cat))
  for (i in seq_len(nrow(cat))) {
    dest <- file.path(dir, cat$filename[i])
    if (!nzchar(cat$.archive_url[i])) {
      # Listed by DHCS, not captured by the archive: only a copy saved by
      # hand can supply it.
      f <- inbox_file(cat$policy_number[i])
      keep[i] <- (!refresh && pdf_whole(dest)) ||
                 (nzchar(f) && file.copy(f, dest, overwrite = TRUE))
      next
    }
    keep[i] <- archive_get(cat$.archive_url[i], cat$.sha256[i],
                           if (nzchar(mirror) && nzchar(cat$.mirror[i]))
                             file.path(mirror, cat$.mirror[i]) else "",
                           file.path(dir, cat$filename[i]), delay, refresh)
    if (i %% 50 == 0) message("  ", i, "/", nrow(cat))
  }
  manual <- !keep & !nzchar(cat$.archive_url)
  if (any(manual)) {
    message("  ", sum(manual), " letter(s) DHCS lists are not in the Internet Archive yet.\n",
            "  Save each PDF from DHCS in your browser into ", inbox_dir(), " and run again:")
    for (i in which(manual)) message("    ", cat$policy_number[i], "  ", cat$source_url[i])
  }
  if (any(!keep & !manual))
    message("  ", sum(!keep & !manual), " document(s) not fetched; run again to retry")
  cat[keep, CATALOG_COLS, drop = FALSE]
}
