# Sample the answer passages for the harder question set.
#
#   Rscript eval/hard/sample_passages.R
#
# Each passage is two to four consecutive sentences taken from one page of a
# letter's PDF, so its letter and page are known before any question is
# written and do not depend on what search returns. Questions are written
# from these passages afterwards, by authors who never see the search (see
# eval/hard/README.md).
#
# What is sampled (seeded, so a rerun gives the same passages):
#   * 90 letters in effect, one passage each: 50 issued 2019 or later,
#     40 earlier. Body pages (2 onwards) are preferred, since page 1 mostly
#     states the letter's purpose in its title's words.
#   * 14 replaced letters, for questions about what applied on a past date.
#     The date asked about falls inside the letter's time in effect.
# A page qualifies when it has a sentence stating a requirement (must,
# shall, within N days, percentages and similar) that is not boilerplate.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/search.R"))
set.seed(20261213)

idx <- apl_index()
L <- idx$letters[idx$letters$in_index, ]
L$year <- suppressWarnings(as.integer(substr(L$issued, 1, 4)))
pdf_dir <- "data/pdf/dhcs_apl"

cue <- "\\b(must|shall|required to|are required|is required|no later than|within \\d+|\\d+ (calendar|business|working) days|\\d+ ?(percent|%)|may not|are responsible for|is responsible for|at least \\d+|no more than)\\b"
boiler <- "(?i)(questions? (about|regarding) this|if you have any questions|sincerely|original signed|this APL (supersedes|is effective)|contract manager|purpose of this all plan letter|policy letter \\d|www\\.|https?://|attachment [a-z0-9]|page \\d+ of \\d+)"

page_text <- function(f) tryCatch(pdftools::pdf_text(file.path(pdf_dir, f)), error = function(e) character())

passage_from <- function(txt) {
  txt <- gsub("[ \t]+", " ", gsub("\r", "", txt))
  # Drop DHCS's running header so it never lands in a passage.
  txt <- gsub("(?i)ALL\\s+PLAN\\s+LETTER\\s+\\d{2}-\\d{3}(\\s+\\(REVISED\\))?(\\s+SUPERSEDES\\s+[A-Z0-9 ,&-]+?)?\\s+Page\\s+\\d+(\\s+of\\s+\\d+)?", " ", txt, perl = TRUE)
  flat <- gsub("\\s+", " ", txt)
  s <- trimws(unlist(strsplit(flat, "(?<=[.;:])\\s+(?=[A-Z(])", perl = TRUE)))
  s <- s[nchar(s) > 0]
  words <- lengths(strsplit(s, "\\s+"))
  ok <- grepl(cue, s, ignore.case = TRUE) & !grepl(boiler, s, perl = TRUE) & words >= 10 & words <= 70 &
    !grepl("^\\d+\\s", s)                     # footnote lines
  if (!any(ok)) return(NULL)
  i <- if (sum(ok) == 1) which(ok) else sample(which(ok), 1)
  # Grow to 50-110 words with neighbouring sentences that are not boilerplate.
  lo <- hi <- i
  total <- function() sum(words[lo:hi])
  while (total() < 50) {
    can_lo <- lo > 1 && !grepl(boiler, s[lo - 1], perl = TRUE)
    can_hi <- hi < length(s) && !grepl(boiler, s[hi + 1], perl = TRUE)
    if (!can_lo && !can_hi) break
    if (can_hi && (!can_lo || runif(1) < 0.6)) hi <- hi + 1 else lo <- lo - 1
    if (total() > 110) break
  }
  paste(s[lo:hi], collapse = " ")
}

pick <- function(rows, n, label) {
  out <- list(); tried <- 0
  for (k in sample(seq_len(nrow(rows)))) {
    if (length(out) >= n) break
    r <- rows[k, ]; pages <- page_text(r$filename); tried <- tried + 1
    if (length(pages) == 0) next
    order <- if (length(pages) >= 2) c(sample(2:length(pages)), 1) else 1
    for (p in order) {
      psg <- passage_from(pages[p])
      if (is.null(psg)) next
      out[[length(out) + 1]] <- data.frame(pool = label, letter = r$id, page = p, issued = r$issued,
        until = r$until %||% NA_character_, status = r$status, title = clean_title(r$raw_title), passage = psg)
      break
    }
  }
  message(sprintf("%s: %d passages from %d letters tried", label, length(out), tried))
  do.call(rbind, out)
}

cur <- L[L$status == "current", ]
recent <- pick(cur[!is.na(cur$year) & cur$year >= 2019, ], 50, "current, 2019 on")
older  <- pick(cur[is.na(cur$year) | cur$year < 2019, ], 40, "current, before 2019")
old <- L[L$status == "superseded" & !is.na(L$until) & nzchar(L$issued) & L$until > L$issued, ]
# A past date at least a year into the letter's time in effect, so the
# question is unambiguous about which version applied.
old <- old[as.Date(old$until) - as.Date(old$issued) > 400, ]
asof <- pick(old, 14, "replaced, for past dates")
asof$as_of <- vapply(seq_len(nrow(asof)), function(i) {
  a <- as.Date(asof$issued[i]) + 120; b <- as.Date(asof$until[i]) - 120
  format(a + floor(as.numeric(b - a) * runif(1)), "%Y-%m-%d")
}, "")

recent$as_of <- ""; older$as_of <- ""
P <- rbind(recent, older, asof)
P$pid <- sprintf("p%03d", seq_len(nrow(P)))
# Question style for each passage, spread evenly over the pools in effect.
styles <- c(rep("lay", 30), rep("keyword", 15), rep("acronym", 12), rep("fact", 20), rep("typo", 8), rep("scenario", 5))
P$style <- c(sample(styles), rep("as_of", nrow(asof)))
P <- P[, c("pid", "pool", "style", "letter", "page", "issued", "until", "as_of", "status", "title", "passage")]
utils::write.csv(P, "eval/hard/passages.csv", row.names = FALSE)
message("wrote eval/hard/passages.csv: ", nrow(P), " passages")
