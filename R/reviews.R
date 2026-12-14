# Learning from use, step 1: keep what readers ask and what they say about
# the answer, so a change to search can be measured on real questions.
#
# The question sets in eval/ were written by people who knew the letters.
# Readers ask differently, and the only record of how is what they type and
# whether the answer was right. This module keeps both, and turns readers'
# verdicts into a question set search is scored on (eval/reviewed).
#
# It does not change ranking. A question log is the raw material for the
# priors a production policy search uses (a memory of past questions, the
# page that actually answered, popularity), but those reward whatever already
# ranks first, and a prior can only be tested on questions it was not built
# from. So the order is: capture, grow a held-out set, then try each prior
# against it.
#
# WHAT IS KEPT. One JSON line per event, in a file per month under
# cfg$review_dir (data/reviews, gitignored):
#
#   search   the question with member IDs, phone numbers and emails removed,
#            how it arrived (typed, submitted, a link), the letters shown and
#            their pages, the quote's letter and page, and which version of
#            search answered it
#   open     a letter and page the reader opened from that search
#   verdict  what the reader said about it, and any correction
#
# Opens are observations, not labels: a reader opens wrong letters too.
#
# WHAT BECOMES A LABEL. Only a verdict, and only under three rules carried
# over from askAdoc's acceptance-testing capture, all of them about what not
# to learn:
#
#   1. Marked wrong with nothing put in its place: excluded. "This is wrong"
#      is not a label for what is right. (A right letter on the wrong page
#      still confirms the letter; only the page is dropped.)
#   2. Readers who disagree: dropped and reported. Two readers naming
#      different letters says the question is ambiguous there, or that more
#      than one letter answers it; picking one would hide that. A person
#      resolves it by hand.
#   3. "Another letter answers it" is the most valuable record: a miss leaves
#      no trace in any log. It becomes a label only with the letter named.
#
# Nothing is inferred from silence. A search nobody marked is not evidence
# that it was right, only that nobody said.
#
# NAMES. Redaction catches identifiers with a shape (SSN, Medi-Cal CIN,
# Medicare MBI, long digit runs, phone numbers, emails, a date of birth
# after "DOB" or "born"). It cannot catch a member's name, so the app asks
# readers not to type one, and eval/reviewed/build.R prints every question
# for a person to read before the set is committed.

if (!exists("clean_query", mode = "function")) local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  source(file.path(d, "R", "search.R"))
})

#' What a reader can say about a search. The first letter shown and its page
#' are what "this" refers to.
REVIEW_VERDICTS <- c(
  right        = "Yes: the first letter and its page answer it",
  wrong_page   = "Right letter, wrong page",
  wrong_letter = "Another letter answers it",
  replaced     = "It shows a letter that has been replaced",
  no_letter    = "No letter answers this")

# --- redaction -------------------------------------------------------------------

# Applied in order; each replaces what it matches with its tag. Order
# matters: an SSN is three-two-four digits and must be read before the
# phone rule, and both before the rule for any long digit run.
REDACT_RULES <- list(
  email = c("[[:alnum:]._%+-]+@[[:alnum:].-]+\\.[[:alpha:]]{2,}", "[EMAIL]"),
  ssn   = c("(?<![\\d-])\\d{3}[- ]\\d{2}[- ]\\d{4}(?![\\d-])", "[ID]"),
  # Medicare Beneficiary Identifier: 11 characters, digits at positions
  # 1, 4, 7, 10 and 11, letters other than B, I, L, O, S, Z elsewhere.
  mbi   = c("(?i)\\b[1-9][ac-hjkmnp-rt-y][ac-hjkmnp-rt-y0-9]\\d-?[ac-hjkmnp-rt-y][ac-hjkmnp-rt-y0-9]\\d-?[ac-hjkmnp-rt-y]{2}\\d{2}\\b", "[ID]"),
  # Medi-Cal Client Index Number: eight digits and a letter.
  cin   = c("(?i)\\b\\d{8}[a-z]\\b", "[ID]"),
  phone = c("(?<![\\d-])(\\+?1[-. ]?)?\\(?\\d{3}\\)?[-. ]\\d{3}[-. ]\\d{4}(?![\\d-])", "[PHONE]"),
  dob   = c("(?i)\\b(dob|d\\.o\\.b\\.?|date of birth|birth ?date|birthday|born(?: on)?)\\W{0,3}(\\d{1,2}[/.-]\\d{1,2}[/.-]\\d{2,4}|[a-z]{3,9}\\.? \\d{1,2},? \\d{4})", "\\1 [DATE OF BIRTH]"),
  # Member, claim and plan ID numbers come in many lengths; none of the
  # numbers a question about the letters needs (APL 23-032, a year, a CPT or
  # ZIP code) is longer than six digits.
  long  = c("(?<!\\d)\\d{7,}(?!\\d)", "[ID]"))

#' A question with anything shaped like a personal identifier removed.
#' Returns the text and the kinds removed.
redact_question <- function(q) {
  q <- clean_query(q)
  kinds <- character()
  for (k in names(REDACT_RULES)) {
    re <- REDACT_RULES[[k]]
    if (grepl(re[1], q, perl = TRUE)) {
      q <- gsub(re[1], re[2], q, perl = TRUE)
      kinds <- c(kinds, k)
    }
  }
  list(text = q, kinds = kinds)
}

#' The form two askings of one question share: case, spacing and
#' punctuation do not make a different question.
question_key <- function(q) {
  q <- tolower(clean_query(q))
  trimws(gsub("\\s+", " ", gsub("[^a-z0-9\\[\\]]+", " ", q, perl = TRUE), perl = TRUE))
}

# --- writing ---------------------------------------------------------------------

.review_counter <- new.env()
.review_counter$n <- 0

#' An id for one event, unique without touching the random number generator
#' (search code may seed it).
review_id <- function(salt = "") {
  .review_counter$n <- .review_counter$n + 1
  substr(digest::digest(paste(salt, format(Sys.time(), "%Y-%m-%d %H:%M:%OS6"), Sys.getpid(),
                              .review_counter$n), algo = "xxhash64", serialize = FALSE), 1, 16)
}

#' A reader's session, as the log knows it: a hash of Shiny's random session
#' token, so the token itself is never written.
review_session_id <- function(session) {
  tok <- tryCatch(session$token, error = function(e) NULL) %||% review_id("session")
  substr(digest::digest(paste("lhpc-review", tok), algo = "xxhash64", serialize = FALSE), 1, 12)
}

#' Which search answered: the commit, if this is a git checkout, and a digest
#' of the ranking options, so results logged under one version are not read
#' as evidence about another.
review_version <- function(root = kb_root()) {
  code <- tryCatch(suppressWarnings(system2("git", c("-C", shQuote(root), "rev-parse", "--short", "HEAD"),
                                            stdout = TRUE, stderr = FALSE)),
                   error = function(e) character())
  list(code = if (length(code) == 1 && nzchar(code)) code else NA_character_,
       opts = substr(digest::digest(search_opts(), algo = "xxhash64"), 1, 12))
}

review_file <- function(cfg, at = Sys.time())
  file.path(cfg$review_dir, paste0(format(at, "%Y-%m", tz = "UTC"), ".jsonl"))

#' Append one event. A failure to write is a message in the server log and
#' never an error a reader sees: the log must not be able to break search.
review_append <- function(cfg, rec) {
  if (!isTRUE(cfg$reviews)) return(invisible(FALSE))
  ok <- tryCatch({
    dir.create(cfg$review_dir, recursive = TRUE, showWarnings = FALSE)
    line <- jsonlite::toJSON(rec, auto_unbox = TRUE, null = "null", na = "null", digits = NA)
    # One line, opened for appending: lines from concurrent writers do not
    # interleave at this size.
    cat(line, "\n", file = review_file(cfg), append = TRUE, sep = "")
    TRUE
  }, error = function(e) { message("review log: ", conditionMessage(e)); FALSE })
  invisible(ok)
}

now_utc <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")

#' The letter a verdict is about (the first shown) and its page: the quote's
#' page when the quote is from that letter, else the letter's best page.
shown_first <- function(res) {
  L <- res$letters
  if (is.null(L) || !nrow(L)) return(list(letter = NA_character_, page = NA_integer_))
  id <- L$id[1]
  pg <- if (!is.null(res$excerpt) && identical(res$excerpt$id, id)) res$excerpt$page else L$page[1]
  list(letter = id, page = suppressWarnings(as.integer(pg %||% NA)))
}

#' Record one search. Returns its id, which opens and verdicts refer to.
#' `refines` names the search this one replaces while the reader is still
#' typing ("doula" then "doula services"), so a summary counts the question
#' once.
log_search <- function(cfg, res, question, session, via = NA, refines = NULL, version = NULL,
                       letters_indexed = NA) {
  id <- review_id(session)
  rq <- redact_question(question)
  L <- res$letters
  first <- shown_first(res)
  review_append(cfg, list(
    type = "search", id = id, at = now_utc(), session = session, via = via, refines = refines,
    question = rq$text, redacted = I(rq$kinds),
    intent = res$intent %||% NA, notice = res$notice %||% if (is.null(res)) "error" else NA,
    as_of = if (length(res$as_of)) paste(format(res$as_of), collapse = "..") else NA,
    low_match = isTRUE(res$low_match), absent = I(as.character(res$absent %||% character())),
    first = first$letter, first_page = first$page,
    excerpt = res$excerpt$id %||% NA, excerpt_page = suppressWarnings(as.integer(res$excerpt$page %||% NA)),
    shown = I(if (is.null(L)) character() else utils::head(L$id, 8)),
    shown_pages = I(if (is.null(L)) integer() else suppressWarnings(as.integer(utils::head(L$page, 8)))),
    ms = res$trace$total_ms %||% NA,
    version = c(version %||% list(), list(letters = letters_indexed))))
  id
}

log_open <- function(cfg, search, letter, page, session) {
  review_append(cfg, list(type = "open", id = review_id(session), at = now_utc(), session = session,
                          search = search %||% NA, letter = letter, page = as.integer(page)))
}

#' Record a verdict on a search. `letter` and `page` are the reader's
#' correction, if any; what was shown is recorded beside it, so the fold can
#' tell a confirmation from a correction.
log_verdict <- function(cfg, search, res, verdict, question, session, letter = NULL, page = NULL) {
  stopifnot(verdict %in% names(REVIEW_VERDICTS))
  first <- shown_first(res)
  review_append(cfg, list(
    type = "verdict", id = review_id(session), at = now_utc(), session = session,
    search = search %||% NA, question = redact_question(question)$text, verdict = verdict,
    shown_letter = first$letter, shown_page = first$page,
    letter = letter %||% NA, page = suppressWarnings(as.integer(page %||% NA))))
}

# --- reading -----------------------------------------------------------------------

#' Every event in the log, oldest first. A line that does not parse (a write
#' cut short) is skipped.
read_reviews <- function(cfg = kb_config(), dir = cfg$review_dir) {
  files <- sort(Sys.glob(file.path(dir, "*.jsonl")))
  lines <- unlist(lapply(files, readLines, warn = FALSE, encoding = "UTF-8"))
  lines <- lines[nzchar(trimws(lines))]
  recs <- lapply(lines, function(l) tryCatch(jsonlite::fromJSON(l, simplifyVector = FALSE), error = function(e) NULL))
  Filter(Negate(is.null), recs)
}

na_chr <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x[[1]])
na_int <- function(x) if (is.null(x) || !length(x)) NA_integer_ else suppressWarnings(as.integer(x[[1]]))

#' Searches as a data frame, with `final` FALSE for those refined by a later
#' one while the reader was typing.
review_searches <- function(recs) {
  s <- Filter(function(r) identical(r$type, "search"), recs)
  if (!length(s)) return(data.frame(id = character(), question = character(), final = logical()))
  df <- data.frame(
    id = vapply(s, function(r) na_chr(r$id), ""),
    at = vapply(s, function(r) na_chr(r$at), ""),
    session = vapply(s, function(r) na_chr(r$session), ""),
    via = vapply(s, function(r) na_chr(r$via), ""),
    refines = vapply(s, function(r) na_chr(r$refines), ""),
    question = vapply(s, function(r) na_chr(r$question), ""),
    redacted = vapply(s, function(r) length(r$redacted) > 0, NA),
    notice = vapply(s, function(r) na_chr(r$notice), ""),
    low_match = vapply(s, function(r) isTRUE(r$low_match), NA),
    absent = vapply(s, function(r) paste(unlist(r$absent), collapse = ", "), ""),
    first = vapply(s, function(r) na_chr(r$first), ""),
    stringsAsFactors = FALSE)
  df$final <- !df$id %in% df$refines
  df$key <- vapply(df$question, question_key, "", USE.NAMES = FALSE)
  df
}

review_verdicts <- function(recs) {
  v <- Filter(function(r) identical(r$type, "verdict"), recs)
  if (!length(v)) return(data.frame(id = character(), verdict = character(), key = character()))
  df <- data.frame(
    id = vapply(v, function(r) na_chr(r$id), ""),
    at = vapply(v, function(r) na_chr(r$at), ""),
    session = vapply(v, function(r) na_chr(r$session), ""),
    search = vapply(v, function(r) na_chr(r$search), ""),
    question = vapply(v, function(r) na_chr(r$question), ""),
    verdict = vapply(v, function(r) na_chr(r$verdict), ""),
    shown_letter = vapply(v, function(r) na_chr(r$shown_letter), ""),
    shown_page = vapply(v, function(r) na_int(r$shown_page), 1L),
    letter = vapply(v, function(r) na_chr(r$letter), ""),
    page = vapply(v, function(r) na_int(r$page), 1L),
    stringsAsFactors = FALSE)
  df$key <- vapply(df$question, question_key, "", USE.NAMES = FALSE)
  df
}

# --- folding verdicts into labels ------------------------------------------------

#' What one verdict claims is the answer: a letter (or NOT_IN_LETTERS), a page
#' if it gives one, and a page it says is wrong. NULL when it claims nothing
#' (rule 1).
verdict_claim <- function(v) {
  ok_id <- function(x) !is.na(x) && grepl("^APL \\d{2}-\\d{3}$", x)
  switch(v$verdict,
    right = if (ok_id(v$shown_letter)) list(letter = v$shown_letter, page = v$shown_page, rejected = NA_integer_),
    wrong_page = if (ok_id(v$shown_letter)) list(letter = v$shown_letter, page = v$page, rejected = v$shown_page),
    wrong_letter = ,
    replaced = if (ok_id(v$letter)) list(letter = v$letter, page = v$page, rejected = NA_integer_),
    no_letter = list(letter = "NOT_IN_LETTERS", page = NA_integer_, rejected = NA_integer_),
    NULL)
}

#' Readers' verdicts, folded into one answer per question.
#'
#' One verdict counts per reader (session) per question: their latest. Then,
#' per question, the three rules at the top of this file. Returns a data frame
#' with one row per question that has a label, and attributes `excluded`
#' (verdicts that claimed nothing, with the reason) and `conflicts`
#' (questions dropped, or pages dropped, because readers disagreed).
fold_reviews <- function(recs, min_reviews = 1L) {
  v <- review_verdicts(recs)
  v <- v[v$verdict %in% names(REVIEW_VERDICTS) & nzchar(v$key), , drop = FALSE]
  empty <- data.frame(key = character(), question = character(), target = character(), page = integer(),
                      n_reviews = integer(), kind = character(), verdicts = character(), last_at = character())
  excluded <- data.frame(question = character(), verdict = character(), reason = character())
  conflicts <- data.frame(question = character(), kind = character(), detail = character())
  if (!nrow(v)) return(structure(empty, excluded = excluded, conflicts = conflicts))

  # Latest per reader per question.
  v <- v[order(v$at), , drop = FALSE]
  v <- v[!duplicated(paste(v$session, v$key), fromLast = TRUE), , drop = FALSE]

  rows <- list()
  for (k in unique(v$key)) {
    vk <- v[v$key == k, , drop = FALSE]
    q <- vk$question[nrow(vk)]
    claims <- list()
    for (i in seq_len(nrow(vk))) {
      cl <- verdict_claim(vk[i, ])
      if (is.null(cl)) {
        excluded[nrow(excluded) + 1, ] <- list(q, vk$verdict[i], switch(vk$verdict[i],
          replaced = "said a replaced letter was shown, without naming the letter in force",
          wrong_letter = "said another letter answers it, without naming it",
          "nothing was shown to confirm"))
        next
      }
      claims[[length(claims) + 1]] <- c(cl, verdict = vk$verdict[i])
    }
    if (!length(claims)) next
    targets <- unique(vapply(claims, function(c) c$letter, ""))
    if (length(targets) > 1) {
      conflicts[nrow(conflicts) + 1, ] <- list(q, "letter", paste(targets, collapse = " vs "))
      next
    }
    if (length(claims) < min_reviews) next
    pages <- unique(stats::na.omit(vapply(claims, function(c) as.integer(c$page), 1L)))
    rejected <- unique(stats::na.omit(vapply(claims, function(c) as.integer(c$rejected), 1L)))
    page <- NA_integer_
    if (length(pages) == 1 && !pages %in% rejected) page <- pages
    else if (length(pages) > 1 || any(pages %in% rejected))
      conflicts[nrow(conflicts) + 1, ] <- list(q, "page", sprintf("%s: pages %s%s", targets,
        paste(pages, collapse = ", "), if (length(rejected)) paste0("; marked wrong: ", paste(rejected, collapse = ", ")) else ""))
    verdicts <- vapply(claims, function(c) c$verdict, "")
    kind <- if (identical(targets, "NOT_IN_LETTERS")) "not_in_letters"
            else if (all(verdicts == "right")) "confirmed" else "corrected"
    rows[[length(rows) + 1]] <- data.frame(key = k, question = q, target = targets, page = page,
      n_reviews = length(claims), kind = kind, verdicts = paste(sort(verdicts), collapse = ";"),
      last_at = max(vk$at), stringsAsFactors = FALSE)
  }
  out <- if (length(rows)) do.call(rbind, rows) else empty
  structure(out, excluded = excluded, conflicts = conflicts)
}

#' Folded labels in the question-set format eval/run_eval.R reads (the same
#' columns as eval/hard/questions.csv). The id is a hash of the question, so
#' a rebuild gives a question the same id.
reviewed_questions <- function(folded) {
  if (!nrow(folded)) return(data.frame(id = character(), input = character(), target = character(),
    type = character(), as_of = character(), page = character(), answer_quote = character(), author = character()))
  data.frame(
    id = paste0("r", substr(vapply(folded$key, digest::digest, "", algo = "xxhash64", serialize = FALSE,
                                   USE.NAMES = FALSE), 1, 8)),
    input = folded$question, target = folded$target, type = folded$kind, as_of = "",
    page = ifelse(is.na(folded$page), "", as.character(folded$page)), answer_quote = "",
    author = sprintf("reader review (%d)", folded$n_reviews), stringsAsFactors = FALSE)
}

#' What the log says, for a person: how much was asked and marked, and the
#' questions search answered badly or not at all, which are where the letters
#' (or search) have gaps.
review_summary <- function(recs, top = 15) {
  s <- review_searches(recs)
  v <- review_verdicts(recs)
  o <- Filter(function(r) identical(r$type, "open"), recs)
  fin <- s[s$final, , drop = FALSE]
  weak <- fin[fin$low_match | nzchar(fin$absent) | fin$notice %in% "no_match", , drop = FALSE]
  count_q <- function(d) {
    if (!nrow(d)) return(data.frame(question = character(), n = integer()))
    t <- sort(table(d$key), decreasing = TRUE)
    data.frame(question = d$question[match(names(t), d$key)], n = as.integer(t))[seq_len(min(top, length(t))), ]
  }
  opened <- if (length(o)) sort(table(vapply(o, function(r) na_chr(r$letter), "")), decreasing = TRUE) else table(character())
  list(
    searches = nrow(s), questions = length(unique(fin$key)), sessions = length(unique(s$session)),
    redacted = sum(s$redacted), verdicts = nrow(v),
    by_verdict = if (nrow(v)) table(factor(v$verdict, levels = names(REVIEW_VERDICTS))) else table(character()),
    weak = count_q(weak),
    no_letter = count_q(v[v$verdict == "no_letter", , drop = FALSE]),
    opened = utils::head(opened, top))
}
