# The question log and readers' verdicts (R/reviews.R): what is written, and
# what a verdict may and may not teach.

test_that("case, spacing and punctuation do not make a different question", {
  expect_equal(question_key("Doula  services?"), question_key("doula services"))
  expect_equal(question_key("Is APL 21-012 still in effect?"), "is apl 21 012 still in effect")
})

v <- function(at, session, question, verdict, shown = "APL 22-006", shown_page = 3L, letter = NA, page = NA)
  list(type = "verdict", id = paste(session, at), at = at, session = session, search = NA, question = question,
       verdict = verdict, shown_letter = shown, shown_page = shown_page, letter = letter, page = page)

test_that("a confirmed answer is a label, with the page shown", {
  f <- fold_reviews(list(v("1", "a", "doula services", "right")))
  expect_equal(nrow(f), 1)
  expect_equal(f$target, "APL 22-006"); expect_equal(f$page, 3L); expect_equal(f$kind, "confirmed")
})

test_that("rule 1: marked wrong with nothing in its place is not a label", {
  f <- fold_reviews(list(
    v("1", "a", "q one", "wrong_letter"),
    v("2", "b", "q two", "replaced"),
    v("3", "c", "q three", "wrong_letter", letter = "APL 23-032", page = 4L)))
  expect_equal(f$question, "q three")
  expect_equal(f$target, "APL 23-032"); expect_equal(f$page, 4L); expect_equal(f$kind, "corrected")
  ex <- attr(f, "excluded")
  expect_setequal(ex$question, c("q one", "q two"))
})

test_that("a right letter on the wrong page keeps the letter and drops the page", {
  f <- fold_reviews(list(v("1", "a", "telehealth", "wrong_page")))
  expect_equal(f$target, "APL 22-006"); expect_true(is.na(f$page))
  f <- fold_reviews(list(v("1", "a", "telehealth", "wrong_page", page = 7L)))
  expect_equal(f$page, 7L)
  # One reader confirms page 3, another says page 3 is wrong: the letter
  # stands, the page does not, and the disagreement is reported.
  f <- fold_reviews(list(v("1", "a", "telehealth", "right"), v("2", "b", "telehealth", "wrong_page")))
  expect_equal(f$target, "APL 22-006"); expect_true(is.na(f$page))
  expect_equal(attr(f, "conflicts")$kind, "page")
})

test_that("rule 2: readers who name different letters cancel out, and it is reported", {
  f <- fold_reviews(list(
    v("1", "a", "Continuity of care?", "right"),
    v("2", "b", "continuity of care", "wrong_letter", letter = "APL 23-022")))
  expect_equal(nrow(f), 0)
  cf <- attr(f, "conflicts")
  expect_equal(cf$kind, "letter"); expect_match(cf$detail, "APL 22-006 vs APL 23-022")
})

test_that("a reader's latest verdict on a question is the one that counts", {
  f <- fold_reviews(list(
    v("1", "a", "doula services", "wrong_letter", letter = "APL 23-032"),
    v("2", "a", "doula services", "right")))
  expect_equal(f$target, "APL 22-006"); expect_equal(f$n_reviews, 1L)
})

test_that("no letter answers it, and the minimum number of readers", {
  f <- fold_reviews(list(v("1", "a", "Part D late enrollment penalty", "no_letter", shown = NA, shown_page = NA)))
  expect_equal(f$target, "NOT_IN_LETTERS"); expect_equal(f$kind, "not_in_letters")
  expect_equal(nrow(fold_reviews(list(v("1", "a", "doula", "right")), min_reviews = 2)), 0)
  q <- reviewed_questions(f)
  expect_named(q, c("id", "input", "target", "type", "as_of", "page", "answer_quote", "author"))
  expect_match(q$id, "^r[0-9a-f]{8}$")
  expect_equal(q$id, reviewed_questions(f)$id)   # the same question keeps its id
})

test_that("the log is written as JSON lines, read back, and never breaks on a bad line", {
  dir <- withr::local_tempdir()
  cfg <- list(reviews = TRUE, review_dir = dir)
  res <- list(letters = data.frame(id = c("APL 22-006", "APL 23-032"), page = c(3L, 1L)),
              excerpt = list(id = "APL 22-006", page = 4L), intent = "content", trace = list(total_ms = 12))
  s1 <- log_search(cfg, res, "doula", session = "s1", via = "typed")
  s2 <- log_search(cfg, res, "doula services", session = "s1", via = "typed", refines = s1)
  log_open(cfg, s2, "APL 22-006", 4, session = "s1")
  log_verdict(cfg, s2, res, "right", "doula services", session = "s1")
  cat("{not json\n", file = review_file(cfg), append = TRUE)
  recs <- read_reviews(cfg)
  expect_length(recs, 4)
  s <- review_searches(recs)
  expect_equal(s$final, c(FALSE, TRUE))            # the first was refined while typing
  expect_equal(s$question[2], "doula services")
  expect_equal(s$ms, c(12, 12))
  f <- fold_reviews(recs)
  expect_equal(f$target, "APL 22-006"); expect_equal(f$page, 4L)   # the quote's page, from the first letter
  # Off means nothing is written.
  log_search(list(reviews = FALSE, review_dir = file.path(dir, "off")), res, "x", session = "s")
  expect_false(dir.exists(file.path(dir, "off")))
})
