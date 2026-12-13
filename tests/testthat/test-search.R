# Search: question understanding (pure), and end-to-end behaviour on the
# built index (skipped on a fresh clone, where there is no index).

test_that("letter numbers are read from questions, and only APL numbers", {
  expect_equal(named_ids("What does APL 22-006 require?"), "APL 22-006")
  expect_equal(named_ids("is apl22-006 still current"), "APL 22-006")
  expect_equal(named_ids("compare 21-012 and APL 23-032"), c("APL 21-012", "APL 23-032"))
  expect_length(named_ids("PL 10-013 on transportation"), 0)          # the older Policy Letter series
  expect_length(named_ids("the 2025-2027 MEDS cutoff schedule"), 0)   # a year range, not a letter
})

test_that("a past date in the question becomes a date range", {
  today <- as.Date("2026-12-13")
  expect_equal(question_as_of("In 2019, which APL set threshold languages?", today),
               as.Date(c("2019-01-01", "2019-12-31")))
  expect_equal(question_as_of("In mid-2020, which letter applied?", today), as.Date(c("2020-07-01", "2020-07-01")))
  expect_null(question_as_of("What are the doula requirements?", today))
  expect_null(question_as_of("What changed in 2026?", today))          # recent enough to mean now
})

test_that("the kind of question is recognised", {
  expect_equal(question_intent("Is APL 21-012 still in effect?", "APL 21-012"), "status")
  expect_equal(question_intent("Which letter did APL 24-001 replace?", "APL 24-001"), "lineage")
  expect_equal(question_intent("Which APL covers doula services?", character()), "lookup")
  expect_equal(question_intent("What replaced the Whole Person Care pilots?", character()), "successor")
  expect_equal(question_intent("What are the telehealth requirements?", character()), "content")
})

test_that("titles lose DHCS's supersession notes and attachment lists", {
  expect_equal(clean_title("APL 22-006: Non-Specialty Mental Health Services (Supersedes APL 17-018) Superseded by APL 26-002"),
               "Non-Specialty Mental Health Services")
  expect_equal(clean_title("APL 23-001: Network Certification Requirements Attachment A: Attachment B:"),
               "Network Certification Requirements")
})

test_that("shorthand is expanded, but names and short words are not 'corrected'", {
  idx <- list(vocab = c(timeframes = 500L, copy = 900L, texts = 300L, authorization = 800L))
  n <- normalize_question("prior auth timefrmes", idx)
  expect_match(n$text, "authorization timeframes")
  expect_equal(normalize_question("copay for Texas members", idx)$text, "copay for Texas members")
  expect_match(normalize_question("NEMT", idx)$text, "non-emergency medical transportation")
})

test_that("citations in a written answer are checked against the passages", {
  p <- data.frame(id = c("APL 23-032", "APL 24-014"), page = c(2L, 5L))
  v <- verify_citations("ECM covers ... (APL 23-032, page 2). Foster youth (APL 24-014, page 5). Also (APL 99-001, page 1).", p)
  expect_equal(v$ok, c(TRUE, TRUE, FALSE))
  expect_false(verify_citations("(APL 23-032, page 9)", p)$ok)        # right letter, wrong page
})

test_that("a hosted provider without a key is reported, not called", {
  cfg <- kb_config()
  withr_unset <- Sys.getenv("ANTHROPIC_API_KEY"); Sys.unsetenv("ANTHROPIC_API_KEY")
  on.exit(if (nzchar(withr_unset)) Sys.setenv(ANTHROPIC_API_KEY = withr_unset))
  st <- kb_chat_status(cfg, list(provider = "anthropic", model = "claude-haiku-5-5", key = ""))
  expect_false(st$ok)
  expect_match(st$detail, "API key")
  expect_true(kb_chat_status(cfg, list(provider = "openai", model = "gpt-4.1-mini", key = "sk-test"))$ok)
  expect_false(kb_chat_status(cfg, list(provider = "azure", model = "dep", key = "k", endpoint = ""))$ok)
})

# --- on the built index ---------------------------------------------------------

idx_or_skip <- function() {
  idx <- apl_index()
  if (is.null(idx$con) || !nrow(idx$sup)) skip("no index or graph built")
  idx
}

test_that("a superseded letter's question is answered with the letter that replaced it", {
  idx <- idx_or_skip()
  r <- search_letters("Is APL 21-012 still in effect?", idx)
  expect_equal(r$letters$id[1:2], c("APL 23-032", "APL 21-012"))
  expect_match(paste(r$statement, collapse = " "), "superseded by APL 23-032")
})

test_that("'which letter did X replace' leads with the older letter", {
  idx <- idx_or_skip()
  r <- search_letters("Which letter did APL 24-001 on street medicine replace?", idx)
  expect_equal(r$letters$id[1], "APL 22-023")
  expect_match(paste(r$statement, collapse = " "), "APL 24-001 replaced APL 22-023")
})

test_that("a letter number that does not exist is said not to exist", {
  idx <- idx_or_skip()
  r <- search_letters("What does APL 26-099 require?", idx)
  expect_match(r$statement[1], "^There is no APL 26-099")
})

test_that("a question about a past date never returns a letter issued after it", {
  idx <- idx_or_skip()
  r <- search_letters("In 2019, which APL set the standards for determining threshold languages?", idx)
  expect_true(all(r$letters$issued <= "2019-12-31"))
  expect_equal(r$letters$id[1], "APL 17-011")
})

test_that("a renamed program is found under its new name", {
  idx <- idx_or_skip()
  r <- search_letters("What are In Lieu of Services called now, and which letter sets their requirements?", idx)
  expect_true("APL 21-017" %in% head(r$letters$id, 3))
  expect_match(paste(r$statement, collapse = " "), "Community Supports")
})
