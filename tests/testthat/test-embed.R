# Embedding failures: say which one it is, and never fail the whole search.
# Every request here is answered by a mock; nothing reaches OpenAI.

openai_cfg <- function() utils::modifyList(kb_config(), list(
  embed_provider = "openai", embed_model = "text-embedding-3-small", embed_batch = 64,
  openai_base_url = "https://api.openai.test/v1"))

with_fake_key <- function(code) {
  old <- Sys.getenv("OPENAI_API_KEY")
  Sys.setenv(OPENAI_API_KEY = "sk-test")
  on.exit(if (nzchar(old)) Sys.setenv(OPENAI_API_KEY = old) else Sys.unsetenv("OPENAI_API_KEY"))
  code
}

# OpenAI's reply to an account with no credits, as it was received: a 429
# with no Retry-After header.
no_credits <- function() httr2::response_json(status_code = 429, body = list(error = list(
  type = "insufficient_quota", code = "credit_balance_exhausted",
  message = "You have no credits remaining.")))

embedded <- function(n = 3) httr2::response_json(status_code = 200, body = list(
  data = list(list(embedding = as.list(seq_len(n) / 10)))))

test_that("the index's vector length is read from its column type", {
  expect_identical(kb_embed_dim_of("FLOAT[1536]"), 1536L)
  expect_identical(kb_embed_dim_of(c("FLOAT[768]", "FLOAT[1536]")), 768L)
  expect_true(is.na(kb_embed_dim_of(NULL)))
  expect_true(is.na(kb_embed_dim_of(NA_character_)))
  expect_true(is.na(kb_embed_dim_of("DOUBLE[]")))
})

test_that("a question vector of another length is named as the problem, with both lengths", {
  cfg <- openai_cfg()
  expect_null(kb_embed_mismatch(1536L, 1536L, cfg))
  expect_null(kb_embed_mismatch(NA_integer_, 768L, cfg))   # unknown is not a mismatch
  bad <- kb_embed_mismatch(1536L, 768L, cfg)
  expect_identical(bad$reason, "size_mismatch")
  expect_match(bad$detail, "768-number")
  expect_match(bad$detail, "1536-number")
  expect_match(bad$detail, "text-embedding-3-small")
})

# httr2's mocks answer before its retry loop runs, so retrying can only be
# seen against a real server: a stand-in for OpenAI in a background R
# process, counting what it is sent. /quota/ is an empty account; /rate/ is
# rate-limited once, then answers. Neither sends Retry-After.
fake_openai <- function() {
  testthat::skip_if_not_installed("callr")
  port <- httpuv::randomPort()
  srv <- callr::r_bg(function(port) {
    hits <- new.env(); hits$quota <- 0L; hits$rate <- 0L
    reply <- function(status, body) list(status = status,
      headers = list(`Content-Type` = "application/json"),
      body = as.character(jsonlite::toJSON(body, auto_unbox = TRUE)))
    httpuv::runServer("127.0.0.1", port, list(call = function(req) {
      p <- req$PATH_INFO
      if (startsWith(p, "/quota/")) {
        hits$quota <- hits$quota + 1L
        return(reply(429L, list(error = list(type = "insufficient_quota",
          code = "credit_balance_exhausted", message = "You have no credits remaining."))))
      }
      if (startsWith(p, "/rate/")) {
        hits$rate <- hits$rate + 1L
        if (hits$rate == 1L) return(reply(429L, list(error = list(type = "requests",
          code = "rate_limit_exceeded", message = "Rate limit reached."))))
        return(reply(200L, list(data = list(list(embedding = c(0.1, 0.2, 0.3))))))
      }
      if (p == "/hits") return(reply(200L, as.list(hits)))
      reply(404L, list())
    }))
  }, args = list(port = port))
  base <- sprintf("http://127.0.0.1:%d", port)
  hits <- function() httr2::resp_body_json(httr2::req_perform(httr2::request(paste0(base, "/hits"))))
  for (i in 1:50) if (!inherits(try(hits(), silent = TRUE), "try-error")) break else Sys.sleep(0.1)
  list(base = base, hits = hits, stop = function() srv$kill())
}

test_that("an account with no credits fails at once, in OpenAI's words, without retrying", {
  srv <- fake_openai(); on.exit(srv$stop())
  cfg <- utils::modifyList(openai_cfg(), list(openai_base_url = paste0(srv$base, "/quota/v1")))
  e <- with_fake_key(tryCatch(kb_embedder(cfg, tries = 8L)("doula services"), error = function(e) e))
  expect_s3_class(e, "error")
  expect_equal(srv$hits()$quota, 1)                     # 8 tries allowed, 1 used
  expect_match(conditionMessage(e), "no credits remaining")
  expect_false(grepl("argument is of length zero", conditionMessage(e)))
  f <- kb_embed_failure(e, cfg)
  expect_identical(f$reason, "no_credits")
  expect_match(f$fix, "billing")
})

test_that("a rate limit without Retry-After is retried, not crashed on", {
  srv <- fake_openai(); on.exit(srv$stop())
  cfg <- utils::modifyList(openai_cfg(), list(openai_base_url = paste0(srv$base, "/rate/v1")))
  v <- with_fake_key(kb_embedder(cfg, tries = 2L)("doula services"))
  expect_equal(srv$hits()$rate, 2)
  expect_identical(dim(v), c(1L, 3L))
})

test_that("readiness embeds one phrase, and reports an empty account as not working", {
  httr2::local_mocked_responses(function(req) no_credits())
  pr <- with_fake_key(kb_embed_probe(openai_cfg()))
  expect_false(pr$ok)
  expect_identical(pr$reason, "no_credits")
  expect_true(is.na(pr$dim))

  httr2::local_mocked_responses(function(req) embedded(4))
  pr <- with_fake_key(kb_embed_probe(openai_cfg()))
  expect_true(pr$ok)
  expect_identical(pr$dim, 4L)
})
