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
  # Two dates: the question is framed by the first, not by the fuller one.
  q <- "in 2010, what was due after the report that went to the legislature in October 2009?"
  expect_equal(question_as_of(q, today), as.Date(c("2010-01-01", "2010-12-31")))
  expect_equal(question_as_of(q, today, first = FALSE), as.Date(c("2009-10-01", "2009-10-31")))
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

test_that("whatever the browser sends becomes one safe question string", {
  expect_equal(clean_query(c("doula services", "second")), "doula services")   # ?q=a&q=b
  expect_equal(clean_query(list(value = "x")), "x")
  expect_equal(clean_query(NULL), "")
  expect_equal(clean_query(NA), "")
  expect_equal(clean_query(rawToChar(as.raw(c(0x64, 0x6f, 0xff, 0x75)))), "dou")   # invalid UTF-8 dropped
  expect_equal(clean_query("a\tb\nc"), "a b c")
  expect_equal(nchar(clean_query(strrep("x", 5000))), 500)
})

test_that("looser letter numbers are read when the letter exists", {
  known <- c("APL 22-006", "APL 23-032")
  expect_equal(loose_ids("APL 22-6", known), "APL 22-006")
  expect_equal(loose_ids("23032", known), "APL 23-032")
  expect_equal(loose_ids("2023-032", known), "APL 23-032")
  expect_length(loose_ids("Sacramento 95814", known), 0)     # a ZIP code is not a letter
  expect_true(just_number("23-032")); expect_true(just_number("APL 23032?"))
  expect_false(just_number("23-032 doula"))
})

test_that("a passage that crosses a page break is cut at DHCS's running header", {
  seg <- page_segments("end of fourteen. ALL PLAN LETTER 22-008\nPage 15 start of fifteen.", 14L)
  expect_equal(seg$page, c(14L, 15L))
  expect_match(seg$text[2], "start of fifteen")
  expect_equal(page_segments("no header here", 3L)$page, 3L)
})

test_that("a quote joins only sentences that stand next to each other", {
  s <- split_sentences("Hospice care services include, but are not limited to, the following: 1) Nursing. 2) Physical, occupational, or speech-language pathology services.")
  pos <- attr(s, "pos")
  expect_false(all(diff(pos) == 1))     # the short item between them was dropped, so they are not neighbours
})

test_that("a status claim from the catalog needs no page; a page must be a passage's", {
  p <- data.frame(id = "APL 21-012", page = 7L, superseded_by = "APL 23-032")
  v <- verify_citations("It was replaced by APL 23-032. See (APL 21-012, page 7).", p)
  expect_true(all(v$ok))
  expect_false(verify_citations("(APL 23-032, page 1)", p)$ok)
})

test_that("a reader's own model never runs on the server's key", {
  old <- Sys.getenv("OPENAI_API_KEY"); Sys.setenv(OPENAI_API_KEY = "sk-server-key")
  on.exit(if (nzchar(old)) Sys.setenv(OPENAI_API_KEY = old) else Sys.unsetenv("OPENAI_API_KEY"))
  expect_equal(llm_key(list(provider = "openai", key = "", source = "reader")), "")
  expect_equal(llm_key(list(provider = "openai", key = "", source = "server")), "sk-server-key")
  st <- kb_chat_status(kb_config(), list(provider = "openai", model = "gpt-4.1-mini", key = "", source = "reader"))
  expect_false(st$ok); expect_match(st$detail, "Enter your")
})

test_that(".env values lose inline comments unless quoted", {
  f <- tempfile(); on.exit(unlink(f))
  writeLines(c("KB_T1=   # empty, a note", "KB_T2=\"a # b\"", "KB_T3=val#hash", "KB_T4=plain value  # note"), f)
  for (v in paste0("KB_T", 1:4)) Sys.unsetenv(v)
  kb_load_dotenv(f)
  expect_equal(Sys.getenv("KB_T1"), ""); expect_equal(Sys.getenv("KB_T2"), "a # b")
  expect_equal(Sys.getenv("KB_T3"), "val#hash"); expect_equal(Sys.getenv("KB_T4"), "plain value")
  for (v in paste0("KB_T", 1:4)) Sys.unsetenv(v)
})

test_that("highlighting never re-marks its own tags or splits an entity", {
  h <- highlight("Doula services are marked in P&Ps.", "doula services marked", around = FALSE)
  expect_false(grepl("mark>[A-Za-z]*mark>", h))
  expect_equal(lengths(regmatches(h, gregexpr("<mark>", h))), 3)
  expect_match(highlight("P&Ps and amp", "amp", around = FALSE), "P&amp;Ps", fixed = TRUE)
  expect_match(highlight("<script>x</script>", "script", around = FALSE), "&lt;", fixed = TRUE)
})

test_that("Ollama's model list says so when the server is not answering", {
  cfg <- kb_config(); cfg$ollama_base_url <- "http://127.0.0.1:9"
  om <- ollama_models(cfg, refresh = TRUE)
  expect_false(om$ok)
  expect_equal(nrow(om$models), 0)
  expect_match(om$detail, "not answering")
})

test_that("Ollama's model list holds only models that can write, within the allowlist", {
  cfg <- kb_config()
  om <- ollama_models(cfg, refresh = TRUE)
  skip_if_not(om$ok, "Ollama is not running")
  expect_false(any(grepl("embed", om$models$name)))
  skip_if(nrow(om$models) == 0, "no writing model pulled")
  first <- om$models$name[1]
  withr::local_envvar(KB_OLLAMA_MODELS = sub(":.*$", "", first))
  om2 <- ollama_models(cfg, refresh = TRUE)
  expect_true(all(startsWith(om2$models$name, sub(":.*$", "", first))))
  # A reader cannot save a model outside the list by sending its name.
  other <- setdiff(om$models$name, om2$models$name)
  skip_if(!length(other), "only one writing model pulled")
  st <- kb_chat_status(cfg, list(provider = "ollama", model = other[1], key = "", source = "reader"))
  expect_false(st$ok)
  expect_true(kb_chat_status(cfg, list(provider = "ollama", model = first, key = "", source = "reader"))$ok)
})

test_that("a reader's Azure endpoint must be an Azure OpenAI address", {
  expect_true(azure_endpoint_ok("https://res.openai.azure.com"))
  expect_false(azure_endpoint_ok("http://res.openai.azure.com"))
  expect_false(azure_endpoint_ok("https://169.254.169.254"))
  expect_false(azure_endpoint_ok("https://res.openai.azure.com.evil.example"))
  st <- kb_chat_status(kb_config(), list(provider = "azure", model = "m", key = "k", endpoint = "https://10.0.0.5", source = "reader"))
  expect_false(st$ok)
})

test_that("a question with nothing to search on asks for more", {
  expect_equal(search_letters("the", list(letters = data.frame(id = character())))$notice, "too_vague")
  expect_equal(search_letters("!!!", list(letters = data.frame(id = character())))$notice, "too_vague")
})

test_that("DHCS title clutter is removed, nested parentheses included", {
  expect_equal(clean_title("APL 20-017: Requirements for Reporting Managed Care Program Data (Supersedes APLs 14-013 (Revised) and 14-012)"),
               "Requirements for Reporting Managed Care Program Data")
  expect_equal(clean_title("APL 21-011: Grievance and Appeals Requirements (Supersedes APL 17-006) APL 21-011 Member Notices: Notice of Action"),
               "Grievance and Appeals Requirements")
})

test_that("names the letters never use are found, and only names", {
  idx <- list(words = c("medi-cal", "texas", "plus", "star", "service", "viagra", "kaiser", "calaim"))
  expect_equal(unknown_names("TRICARE referral rules for military families", idx), "TRICARE")
  expect_equal(unknown_names("referral rules under TRICARE and OSHA", idx), c("TRICARE", "OSHA"))
  expect_equal(unknown_names("Texas STAR+PLUS service coordination", idx), "STAR+PLUS")  # joined: missing as a whole
  expect_length(unknown_names("Nobody picked it up. We're not sure where it is", idx), 0)  # starts a sentence
  expect_equal(unknown_names("Is it covered in Oregon?", idx), "Oregon")                    # mid-sentence
  expect_length(unknown_names("limits on Viagra-type drugs for Kaiser members", idx), 0)   # the name part is there
  expect_equal(unknown_names("limits on Cialis-type drugs", idx), "Cialis")
  expect_length(unknown_names("what does calaim say about texas", idx), 0)                  # lower case: not a name
  expect_length(unknown_names("anything at all", list(words = character())), 0)           # no word list: no claim
})

test_that("a letter opens only from dhcs.ca.gov, over https", {
  expect_equal(dhcs_url("http://www.dhcs.ca.gov/formsandpubs/Documents/MMCDAPLsandPolicyLetters/APL2005/MMCDAPL05005.pdf"),
               "https://www.dhcs.ca.gov/formsandpubs/Documents/MMCDAPLsandPolicyLetters/APL2005/MMCDAPL05005.pdf")
  expect_equal(dhcs_url("https://dhcs.ca.gov/file/apl-20-011-eo-revision-pdf/"), "https://dhcs.ca.gov/file/apl-20-011-eo-revision-pdf/")
  expect_null(dhcs_url("https://www.dhcs.ca.gov.example.com/APL.pdf"))
  expect_null(dhcs_url("https://web.archive.org/web/2024/https://www.dhcs.ca.gov/x.pdf"))
  expect_null(dhcs_url("javascript:alert(1)"))
  expect_null(dhcs_url(NA_character_))
  expect_null(dhcs_url(""))
})

test_that("spreading over the graph can weigh links by time and run forward in time", {
  skip_if_not_installed("igraph")
  # A cites B (two years earlier) and C (ten years earlier); D cites A.
  L <- data.frame(id = c("A", "B", "C", "D"), issued = c("2020-01-01", "2018-01-01", "2010-01-01", "2022-01-01"))
  e <- data.frame(source = c("A", "A", "D"), target = c("B", "C", "A"), dt = c(2, 10, 2))
  g <- igraph::simplify(igraph::graph_from_data_frame(e, directed = FALSE, vertices = data.frame(name = L$id)),
                        edge.attr.comb = list(dt = "min"))
  fw <- igraph::graph_from_data_frame(data.frame(from = c("B", "C", "A"), to = c("A", "A", "D"), dt = c(2, 10, 2)),
                                      directed = TRUE, vertices = data.frame(name = L$id))
  idx <- list(graph = g, graph_fwd = fw, prior_raw = igraph::page_rank(g)$vector)
  seeds <- c(A = 1)
  flat <- spread_activation(idx, seeds, mode = "ppr")
  timed <- spread_activation(idx, seeds, mode = "ppr", tau = 2)
  expect_equal(unname(flat["B"]), unname(flat["C"]))           # without time, both neighbours alike
  expect_gt(timed["B"], timed["C"])                            # with it, the nearer in time gains more
  fwd <- spread_activation(idx, c(B = 1), mode = "ppr", forward = TRUE)
  expect_gt(fwd["D"], 0)                                       # forward: on to the later letter that cites it
  expect_equal(unname(fwd["C"]), 0)                            # never back to an earlier one
})

test_that("a flattened table is not quoted as a sentence", {
  expect_true(tableish(paste("Timely Access Standards 15 Provider Type Appointment Type Timely Access Standard 16",
    "PCP/Specialist Urgent Care appointment, no 48 hours Prior Authorization PCP/Specialist Urgent Care appointment,",
    "96 hours requiring Prior Authorization Non-Physician Mental Health Care or SUD Provider 17 Dental 18")))
  expect_false(tableish(paste("For urgent requests, the MCP must make its decision and notify the Member and the",
    "provider as expeditiously as the Member's health condition requires, and no later than 72 hours after",
    "receipt of the request for services, with a possible extension of up to 14 calendar days.")))
  expect_false(tableish("Short heading text"))
  expect_false(tableish("12 34 56"))
})

test_that("a model that fails rests only itself, and a lane that cannot be used is never embedded for", {
  # Nothing listens on port 9: every call fails at once.
  cfg <- list(embed_provider = "ollama", embed_model = "main-model", ollama_base_url = "http://127.0.0.1:9")
  old <- .search_cache$embed_down
  on.exit(.search_cache$embed_down <- old)
  .search_cache$embed_down <- list()
  expect_null(embed_question("x", cfg, "optional-model"))
  expect_s3_class(.search_cache$embed_down[["optional-model"]], "POSIXct")
  expect_null(.search_cache$embed_down[["main-model"]])        # the main model is not rested by it
  # A lane that is not built has no path, so search skips it before embedding.
  dir <- withr::local_tempdir()
  idx <- list(cfg = list(store_path = file.path(dir, "index.duckdb"), embed_model_2 = "gemma-x"))
  expect_null(side_lane_path(idx, "gemma"))
})

test_that("lanes.R loads what it needs when sourced on its own", {
  out <- system2(file.path(R.home("bin"), "Rscript"),
                 c("-e", shQuote(sprintf("source('%s'); cat(exists('kb_config'), exists('%%||%%'))",
                                         file.path(root, "R", "lanes.R")))),
                 stdout = TRUE, stderr = FALSE)
  expect_equal(tail(out, 1), "TRUE TRUE")
})

test_that("a second lane is searched only when it matches the index and the model", {
  dir <- withr::local_tempdir()
  cfg <- list(store_path = file.path(dir, "index.duckdb"), embed_model_2 = "gemma-x")
  writeLines("index", cfg$store_path)
  expect_false(lane_fresh(cfg, "gemma")$ok)                                  # not built
  meta <- list(model = "gemma-x", prefix = "", passages = 10, dims = 4,
               store_mtime = as.numeric(file.mtime(cfg$store_path)), built = "now")
  expect_true(lane_fresh(cfg, "gemma", meta)$ok)
  expect_match(lane_fresh(cfg, "gemma", utils::modifyList(meta, list(model = "other")))$detail, "built with other")
  expect_match(lane_fresh(cfg, "gemma", utils::modifyList(meta, list(store_mtime = meta$store_mtime - 3600)))$detail,
               "older than the index")
  expect_false(lane_fresh(utils::modifyList(cfg, list(embed_model_2 = "none")), "gemma", meta)$ok)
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

test_that("a retired letter is not called current", {
  idx <- idx_or_skip()
  expect_equal(idx$letters$status[idx$letters$id == "APL 18-013"], "retired")
  r <- search_letters("Is APL 18-013 still in effect?", idx)
  expect_match(r$statement[1], "no longer in effect: DHCS lists it as retired")
})

test_that("a question about a date is answered for that date", {
  idx <- idx_or_skip()
  expect_match(search_letters("Was APL 23-032 in effect in 2020?", idx)$statement[1], "was not in effect in 2020: it was issued")
  expect_match(search_letters("Was APL 17-014 in effect in 2018?", idx)$statement[1], "was in effect in 2018")
})

test_that("each replacement is given its own date", {
  idx <- idx_or_skip()
  st <- search_letters("Is APL 07-014 still in effect?", idx)$statement[1]
  expect_match(st, "APL 13-004 on February 12, 2013 and APL 13-014 on October 28, 2013")
})

test_that("a quote is cited at the page it is on", {
  idx <- idx_or_skip()
  e <- search_letters("Is APL 22-008 still in effect?", idx)$excerpt
  expect_equal(e$page, 15L)
})

test_that("a question about another state's program says the letters never mention it", {
  idx <- idx_or_skip()
  r <- search_letters("TRICARE referral rules for military families", idx)
  expect_equal(r$absent, "TRICARE")
  expect_match(paste(r$statement, collapse = " "), "The letters never mention TRICARE")
  expect_null(r$excerpt)                       # no quote that looks like an answer
  expect_gt(nrow(r$letters), 0)                # the closest letters are still shown
  r2 <- search_letters("Who qualifies for Enhanced Care Management?", idx)
  expect_length(r2$absent, 0)
})

test_that("an as-of question's quote is not discounted for a letter in force on that date", {
  idx <- idx_or_skip()
  r <- search_letters("In 2019, which letter covered continuity of care for members transitioning into managed care?", idx)
  skip_if(is.null(r$excerpt), "no quote")
  # The quote is taken from a letter in force in 2019, whatever its status today.
  expect_true(in_force(idx, r$excerpt$id, r$as_of))
})


test_that("quote sentences come from the sentence store, and only the missing ones are embedded", {
  dir <- withr::local_tempdir()
  cfg <- list(store_path = file.path(dir, "index.duckdb"), embed_provider = "ollama",
              embed_model = "nomic-embed-text", ollama_base_url = "http://ollama.invalid")
  s <- c("The MCP must cover doula services for every member who asks.",
         "Plans must report each quarter to the Managed Care Operations Division.",
         "A sentence added after the store was built, so it is not stored.")
  dir.create(dirname(lane_path(cfg, "sentences")))
  sc <- DBI::dbConnect(duckdb::duckdb(), lane_path(cfg, "sentences"))
  DBI::dbExecute(sc, "CREATE TABLE sent (md5 VARCHAR, embedding FLOAT[3])")
  DBI::dbExecute(sc, sprintf("INSERT INTO sent VALUES ('%s', [1, 0, 0]), ('%s', [0, 1, 0])",
                             sentence_key(s[1]), sentence_key(s[2])))
  DBI::dbWriteTable(sc, "meta", data.frame(model = main_embed_model(cfg), sentences = 2L, dims = 3L, built = "now"))
  DBI::dbDisconnect(sc, shutdown = TRUE)

  con <- DBI::dbConnect(duckdb::duckdb(), array = "matrix")
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  idx <- list(con = con, cfg = cfg)
  .search_cache$sent_key <- NULL
  .search_cache$embed_down <- list()
  asked <- list()
  httr2::local_mocked_responses(function(req) {
    asked[[length(asked) + 1]] <<- unlist(req$body$data$input)
    httr2::response_json(body = list(embeddings = list(c(0, 0, 1))))
  })
  v <- sentence_vectors(idx, s)
  expect_equal(unname(v[seq_len(nrow(v)), , drop = FALSE]), rbind(c(1, 0, 0), c(0, 1, 0), c(0, 0, 1)))
  expect_equal(attr(v, "stored"), 2L)
  expect_equal(asked, list(s[3]))                       # only the sentence the store lacks

  # A store made with another model is not used: every sentence is embedded.
  sc <- DBI::dbConnect(duckdb::duckdb(), lane_path(cfg, "sentences"))
  DBI::dbExecute(sc, "UPDATE meta SET model = 'ollama:some-other-model'")
  DBI::dbDisconnect(sc, shutdown = TRUE)
  Sys.setFileTime(lane_path(cfg, "sentences"), Sys.time() + 5)
  expect_null(sentence_store(idx))
  .search_cache$sent_key <- NULL
})

test_that("the sentence split the store is built from is the one quotes are chosen from", {
  t <- "ALL PLAN LETTER 22-008 Page 3 Plans must cover doula services for members who ask. ALL PLAN LETTER 22-008 Page 4 Each plan must report doula use to DHCS every quarter. Short one."
  x <- excerpt_sentences(t, 3L)
  expect_equal(x$s, c("Plans must cover doula services for members who ask.",
                      "Each plan must report doula use to DHCS every quarter."))
  expect_equal(x$pg, c(3L, 4L))
  expect_equal(x$src, c(1L, 1L))
  expect_equal(sentence_key("abc"), digest::digest("abc", algo = "md5", serialize = FALSE))
})
