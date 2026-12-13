# The optional written answer.
#
# Search never needs this. When a language model is configured (see
# .env.example), the app offers to write a short answer over the passages
# search already found, the classic retrieve-then-answer pattern: one model
# call, no tools, so the time an answer takes is the model's time alone and
# the model can only cite what search showed it.
#
# Every citation in the answer is then checked against those passages. A
# letter or page the model cites that search did not return is flagged on
# screen, not silently removed.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d)
    d <- dirname(d)
  for (f in c("fetch_common.R", "config.R")) source(file.path(d, "R", f))
})

ANSWER_PROMPT <- paste(
  "You answer questions about California DHCS All Plan Letters (APLs), the state's guidance",
  "to Medi-Cal managed care plans, for plan staff and providers.",
  "Answer ONLY from the passages you are given. If they do not answer the question, say so in one sentence",
  "and do not guess.",
  "Cite each statement as (APL 23-032, page 4), using only the letters and pages in the passages.",
  "If a passage comes from a letter marked superseded, say which letter replaced it.",
  "If passages disagree, give both and cite both.",
  "Be brief: three to six sentences. The reader is between appointments.")

#' The prompt: the question, then each passage under a label that says which
#' letter and page it is, and whether the letter is still in effect.
answer_prompt <- function(res, max_passages = 6, max_chars = 1600) {
  p <- utils::head(res$passages, max_passages)
  if (is.null(p) || !nrow(p)) return(NULL)
  blocks <- vapply(seq_len(nrow(p)), function(i) {
    status <- if (identical(p$status[i], "superseded"))
      sprintf("superseded by %s", p$superseded_by[i]) else "current"
    sprintf("[%s, page %s | %s | issued %s | %s]\n%s", p$id[i], p$page[i], p$title[i], p$issued[i],
            status, substr(gsub("[[:space:]]+", " ", p$text[i]), 1, max_chars))
  }, "")
  paste0("Question: ", res$question, "\n\nPassages:\n\n", paste(blocks, collapse = "\n\n"))
}

#' Which citations in the answer match a passage search returned.
verify_citations <- function(text, passages) {
  m <- gregexpr("(?i)APL\\s*(\\d{2}-\\d{3})(?:\\s*,?\\s*(?:page|pages|p\\.)\\s*(\\d+))?", text, perl = TRUE)
  hits <- regmatches(text, m)[[1]]
  if (!length(hits)) return(data.frame(cite = character(), id = character(), page = integer(), ok = logical()))
  id <- paste("APL", sub("(?i).*?(\\d{2}-\\d{3}).*", "\\1", hits, perl = TRUE))
  page <- suppressWarnings(as.integer(ifelse(grepl("(?i)(page|p\\.)\\s*\\d+", hits, perl = TRUE),
                                             sub("(?i).*(?:page|pages|p\\.)\\s*(\\d+).*", "\\1", hits, perl = TRUE), NA)))
  ok <- vapply(seq_along(id), function(i) {
    rows <- passages[passages$id == id[i], , drop = FALSE]
    nrow(rows) > 0 && (is.na(page[i]) || page[i] %in% rows$page)
  }, logical(1))
  out <- data.frame(cite = hits, id = id, page = page, ok = ok, stringsAsFactors = FALSE)
  out[!duplicated(out$cite), , drop = FALSE]
}

#' Write the answer with `llm` (the server's model, or the reader's own).
#' Returns list(ok, text, citations, ms, model) or list(ok = FALSE, detail).
write_answer <- function(res, cfg = kb_config(), llm = server_llm(cfg)) {
  st <- kb_chat_status(cfg, llm)
  if (!st$ok) return(list(ok = FALSE, detail = st$detail))
  prompt <- answer_prompt(res)
  if (is.null(prompt)) return(list(ok = FALSE, detail = "search found no passages to answer from"))
  t0 <- Sys.time()
  reply <- tryCatch(kb_chat(ANSWER_PROMPT, cfg, llm)$chat(prompt), error = function(e) e)
  if (inherits(reply, "error")) {
    # Never echo a provider's error verbatim: some include the request,
    # and a request can include the key.
    msg <- conditionMessage(reply)
    msg <- gsub("(sk|key|AIza)[-_A-Za-z0-9]{8,}", "[key hidden]", msg, perl = TRUE)
    return(list(ok = FALSE, detail = substr(msg, 1, 300)))
  }
  text <- kb_chat_text(reply)
  list(ok = TRUE, text = text, citations = verify_citations(text, res$passages),
       ms = round(as.numeric(Sys.time() - t0, units = "secs") * 1000), model = llm_label(llm))
}
