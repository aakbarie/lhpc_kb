# APL Search: ask about Medi-Cal managed care requirements, get the letter
# and page that answer it.
#
# A thin front end over R/search.R. Search runs with no language model; a
# question returns a statement when the catalog or graph answers it outright,
# the best passage, and the letters ranked, each opening beside the results
# at the cited page. If a language model is configured, an extra button
# writes a short cited answer over the same passages (R/answer.R).
#
#   Rscript run.R            # from the project folder; http://127.0.0.1:8130

suppressPackageStartupMessages({ library(shiny); library(bslib); library(htmltools) })

ROOT <- local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  d
})
for (f in c("search.R", "readiness.R", "answer.R", "reviews.R")) source(file.path(ROOT, "R", f))

CFG <- kb_config()
PDF_DIR <- file.path(CFG$pdf_dir, "dhcs_apl")
# This server's copies when it has them (KB_VIEWER=auto), so the frame stays
# on this page's own address; see kb_viewer().
LOCAL_VIEWER <- identical(kb_viewer(CFG), "local")
if (LOCAL_VIEWER) {
  dir.create(PDF_DIR, recursive = TRUE, showWarnings = FALSE)
  addResourcePath("letters", PDF_DIR)
}

READY <- kb_readiness(CFG)
readiness_report(READY)
# Readiness is shared by every session and re-checked at most once a minute,
# so a component that comes up or goes down after start-up shows for
# everyone, without a restart.
READY_AT <- Sys.time()
readiness_now <- function(force = FALSE) {
  age <- difftime(Sys.time(), READY_AT, units = "secs")
  if ((force && age > 10) || age > 60) {
    READY <<- kb_readiness(CFG); READY_AT <<- Sys.time()
  }
  READY
}
IDX <- apl_index(CFG)
# Re-read when ingest or build_graph rewrites the index or graph, so a
# running app picks up new letters without a restart.
index_stamp <- function() paste(file.mtime(c(CFG$store_path, graph_path(CFG))), collapse = "|")
current_index <- function() { IDX <<- apl_index(CFG); IDX }
if (ready(READY, "embed")) invisible(embed_question("warm up", CFG))   # load the model now, not on the first search

# What readers ask and say about the answers, kept to measure search on real
# questions (R/reviews.R, eval/reviewed). KB_REVIEWS=0 turns it off.
REVIEWS_ON <- isTRUE(CFG$reviews)
REVIEW_VERSION <- if (REVIEWS_ON) review_version(ROOT)
letters_indexed <- function() sum(IDX$letters$in_index %in% TRUE)

# Written answers run in background R processes, so a reader waiting on a
# language model never holds up anyone else's search. Started on the first
# request; KB_ANSWER_WORKERS sets how many answers can be written at once.
# The worker is a local process: a reader's key reaches it in memory, over
# a local socket, and is never written anywhere.
answer_workers <- local({
  started <- FALSE
  function() {
    if (started) return(invisible(TRUE))
    n <- max(1L, suppressWarnings(as.integer(Sys.getenv("KB_ANSWER_WORKERS", "2"))), na.rm = TRUE)
    mirai::daemons(n)
    mirai::everywhere({ setwd(root); suppressMessages(source(file.path("R", "answer.R"))) }, root = ROOT)
    started <<- TRUE
    invisible(TRUE)
  }
})
onStop(function() try(mirai::daemons(0), silent = TRUE))

EXAMPLES <- c(
  "Who qualifies for Enhanced Care Management?",
  "Is APL 21-012 still in effect?",
  "doula services",
  "prior auth timeframes for urgent requests",
  "In 2019, which APL set threshold language standards?")

# --- small builders ------------------------------------------------------------

#' Where a letter opens, at a page: the copy this server keeps, or (when it
#' keeps none, or KB_VIEWER=dhcs) DHCS's. NULL when a local server has no copy
#' of this one. A PDF viewer reads the page from the fragment, which never
#' reaches DHCS.
letter_url <- function(r, page = 1) {
  if (is.null(r) || !nrow(r)) return(NULL)
  pg <- as.integer(page %||% 1)
  if (LOCAL_VIEWER) {
    f <- r$filename[1]
    if (is.na(f) || !nzchar(f) || !file.exists(file.path(PDF_DIR, f))) return(NULL)
    return(sprintf("letters/%s#page=%d", utils::URLencode(f, reserved = TRUE), pg))
  }
  u <- dhcs_url(r$source_url[1])
  if (is.null(u)) NULL else sprintf("%s#page=%d", u, pg)
}

letter_row <- function(id) IDX$letters[IDX$letters$id %in% id, , drop = FALSE]

#' A link that opens a letter in the viewer. It is also a real link to the
#' letter, so a middle-click or a blocked script still gets the reader there.
#' A local server missing this letter's PDF still links it: the viewer says
#' there is no copy here and offers DHCS's outside the app (never in its
#' frame), and the href is DHCS's, for a modified click or a phone.
open_link <- function(id, page, label, r = letter_row(id)) {
  href <- letter_url(r, page)
  if (is.null(href) && !is.null(r) && nrow(r)) {
    d <- dhcs_url(r$source_url[1])
    if (!is.null(d)) href <- sprintf("%s#page=%d", d, as.integer(page %||% 1))
  }
  if (is.null(href)) return(span(label))
  tags$a(href = href, target = "_blank", class = "apl-open", `data-id` = id,
         `data-page` = as.integer(page %||% 1), label)
}

#' A link that leaves the app, and says so: in an app that embeds this page
#' it opens the system browser. Only where this server has no copy to show.
external_link <- function(href, label)
  tags$a(href = href, target = "_blank", rel = "noopener", label,
         span(class = "external-note", " (opens outside this app)"))

fmt_date <- function(d) if (is.na(d) || !nzchar(d)) "" else sub(" 0", " ", format(as.Date(d), "%b %d, %Y"))

status_badge <- function(r, as_of = NULL) {
  if (!is.null(as_of)) {
    live <- in_force(IDX, r$id, as_of)
    return(span(class = paste("badge", if (live) "badge-current" else "badge-old"),
                if (live) paste("In force", as_of_text(as_of)) else paste("Not in force", as_of_text(as_of))))
  }
  switch(r$status %||% "unknown",
    superseded = span(class = "badge badge-old", paste("Superseded by", r$superseded_by)),
    retired = span(class = "badge badge-old", "Retired"),
    current = span(class = "badge badge-current", "Current"),
    NULL)   # unknown: no graph, so no claim either way
}

#' Turn "APL 23-032" in a plain sentence into a link to that letter.
linkify <- function(text, res) {
  esc <- htmlEscape(text)
  ids <- unique(regmatches(esc, gregexpr("APL \\d{2}-\\d{3}", esc))[[1]])
  for (id in ids) {
    r <- IDX$letters[IDX$letters$id == id, , drop = FALSE]
    if (!nrow(r) || !isTRUE(r$in_index)) next
    pg <- res$letters$page[match(id, res$letters$id)]
    if (is.null(pg) || is.na(pg)) pg <- 1
    a <- as.character(open_link(id, pg, id, r))
    esc <- gsub(id, a, esc, fixed = TRUE)
  }
  HTML(esc)
}

letter_item <- function(r, res, i) {
  pages <- c(r$page, if (nzchar(r$more_pages)) as.integer(strsplit(r$more_pages, ",")[[1]]))
  pages <- pages[!is.na(pages)]
  tags$li(class = "result",
    div(class = "result-head",
      if (isTRUE(r$in_index)) open_link(r$id, r$page %||% 1, r$id) else span(class = "result-id", r$id),
      span(class = "result-title", r$title),
      status_badge(r, res$as_of)),
    div(class = "result-meta",
      span(paste("Issued", fmt_date(r$issued))),
      if (!is.na(r$because)) span(class = "because", r$because),
      if (nzchar(r$supersedes) && (is.na(r$because) || !grepl(r$supersedes, r$because, fixed = TRUE)))
        span(paste("Replaces", r$supersedes))),
    if (isTRUE(r$in_index) && nzchar(r$snippet)) p(class = "snippet", HTML(r$snippet)),
    if (!isTRUE(r$in_index)) p(class = "snippet missing",
      "This letter is not in the index yet. ",
      # In the viewer, like every other letter, so it stays in the app. A
      # local server has no copy of a letter it has not fetched, and does not
      # frame DHCS's: the link says it leaves the app.
      if (!is.na(r$source_url) && nzchar(r$source_url))
        if (LOCAL_VIEWER) external_link(r$source_url, "Read it on dhcs.ca.gov")
        else open_link(r$id, 1, "Open it on the DHCS site")),
    if (length(pages)) div(class = "pages", "Pages:",
      lapply(pages, function(pg) tagAppendAttributes(open_link(r$id, pg, pg),
                                                      `aria-label` = sprintf("%s, page %s", r$id, pg)))))
}

response_ui <- function(res, ready_now, answer = NULL, llm_on = FALSE) {
  if (identical(res$notice, "no_index"))
    return(tagList(readiness_notice(ready_now, "store"),
                   lapply(res$statement %||% character(), function(s) p(class = "statement", s))))
  if (identical(res$notice, "too_vague"))
    return(div(class = "empty", p("Add a few words about the requirement, or an APL number, such as",
                                  " \"doula services\" or \"APL 23-032\".")))
  if (identical(res$notice, "no_match") && is.null(res$letters))
    return(tagList(div(class = "empty", p("Nothing in the letters matches that. Try other words, or an APL number.")),
                   uiOutput("review")))
  L <- res$letters
  tagList(
    if (!ready(ready_now, "embed")) readiness_notice(ready_now, "embed")
    else if (isFALSE(res$trace$embedded)) div(class = "alert alert-secondary small mb-3", role = "status",
      strong("Search by meaning is unavailable right now. "),
      switch(res$trace$embed_problem$reason %||% "",
        no_credits    = "The embedding service's account is out of credits, so these results match your words only. Status has the details.",
        size_mismatch = "The embedding model this server is set to use is not the one the index was built with, so these results match your words only. Status has the details.",
        "The embedding model did not answer, so these results match your words only.")),
    div(class = "visually-hidden", role = "status",
      if (!is.null(L) && nrow(L)) sprintf("%d letters found.", nrow(L)) else "No letters found."),
    div(class = "response",
      lapply(res$statement %||% character(), function(s) p(class = "statement", linkify(s, res))),
      if (!is.null(res$excerpt)) tags$figure(class = "excerpt",
        tags$blockquote(HTML(res$excerpt$html)),
        tags$figcaption(open_link(res$excerpt$id, res$excerpt$page,
                                  sprintf("%s, page %s", res$excerpt$id, res$excerpt$page)),
          if (!is.null(res$excerpt$note)) span(class = "excerpt-note", res$excerpt$note))),
      answer_ui(answer, res, llm_on)),
    # The reader's verdict on this search; its own output, so recording one
    # does not redraw the results.
    uiOutput("review"),
    if (!is.null(L) && nrow(L)) tagList(
      h2(class = "results-heading", "Letters"),
      tags$ol(class = "results", lapply(seq_len(nrow(L)), function(i) letter_item(L[i, ], res, i)))))
}

answer_ui <- function(answer, res, llm_on) {
  if (!isTRUE(llm_on) || is.null(res$passages) || !nrow(res$passages)) return(NULL)
  if (is.null(answer))
    return(div(class = "ask", actionButton("ask", "Write a short answer", class = "btn-outline-primary btn-sm"),
               span(class = "ask-note", "A language model writes it from the passages below, and cites them.")))
  if (isTRUE(answer$pending))
    return(div(class = "ask", role = "status",
               span(class = "spinner-border spinner-border-sm text-secondary", `aria-hidden` = "true"),
               span(class = "ask-note", "Writing an answer from the passages below. Search keeps working meanwhile.")))
  if (!isTRUE(answer$ok)) return(div(class = "alert alert-secondary small", "No answer: ", answer$detail))
  bad <- answer$citations[!answer$citations$ok, , drop = FALSE]
  div(class = "answer",
    h2(class = "answer-heading", "Written answer"),
    div(class = "answer-text", linkify(answer$text, res)),
    div(class = "answer-foot",
      if (nrow(bad)) span(class = "text-warning-emphasis",
        "Cited but not among the passages search returned: ", paste(bad$cite, collapse = "; "), ". ")
      else if (nrow(answer$citations)) span("Every letter and page cited is among the passages below. "),
      span(sprintf("Written by %s in %.1f s. Check it against the letters.", answer$model, answer$ms / 1000))))
}

#' The reader's verdict on a search: a row of choices, then (for the ones
#' that take a correction) a short form, then what was recorded. `st` is
#' NULL, list(pick = verdict, error = text) or list(done = verdict).
REVIEW_SHORT <- c(right = "Yes", wrong_page = "Right letter, wrong page", wrong_letter = "Another letter answers it",
                  replaced = "It shows a replaced letter", no_letter = "No letter answers this")
review_ui <- function(res, st) {
  has <- !is.null(res$letters) && nrow(res$letters) > 0
  if (!is.null(st$done)) return(div(class = "review review-done", role = "status", tabindex = "-1",
    span(sprintf("Recorded: %s. Thank you; real questions like this one are how search is tested.",
                 tolower(REVIEW_SHORT[[st$done]]))),
    tags$button(type = "button", class = "btn btn-link btn-sm p-0 review-again", "Change")))
  if (!is.null(st$pick)) {
    v <- st$pick
    first <- if (has) res$letters$id[1] else NULL
    return(div(class = "review review-form", role = "group", `aria-label` = REVIEW_SHORT[[v]],
      span(class = "review-q", switch(v,
        wrong_page = sprintf("Which page of %s answers it?", first),
        wrong_letter = "Which letter answers it?",
        replaced = "Which letter is in force now?")),
      div(class = "review-fields",
        # After a refusal, what the reader typed is put back.
        if (v != "wrong_page") textInput("review_letter", "Letter", value = st$typed$letter %||% "",
                                         placeholder = "APL 23-032", width = "11rem"),
        numericInput("review_page", if (v == "wrong_page") "Page" else "Page (optional)",
                     value = suppressWarnings(as.integer(st$typed$page %||% NA)), min = 1, step = 1, width = "7rem"),
        # Sends the fields with the click (app.js), so the server never reads
        # a value typed a moment before that has not reached it yet.
        tags$button(type = "button", class = "btn btn-primary btn-sm review-save", "Record"),
        tags$button(type = "button", class = "btn btn-link btn-sm review-cancel", "Cancel")),
      if (!is.null(st$error)) div(class = "review-error", role = "alert", st$error),
      p(class = "review-note", if (v == "wrong_page") "Leave the page empty if you are not sure; the letter is still recorded as right."
        else "If you do not know which, record it anyway. It is kept, but only a named letter is used as an answer.")))
  }
  choices <- if (has) names(REVIEW_SHORT) else c("wrong_letter", "no_letter")
  div(class = "review", role = "group", `aria-labelledby` = "review-q",
    span(id = "review-q", class = "review-q",
         if (has) "Did search find the letter that answers this?" else "Does a letter answer this?"),
    lapply(choices, function(v) tags$button(type = "button", class = "btn btn-outline-secondary btn-sm review-choice",
      `data-verdict` = v, title = REVIEW_VERDICTS[[v]],
      if (!has && v == "wrong_letter") "A letter does answer it" else REVIEW_SHORT[[v]])))
}

#' A stylesheet or script, named with its modification time, so a browser
#' that cached the old one fetches the new one after an update.
asset <- function(f) sprintf("%s?v=%s", f, format(as.numeric(file.mtime(file.path(ROOT, "app", "www", f))), scientific = FALSE))

close_button <- function()
  tags$button(type = "button", class = "btn-close", `aria-label` = "Close the letter")   # app.js closes it

viewer_ui <- function(id, page) {
  r <- letter_row(id)
  if (!nrow(r)) return(NULL)
  url <- letter_url(r, page)
  dhcs <- dhcs_url(r$source_url)
  head <- function(...) div(class = "viewer-head",
    div(class = "viewer-title", tabindex = "-1", strong(id), span(r$title)),
    div(class = "viewer-actions", ...))
  if (is.null(url)) return(div(class = "viewer-card",
    head(close_button()),
    div(class = "p-3",
      p(if (!isTRUE(r$in_index)) "This letter is not in the index yet, and this server has no copy of it."
        else if (LOCAL_VIEWER) "The PDF of this letter is not on this server, though its text is indexed."
        else "DHCS's address for this letter is not known, though its text is indexed."),
      if (!is.null(dhcs)) external_link(dhcs, "Read it on dhcs.ca.gov"))))
  # The frame is rebuilt on every open, so a second page of the same letter
  # loads at that page; the number after v= keeps two opens of one page from
  # looking identical. navpanes=0 keeps the browser's thumbnail rail from
  # taking a third of the frame.
  src <- sprintf("%s&v=%s&navpanes=0&view=FitH", url, format(round(as.numeric(Sys.time()) * 1000), scientific = FALSE))
  div(class = "viewer-card",
    head(
      status_badge(transform(r, superseded_by = paste(IDX$superseded_by[[id]] %||% character(), collapse = ", "))),
      span(class = "viewer-page", paste("Page", page)),
      # Grows this frame to the whole window, in the page (app.js). A new tab
      # here would leave the app: an embedding app hands it to the system
      # browser. A modified click on the letter's link still gets one.
      tags$button(type = "button", class = "btn btn-link btn-sm p-0 viewer-expand",
                  `aria-pressed` = "false", "Full screen"),
      close_button()),
    div(class = "viewer-body",
      span(class = "viewer-loading", role = "status",
           if (LOCAL_VIEWER) "Loading the letter…" else "Loading the letter from DHCS…"),
      tags$iframe(src = src, class = "viewer-frame", title = sprintf("%s, page %s", id, page),
                  referrerpolicy = "no-referrer")),
    if (!LOCAL_VIEWER) p(class = "viewer-note",
      "DHCS's own copy. If DHCS asks you to confirm you are a person, do it here in the frame."))
}

#' Answer settings: off, the server's model, or the reader's own provider,
#' model and key. The key field is never filled in from the server.
answer_settings_ui <- function(cur) {
  srv <- server_llm(CFG)
  srv_ok <- kb_chat_status(CFG, srv)$ok
  choices <- c("Off: search only" = "off")
  if (srv_ok) choices <- c(choices, stats::setNames("server", paste("This server's model:", llm_label(srv))))
  if (own_model_allowed()) choices <- c(choices, "My own provider and key" = "own")
  own <- cur$own %||% list(provider = "anthropic", model = LLM_DEFAULT_MODEL[["anthropic"]])
  tagList(
    p(class = "small text-body-secondary",
      "Search never uses a language model. Turn one on and each result gets a button that writes a short",
      " answer from the passages search found, citing them."),
    radioButtons("llm_mode", "Written answers", choices, selected = if (cur$mode %in% choices) cur$mode else "off"),
    if (own_model_allowed()) conditionalPanel("input.llm_mode == 'own'",
      div(class = "own-model",
        selectInput("llm_provider", "Provider", LLM_PROVIDERS, selected = own$provider),
        # A list of the server's own models for Ollama, a name to type otherwise.
        uiOutput("llm_model_ui"),
        conditionalPanel("input.llm_provider == 'ollama'",
          div(class = "small mb-2", actionLink("ollama_refresh", "Check the server again"))),
        conditionalPanel("input.llm_provider != 'ollama'",
          passwordInput("llm_key", "API key", placeholder = if (nzchar(own$key %||% "")) "saved for this session; type to replace" else ""),
          p(class = "small text-body-secondary",
            "Your key is kept in this session's memory on the server and sent only to the provider you choose.",
            " It is never saved or logged, and it is gone when you close the tab. Your question and the passages",
            " are sent to that provider too.")),
        conditionalPanel("input.llm_provider == 'azure'",
          textInput("llm_endpoint", "Azure OpenAI endpoint", value = own$endpoint %||% "",
                    placeholder = "https://<resource>.openai.azure.com"),
          textInput("llm_api_version", "API version", value = own$api_version %||% "2024-10-21")))),
    uiOutput("llm_check"))
}

newest_line <- function() {
  L <- IDX$letters[IDX$letters$in_index, , drop = FALSE]
  if (!nrow(L)) return("No letters indexed yet.")
  n <- L[nrow(L), ]
  sprintf("%s letters indexed. Newest: %s, %s.", format(nrow(L), big.mark = ","), n$id, fmt_date(n$issued))
}

# --- UI -----------------------------------------------------------------------

theme <- bs_theme(
  version = 5, bg = "#ffffff", fg = "#1c2230", primary = "#1f5f8b", secondary = "#5c6675",
  success = "#2f6f4e", warning = "#9a5b00", danger = "#a23b3b",
  base_font = font_collection("-apple-system", "BlinkMacSystemFont", "Segoe UI", "Roboto",
                              "Helvetica Neue", "Arial", "sans-serif"),
  heading_font = font_collection("-apple-system", "BlinkMacSystemFont", "Segoe UI", "Roboto",
                                 "Helvetica Neue", "Arial", "sans-serif"),
  code_font = font_collection("SFMono-Regular", "Menlo", "Consolas", "monospace"),
  "font-size-base" = "1rem", "line-height-base" = 1.55, "border-radius" = "0.375rem")

# Built per page load, so the collection line names the newest letter even
# after the index is rebuilt under a running app.
ui <- function(req) page_fluid(
  theme = theme,
  title = "APL Search",
  lang = "en",
  tags$a(href = "#main", class = "visually-hidden-focusable skip-link", "Skip to results"),
  tags$head(tags$link(rel = "stylesheet", href = asset("app.css")), tags$script(src = asset("app.js")),
            tags$meta(name = "description", content = "Search DHCS All Plan Letters for Medi-Cal managed care.")),
  div(class = "shell",
    tags$header(class = "masthead",
      div(class = "brand",
        h1("APL Search"),
        p(class = "tagline", "DHCS All Plan Letters for Medi-Cal managed care, searched to the page.")),
      div(class = "masthead-side",
        span(class = "corpus-line", newest_line()),
        uiOutput("llm_badge", inline = TRUE),
        actionLink("settings_link", "Answer settings"),
        actionLink("status_link", "Status"))),
    uiOutput("banner"),
    tags$form(class = "search", role = "search",
      tags$label(`for` = "q", class = "visually-hidden", "Search the All Plan Letters"),
      div(class = "search-row",
        tags$input(id = "q", type = "search", class = "form-control form-control-lg", autocomplete = "off",
                   placeholder = "Ask about a requirement, or type an APL number", autofocus = NA),
        tags$button(type = "submit", class = "btn btn-primary btn-lg search-go", "Search")),
      div(class = "examples", span("Try:"),
        lapply(EXAMPLES, function(e) tags$button(type = "button", class = "example", `data-q` = e, e)))),
    tags$main(id = "main", class = "main", tabindex = "-1",
      div(class = "results-col", uiOutput("response"),
        tags$footer(class = "footer",
          p("Search ranks the letters without a language model. Passages are DHCS's own words; open the letter",
            " and read the page before relying on one. This is a search tool, not legal advice."),
          if (REVIEWS_ON) p("Questions searched here, and what you mark about the answers, are kept on this server",
            " to test search against real questions. Anything shaped like a member ID, phone number or email is removed",
            " first. Please do not type a member's name."),
          uiOutput("debug"))),
      div(class = "viewer-col", uiOutput("viewer")))))

# --- server -------------------------------------------------------------------

# Errors reach readers as a generic message; the detail goes to the log.
options(shiny.sanitize.errors = TRUE)

server <- function(input, output, session) {
  # The page and its connection must come from the same site: another web
  # page cannot open a session here and drive it. (Set KB_CHECK_ORIGIN=0 if
  # a proxy rewrites the Host header.)
  origin <- session$request$HTTP_ORIGIN %||% ""
  host <- session$request$HTTP_HOST %||% ""
  if (!identical(Sys.getenv("KB_CHECK_ORIGIN", "1"), "0") && nzchar(origin) && nzchar(host) &&
      !identical(sub("^[a-z]+://", "", tolower(origin)), tolower(host))) {
    session$close()
    return(invisible())
  }
  ready_now <- reactiveVal(readiness_now())
  observe({ invalidateLater(60000); ready_now(readiness_now()) })
  query <- reactiveVal("")
  answer <- reactiveVal(NULL)
  open <- reactiveVal(NULL)
  # The reader's choice of model, for this session only.
  llm_state <- reactiveVal(list(mode = if (kb_chat_status(CFG)$ok) "server" else "off", own = NULL))
  llm_active <- reactive({
    st <- llm_state()
    switch(st$mode, server = server_llm(CFG), own = st$own, NULL)
  })
  # A query string the browser could not have made (a NUL byte, broken
  # UTF-8) parses as empty rather than ending the session in an error.
  url_params <- function(s) tryCatch(parseQueryString(s), error = function(e) list())
  debug <- reactive(identical(as.character(url_params(session$clientData$url_search)$debug)[1], "1"))

  # A shared link (?q=...) runs its search on arrival, and Back or Forward
  # brings back the search that address names.
  via <- reactiveVal("url")
  observe({
    q <- clean_query(url_params(session$clientData$url_search)$q)
    if (!identical(q, isolate(query()))) {
      session$sendCustomMessage("set_query", q)
      via("url"); query(q)
    }
  }) |> bindEvent(session$clientData$url_search)

  # Typing searches after a pause; Enter or an example searches at once.
  typed <- debounce(reactive(input$q_typed), 600)
  observe({ q <- clean_query(typed()); if (nchar(q) >= 3 || !nzchar(q)) { via("typed"); query(q) } }) |> bindEvent(typed())
  observe({ via("submit"); query(clean_query(input$q_submit$value)) }) |> bindEvent(input$q_submit)

  result <- reactive({
    q <- query()
    req(nzchar(q))
    search_letters(q, current_index())
  }) |> bindCache(query(), index_stamp())

  # The address bar carries the question, so a search can be shared as a link.
  # A search is a history entry, so Back returns to the last one. Typing
  # refines one entry rather than adding one per pause; arriving from Back
  # (the address already names this search) adds nothing.
  last_via <- "url"
  observe({
    q <- query()
    answer(NULL)
    open(NULL)   # a letter from the last search does not stay beside this one
    how <- isolate(via())
    if (!identical(clean_query(isolate(url_params(session$clientData$url_search)$q)), q)) {
      mode <- if (how == "typed" && last_via == "typed") "replace" else "push"
      updateQueryString(if (nzchar(q)) paste0("?q=", utils::URLencode(q, reserved = TRUE)) else "?", mode = mode)
    }
    last_via <<- how
  }) |> bindEvent(query(), ignoreInit = TRUE)

  # --- what readers ask and say about it (R/reviews.R) -------------------------
  # Each search is logged with its question redacted. While the reader is
  # still typing, a search refines the one before it rather than counting as
  # a question of its own, the same rule the history uses above.
  review_session <- if (REVIEWS_ON) review_session_id(session)
  search_id <- reactiveVal(NULL)
  review_state <- reactiveVal(NULL)
  last_logged <- list(id = NULL, via = NULL)
  observe({
    q <- query()
    review_state(NULL)
    if (!REVIEWS_ON || !nzchar(q)) { search_id(NULL); return() }
    res <- tryCatch(result(), error = function(e) NULL)
    how <- via()
    refines <- if (identical(how, "typed") && identical(last_logged$via, "typed")) last_logged$id
    id <- log_search(CFG, res, q, session = review_session, via = how, refines = refines,
                     version = REVIEW_VERSION, letters_indexed = letters_indexed())
    last_logged <<- list(id = id, via = how)
    search_id(id)
  }) |> bindEvent(query())   # not ignoreInit: a shared link's search arrives before this first runs

  output$review <- renderUI({
    req(REVIEWS_ON, search_id())
    review_ui(tryCatch(result(), error = function(e) NULL), review_state())
  })
  record_verdict <- function(v, letter = NULL, page = NULL) {
    log_verdict(CFG, search_id(), tryCatch(result(), error = function(e) NULL), v, query(),
                session = review_session, letter = letter, page = page)
    review_state(list(done = v))
  }
  # A choice that needs no correction is recorded at once; the others ask
  # for one first. An empty choice (Cancel, Change) goes back to the choices.
  observe({
    v <- clean_query(input$review_pick$verdict, max = 20)
    if (!nzchar(v)) return(review_state(NULL))
    req(REVIEWS_ON, search_id(), v %in% names(REVIEW_VERDICTS))
    if (v %in% c("right", "no_letter")) record_verdict(v) else review_state(list(pick = v))
  }) |> bindEvent(input$review_pick)
  observe({
    st <- review_state()
    v <- st$pick
    req(v, search_id())
    res <- tryCatch(result(), error = function(e) NULL)
    letter <- NULL
    o <- input$review_save
    txt <- clean_query(o$letter, max = 40)
    st$typed <- list(letter = txt, page = clean_query(o$page, max = 6))
    if (v %in% c("wrong_letter", "replaced") && nzchar(txt)) {
      # Exactly one letter, and one this server lists: a field that names two
      # is not a correction to guess from.
      ids <- unique(c(named_ids(txt), loose_ids(txt, IDX$letters$id)))
      if (length(ids) != 1 || !ids %in% IDX$letters$id) {
        review_state(utils::modifyList(st, list(error = if (length(ids) > 1)
          sprintf("\"%s\" names more than one letter. Type one, such as APL 23-032.", txt)
          else sprintf("\"%s\" is not a letter this server lists. Type its number, such as APL 23-032.", txt))))
        return()
      }
      letter <- ids
    }
    # A page belongs to the letter it is about: the reader's letter, or for
    # "wrong page" the one shown. A page that letter does not have is refused.
    about <- if (v == "wrong_page") res$letters$id[1] else letter
    page <- suppressWarnings(as.integer(clean_query(o$page, max = 6)))
    if (length(page) != 1 || is.na(page) || is.null(about)) page <- NULL
    if (!is.null(page)) {
      n <- suppressWarnings(as.integer(letter_row(about)$pages))
      if (page < 1 || (length(n) == 1 && !is.na(n) && page > n)) {
        review_state(utils::modifyList(st, list(error = sprintf("%s has no page %d%s.", about, page,
          if (length(n) == 1 && !is.na(n)) sprintf("; it has %d", n) else ""))))
        return()
      }
    }
    record_verdict(v, letter, page)
  }) |> bindEvent(input$review_save)

  output$banner <- renderUI(readiness_banner(ready_now()))
  output$response <- renderUI({
    if (!nzchar(query())) return(div(class = "intro",
      p("Type a question the way you would ask a colleague. Results show the letter, its status, and the page,",
        " and open beside this list."),
      if (!ready(ready_now(), "store")) readiness_notice(ready_now(), "store")))
    response_ui(result(), ready_now(), answer(), llm_on = !is.null(llm_active()))
  })

  answer_task <- ExtendedTask$new(function(res, llm) {
    mirai::mirai(c(write_answer(res, cfg, llm), list(question = res$question)), res = res, cfg = CFG, llm = llm)
  })
  observe({
    res <- result()
    llm <- llm_active()
    req(llm)
    answer_workers()
    answer(list(pending = TRUE))
    answer_task$invoke(res, llm)
  }) |> bindEvent(input$ask)
  # An answer that arrives after the reader has moved on to another search
  # is for that earlier search, and is dropped.
  observe({
    st <- answer_task$status()
    if (st == "success") {
      a <- answer_task$result()
      if (identical(a$question, isolate(result()$question))) answer(a)
    } else if (st == "error") {
      answer(list(ok = FALSE, detail = "the answer could not be written; try again"))
    }
  })

  observe({
    # Only a letter this server lists, at an address it built itself (DHCS's,
    # checked by dhcs_url(), or its own copy), at a page it has; anything else
    # the browser sends is ignored. Not-yet-indexed letters open too: their
    # address comes from the same manifest, and the alternative is a new tab.
    # A letter with no address here opens too: viewer_ui() then shows no
    # frame, only that this server has no copy, with DHCS's link if known.
    o <- input$open_letter
    id <- clean_query(o$id, max = 20)
    r <- IDX$letters[IDX$letters$id == id, , drop = FALSE]
    req(nrow(r) == 1)
    page <- suppressWarnings(as.integer(unlist(o$page))[1])
    n <- suppressWarnings(as.integer(r$pages))
    if (is.na(page) || page < 1 || (!is.na(n) && page > n)) page <- 1L
    open(list(id = id, page = page))
    # What the reader opened from this search: kept as an observation, never
    # as a label (a reader opens wrong letters too).
    if (REVIEWS_ON) log_open(CFG, search_id(), id, page, session = review_session)
  }) |> bindEvent(input$open_letter)
  observe(open(NULL)) |> bindEvent(input$close_viewer)
  output$viewer <- renderUI({
    o <- open()
    session$sendCustomMessage("viewer_open", !is.null(o))
    if (is.null(o)) return(NULL)
    viewer_ui(o$id, o$page)
  })
  # The viewer's column is hidden until a letter is open, and Shiny does not
  # render hidden outputs, so this one must render regardless.
  outputOptions(output, "viewer", suspendWhenHidden = FALSE)

  show_status <- function() showModal(modalDialog(
    title = "Installation status", readiness_panel(ready_now()), easyClose = TRUE, size = "l",
    footer = modalButton("Close")))
  observe(show_status()) |> bindEvent(input$status_link)
  observe(show_status()) |> bindEvent(input$show_status)
  observe({ ready_now(readiness_now(force = TRUE)); removeModal(); show_status() }) |> bindEvent(input$readiness_recheck)

  output$llm_badge <- renderUI({
    llm <- llm_active()
    if (is.null(llm)) return(NULL)
    span(class = "llm-badge", title = paste("Written answers by", llm_label(llm)), "Written answers on")
  })

  observe({
    output$llm_check <- renderUI(NULL)
    showModal(modalDialog(title = "Answer settings", answer_settings_ui(llm_state()), easyClose = TRUE,
      footer = tagList(modalButton("Cancel"), actionButton("llm_save", "Save", class = "btn-primary"))))
  }) |> bindEvent(input$settings_link)

  # A new provider gets an empty key field: a key typed for one provider
  # must never be sent to another.
  observe({
    req(input$llm_provider)
    updateTextInput(session, "llm_key", value = "")
    output$llm_check <- renderUI(NULL)
  }) |> bindEvent(input$llm_provider, ignoreInit = TRUE)

  # The model: for Ollama, chosen from what this server's Ollama has (asked
  # when Ollama is picked, or again on "Check again"); for a hosted provider,
  # typed, starting from its usual model.
  output$llm_model_ui <- renderUI({
    prov <- input$llm_provider
    req(prov)
    input$ollama_refresh
    cur <- isolate(llm_state())$own
    keep <- if (identical(cur$provider, prov)) cur$model %||% "" else ""
    if (!identical(prov, "ollama"))
      return(textInput("llm_model", "Model", value = if (nzchar(keep)) keep else LLM_DEFAULT_MODEL[[prov]]))
    om <- ollama_models(CFG, refresh = isTRUE(input$ollama_refresh > 0))
    srv <- server_llm(CFG)
    pick <- if (keep %in% om$models$name) keep
            else if (identical(srv$provider, "ollama") && srv$model %in% om$models$name) srv$model
            else if (paste0(srv$model, ":latest") %in% om$models$name) paste0(srv$model, ":latest")
            else om$models$name[1]
    tagList(
      if (nrow(om$models)) selectInput("llm_model", "Model on this server",
                                       stats::setNames(om$models$name, om$models$label), selected = pick)
      else textInput("llm_model", "Model", value = ""),
      p(class = "small text-body-secondary mb-1", om$detail))
  })

  observe({
    st <- llm_state()
    mode <- input$llm_mode %||% "off"
    if (mode == "own") {
      if (!own_model_allowed()) return()
      prev <- st$own %||% list()
      key <- input$llm_key %||% ""
      if (!nzchar(key) && identical(prev$provider, input$llm_provider)) key <- prev$key %||% ""
      own <- list(provider = input$llm_provider, model = trimws(input$llm_model %||% ""), key = key,
                  endpoint = trimws(input$llm_endpoint %||% ""), api_version = trimws(input$llm_api_version %||% ""),
                  source = "reader")
      chk <- kb_chat_status(CFG, own)
      if (!chk$ok) {
        output$llm_check <- renderUI(div(class = "alert alert-warning small mt-2", chk$detail))
        return()
      }
      llm_state(list(mode = "own", own = own))
      # The key now lives in this session on the server; drop the browser's copy.
      session$sendCustomMessage("forget_key", TRUE)
    } else {
      # Leaving "own" forgets the reader's key; choosing it again asks anew.
      own <- st$own
      if (!is.null(own)) own$key <- ""
      llm_state(list(mode = mode, own = own))
    }
    answer(NULL)
    removeModal()
  }) |> bindEvent(input$llm_save)

  output$debug <- renderUI({
    if (!debug() || !nzchar(query())) return(NULL)
    tr <- result()$trace
    ms <- unlist(tr[grep("_ms$", names(tr))])
    tags$pre(class = "trace", paste(c(
      sprintf("understood as: %s", tr$normalized),
      if (length(tr$changes)) sprintf("changes: %s", paste(tr$changes, collapse = "; ")),
      sprintf("intent: %s | embedded: %s | best distance: %.3f", result()$intent, tr$embedded, tr$best_distance %||% NA),
      paste(sprintf("%s %s ms", sub("_ms$", "", names(ms)), ms), collapse = " | ")), collapse = "\n"))
  })
}

shinyApp(ui, server)
