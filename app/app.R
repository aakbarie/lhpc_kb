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
for (f in c("search.R", "readiness.R", "answer.R")) source(file.path(ROOT, "R", f))

CFG <- kb_config()
PDF_DIR <- file.path(CFG$pdf_dir, "dhcs_apl")
dir.create(PDF_DIR, recursive = TRUE, showWarnings = FALSE)
addResourcePath("letters", PDF_DIR)

READY <- kb_readiness(CFG)
readiness_report(READY)
IDX <- apl_index(CFG)
# Re-read when ingest or build_graph rewrites the index or graph, so a
# running app picks up new letters without a restart.
index_stamp <- function() paste(file.mtime(c(CFG$store_path, graph_path(CFG))), collapse = "|")
current_index <- function() { IDX <<- apl_index(CFG); IDX }
if (ready(READY, "embed")) invisible(embed_question("warm up", CFG))   # load the model now, not on the first search

EXAMPLES <- c(
  "Who qualifies for Enhanced Care Management?",
  "Is APL 21-012 still in effect?",
  "doula services",
  "prior auth timeframes for urgent requests",
  "In 2019, which APL set threshold language standards?")

# --- small builders ------------------------------------------------------------

letter_url <- function(filename, page = 1) {
  if (is.na(filename) || !nzchar(filename)) return(NULL)
  sprintf("letters/%s#page=%d", utils::URLencode(filename, reserved = TRUE), as.integer(page %||% 1))
}

#' A link that opens a letter in the viewer. It is also a real link to the
#' PDF, so a middle-click or a blocked script still gets the reader there.
open_link <- function(id, page, label, filename) {
  href <- letter_url(filename, page)
  if (is.null(href)) return(span(label))
  tags$a(href = href, target = "_blank", class = "apl-open", `data-id` = id,
         `data-page` = as.integer(page %||% 1), label)
}

fmt_date <- function(d) if (is.na(d) || !nzchar(d)) "" else sub(" 0", " ", format(as.Date(d), "%b %d, %Y"))

status_badge <- function(r, as_of = NULL) {
  if (!is.null(as_of)) {
    live <- in_force(IDX, r$id, as_of)
    return(span(class = paste("badge", if (live) "badge-current" else "badge-old"),
                if (live) paste("In force", as_of_text(as_of)) else paste("Not in force", as_of_text(as_of))))
  }
  if (identical(r$status, "superseded"))
    span(class = "badge badge-old", paste("Superseded by", r$superseded_by))
  else span(class = "badge badge-current", "Current")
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
    a <- as.character(open_link(id, pg, id, r$filename))
    esc <- gsub(id, a, esc, fixed = TRUE)
  }
  HTML(esc)
}

letter_item <- function(r, res, i) {
  pages <- c(r$page, if (nzchar(r$more_pages)) as.integer(strsplit(r$more_pages, ",")[[1]]))
  pages <- pages[!is.na(pages)]
  tags$li(class = "result",
    div(class = "result-head",
      if (isTRUE(r$in_index)) open_link(r$id, r$page %||% 1, r$id, r$filename) else span(class = "result-id", r$id),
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
      if (!is.na(r$source_url) && nzchar(r$source_url)) tags$a(href = r$source_url, target = "_blank", rel = "noopener", "Open it on the DHCS site")),
    if (length(pages)) div(class = "pages", "Pages:",
      lapply(pages, function(pg) open_link(r$id, pg, pg, r$filename))))
}

response_ui <- function(res, ready_now, answer = NULL, llm_on = FALSE) {
  if (identical(res$notice, "no_index"))
    return(tagList(readiness_notice(ready_now, "store"),
                   lapply(res$statement %||% character(), function(s) p(class = "statement", s))))
  if (identical(res$notice, "no_match") && is.null(res$letters))
    return(div(class = "empty", p("Nothing in the letters matches that. Try other words, or an APL number.")))
  L <- res$letters
  tagList(
    if (!ready(ready_now, "embed")) readiness_notice(ready_now, "embed"),
    div(class = "response", `aria-live` = "polite",
      lapply(res$statement %||% character(), function(s) p(class = "statement", linkify(s, res))),
      if (!is.null(res$excerpt)) tags$figure(class = "excerpt",
        tags$blockquote(HTML(res$excerpt$html)),
        tags$figcaption(open_link(res$excerpt$id, res$excerpt$page,
                                  sprintf("%s, page %s", res$excerpt$id, res$excerpt$page), res$excerpt$filename))),
      answer_ui(answer, res, llm_on)),
    if (!is.null(L) && nrow(L)) tagList(
      h2(class = "results-heading", "Letters"),
      tags$ol(class = "results", lapply(seq_len(nrow(L)), function(i) letter_item(L[i, ], res, i)))))
}

answer_ui <- function(answer, res, llm_on) {
  if (!isTRUE(llm_on) || is.null(res$passages) || !nrow(res$passages)) return(NULL)
  if (is.null(answer))
    return(div(class = "ask", actionButton("ask", "Write a short answer", class = "btn-outline-primary btn-sm"),
               span(class = "ask-note", "A language model writes it from the passages below, and cites them.")))
  if (!isTRUE(answer$ok)) return(div(class = "alert alert-secondary small", "No answer: ", answer$detail))
  bad <- answer$citations[!answer$citations$ok, , drop = FALSE]
  div(class = "answer",
    h2(class = "answer-heading", "Written answer"),
    div(class = "answer-text", linkify(answer$text, res)),
    div(class = "answer-foot",
      if (nrow(bad)) span(class = "text-warning-emphasis",
        "Cited but not among the passages search returned: ", paste(bad$cite, collapse = "; "), ". ")
      else if (nrow(answer$citations)) span("Every citation matches a passage below. "),
      span(sprintf("Written by %s in %.1f s. Check it against the letters.", answer$model, answer$ms / 1000))))
}

viewer_ui <- function(id, page) {
  r <- IDX$letters[IDX$letters$id == id, , drop = FALSE]
  if (!nrow(r) || is.na(r$filename)) return(NULL)
  url <- letter_url(r$filename, page)
  # A query string that changes with each open makes the frame reload, so a
  # second page of the same letter actually jumps there.
  # The cache-buster makes a second click on the same letter jump to the new
  # page; navpanes=0 keeps the browser's thumbnail rail from taking a third
  # of the frame.
  src <- sub("#", sprintf("?v=%s#", format(as.numeric(Sys.time()) * 1000, scientific = FALSE)), url, fixed = TRUE)
  src <- paste0(src, "&navpanes=0&view=FitH")
  div(class = "viewer-card",
    div(class = "viewer-head",
      div(class = "viewer-title", strong(id), span(r$title)),
      div(class = "viewer-actions",
        span(class = "viewer-page", paste("Page", page)),
        tags$a(href = url, target = "_blank", rel = "noopener", "New tab"),
        if (!is.na(r$source_url) && nzchar(r$source_url))
          tags$a(href = r$source_url, target = "_blank", rel = "noopener", "DHCS original"),
        tags$button(type = "button", class = "btn-close", `aria-label` = "Close the letter",
                    onclick = "Shiny.setInputValue('close_viewer', Date.now(), {priority: 'event'})"))),
    tags$iframe(src = src, class = "viewer-frame", title = sprintf("%s, page %s", id, page)))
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
    radioButtons("llm_mode", NULL, choices, selected = if (cur$mode %in% choices) cur$mode else "off"),
    if (own_model_allowed()) conditionalPanel("input.llm_mode == 'own'",
      div(class = "own-model",
        selectInput("llm_provider", "Provider", LLM_PROVIDERS, selected = own$provider),
        textInput("llm_model", "Model", value = own$model %||% ""),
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

ui <- page_fluid(
  theme = theme,
  title = "APL Search",
  tags$head(tags$link(rel = "stylesheet", href = "app.css"), tags$script(src = "app.js"),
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
    tags$form(class = "search", role = "search", onsubmit = "return false;",
      tags$label(`for` = "q", class = "visually-hidden", "Search the All Plan Letters"),
      tags$input(id = "q", type = "search", class = "form-control form-control-lg", autocomplete = "off",
                 placeholder = "Ask about a requirement, or type an APL number", autofocus = NA),
      div(class = "examples", span("Try:"),
        lapply(EXAMPLES, function(e) tags$button(type = "button", class = "example", `data-q` = e, e)))),
    div(id = "main", class = "main",
      div(class = "results-col", uiOutput("response")),
      div(class = "viewer-col", uiOutput("viewer"))),
    tags$footer(class = "footer",
      p("Search ranks the letters without a language model. Passages are DHCS's own words; open the letter",
        " and read the page before relying on one. This is a search tool, not legal advice."),
      uiOutput("debug"))))

# --- server -------------------------------------------------------------------

server <- function(input, output, session) {
  ready_now <- reactiveVal(READY)
  query <- reactiveVal("")
  answer <- reactiveVal(NULL)
  open <- reactiveVal(NULL)
  # The reader's choice of model, for this session only.
  llm_state <- reactiveVal(list(mode = if (kb_chat_status(CFG)$ok) "server" else "off", own = NULL))
  llm_active <- reactive({
    st <- llm_state()
    switch(st$mode, server = server_llm(CFG), own = st$own, NULL)
  })
  debug <- reactive(identical(parseQueryString(session$clientData$url_search)$debug, "1"))

  # A shared link (?q=...) runs its search on arrival.
  observe({
    q <- parseQueryString(session$clientData$url_search)$q
    if (!is.null(q) && nzchar(q)) {
      session$sendCustomMessage("set_query", q)
      query(q)
    }
  }) |> bindEvent(session$clientData$url_search, once = TRUE)

  # Typing searches after a pause; Enter or an example searches at once.
  typed <- debounce(reactive(input$q_typed), 400)
  observe({ q <- trimws(typed()); if (nchar(q) >= 3 || !nzchar(q)) query(q) }) |> bindEvent(typed())
  observe(query(trimws(input$q_submit$value %||% ""))) |> bindEvent(input$q_submit)

  result <- reactive({
    q <- query()
    req(nzchar(q))
    search_letters(q, current_index())
  }) |> bindCache(query(), index_stamp())

  # The address bar carries the question, so a search can be shared as a link.
  observe({
    q <- query()
    answer(NULL)
    updateQueryString(if (nzchar(q)) paste0("?q=", utils::URLencode(q, reserved = TRUE)) else "?", mode = "replace")
  }) |> bindEvent(query(), ignoreInit = TRUE)

  output$banner <- renderUI(readiness_banner(ready_now()))
  output$response <- renderUI({
    if (!nzchar(query())) return(div(class = "intro",
      p("Type a question the way you would ask a colleague. Results show the letter, its status, and the page,",
        " and open beside this list."),
      if (!ready(ready_now(), "store")) readiness_notice(ready_now(), "store")))
    response_ui(result(), ready_now(), answer(), llm_on = !is.null(llm_active()))
  })

  observe({
    res <- result()
    llm <- llm_active()
    req(llm)
    a <- withProgress(message = "Writing an answer from the passages", value = 0.3, write_answer(res, CFG, llm))
    answer(a)
  }) |> bindEvent(input$ask)

  observe({
    o <- input$open_letter
    req(o$id)
    open(list(id = o$id, page = as.integer(o$page %||% 1)))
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
  observe({ ready_now(kb_readiness(CFG)); removeModal(); show_status() }) |> bindEvent(input$readiness_recheck)

  output$llm_badge <- renderUI({
    llm <- llm_active()
    if (is.null(llm)) return(NULL)
    span(class = "llm-badge", title = "Written answers are on", paste("Answers:", llm_label(llm)))
  })

  observe(showModal(modalDialog(title = "Answer settings", answer_settings_ui(llm_state()), easyClose = TRUE,
    footer = tagList(modalButton("Cancel"), actionButton("llm_save", "Save", class = "btn-primary")))) ) |>
    bindEvent(input$settings_link)

  # Suggest the provider's usual model when the provider changes.
  observe({
    prov <- input$llm_provider
    req(prov)
    if (!nzchar(input$llm_model %||% "") || (input$llm_model %in% LLM_DEFAULT_MODEL))
      updateTextInput(session, "llm_model", value = LLM_DEFAULT_MODEL[[prov]])
  }) |> bindEvent(input$llm_provider, ignoreInit = TRUE)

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
    } else {
      llm_state(list(mode = mode, own = st$own))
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
