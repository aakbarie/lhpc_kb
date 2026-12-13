# Grievance & Appeals Timeliness — an operational instrument.
#
# Organised around the decision, not the data source. Five steps, in order,
# with the case as the unit: Identify, Assemble, Apply, Decide, Prove.
#
# The design constraints that matter, and where they are enforced:
#
#   * Machine output is advisory and labelled. Extraction is proposed for
#     operator confirmation; nothing machine-written closes a gate. The
#     enforcement is in R/ledger.R, which rejects a consequential event with a
#     non-human actor — the UI merely reflects a rule it cannot bypass.
#   * Policy keeps its authority. The framework panel shows retrieved text
#     from the corpus with its document and page, or shows nothing. It never
#     paraphrases and never generates.
#   * Work produces the record. Every consequential action writes to the
#     ledger as it happens; the audit trail is a by-product of doing the job,
#     not a report assembled afterwards.
#
# Run:  Rscript -e 'shiny::runApp(".", port = 8110)'

suppressPackageStartupMessages({
  library(shiny); library(bslib)
})

# The instrument owns its modules; the corpus (store, config, helpers) lives
# one level up and is READ, never written to, from here.
local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d)
    d <- dirname(d)
  for (f in c("fetch_common.R", "config.R", "causalytics_theme.R", "readiness.R"))
    source(file.path(d, "R", f))
  for (f in c("passport.R", "ledger.R", "independence.R", "cases.R",
              "assistant.R", "policies.R", "search.R", "intake.R"))
    source(file.path(d, "instrument", "R", f))
})

# Serve the corpus PDFs read-only so a citation can open the source at the
# cited page. Same anchor the citation uses, so the two cannot disagree.
# The folder is created if absent: addResourcePath() refuses a missing
# directory, and on a fresh clone that refusal stopped the app before it
# could say why. Links are only drawn for files that exist (pdf_exists()).
local({
  pdf_dir <- kb_config()$pdf_dir
  dir.create(pdf_dir, recursive = TRUE, showWarnings = FALSE)
  shiny::addResourcePath("corpus", pdf_dir)
})

ledger_init()
OPERATOR <- Sys.getenv("KB_OPERATOR", "a.rivera")
SPEC <- instrument_spec("grievance-timeliness")
# The spec hash, not the full passport: the passport needs the NIST catalog,
# which the app never displays and a fresh clone does not have.
SPEC_VERSION <- spec_sha256("grievance-timeliness")

# What this installation has. Printed to the console now, shown as a banner
# and a Status page in the app, and consulted wherever a feature depends on
# a component — so a missing store reads as "not built", never as "no match".
READY <- kb_readiness()
readiness_report(READY, "instrument")

# Causalytics identity — the tokens and component patterns from
# ../causalytics/styles.css, not an approximation of the rendered site. Two
# things the deployed CSS had obscured behind Quarto's defaults and are
# corrected here: headings are the system sans at weight 720 with -.06em
# tracking (not a condensed uppercase face), and eyebrows are BLUE mono.
#' A link that opens the source document inside the instrument.
#'
#' target="_blank" was wrong here: the case is the unit of work, and sending
#' the operator to a browser tab to read the policy they are deciding against
#' breaks that — they lose the gates, the clock and the ledger panel at the
#' moment they most need them. One shared input carries the request so the
#' page does not need an observer per link; {priority:"event"} makes a repeat
#' click on the same document re-open it.
pdf_open_link <- function(url, label, text, class = "cau-badge", style = NULL) {
  if (is.null(url)) return(NULL)
  esc <- function(x) gsub("'", "\\\\'", gsub("\\\\", "\\\\\\\\", x %||% ""))
  tags$a(href = "#", class = class, style = style,
         onclick = sprintf(
           "Shiny.setInputValue('open_pdf',{url:'%s',label:'%s'},{priority:'event'});return false;",
           esc(url), esc(label)),
         text)
}

# Gate status maps onto the shared chip vocabulary; the mapping is the only
# part specific to this instrument.
status_badge <- function(s)
  cau_badge(s, switch(s, met = "done", open = "pending",
                      `due soon` = "warn", breached = "bad"))

fmt_remaining <- function(h, met) {
  if (isTRUE(met)) return("—")
  if (is.na(h)) return("no clock")
  if (h < 0) sprintf("%.0f h over", abs(h))
  else if (h < 48) sprintf("%.0f h left", h)
  else sprintf("%.0f d left", h / 24)
}

ui <- page_sidebar(
  title = NULL,
  theme = cau_theme(), cau_head("Grievance Timeliness"),
  sidebar = sidebar(
    width = 345, bg = CAU$paper,
    div(class = "cau-brand mb-1", "Causalytics"),
    div(class = "cau-display", style = "font-size:21px;margin:.55rem 0 .2rem;",
        "Grievance & Appeals Timeliness"),
    div(class = "d-flex justify-content-between align-items-center mb-3 pb-3 cau-rule",
        eyebrow("Instrument / 0002"),
        span(class = "cau-badge",
             style = paste0("background:", CAU$strip_bg, ";color:", CAU$strip_fg, ";"),
             "PRE-OPERATIONAL")),
    # The doctrine is on screen because it is the operating rule of the
    # product, and because the ledger enforces it a few lines below.
    div(class = "cau-doctrine mb-3",
        "The model may assist.", br(), "The framework governs.", br(),
        strong("A person decides.")),
    eyebrow("Case queue"),
    div(class = "mt-2", uiOutput("case_list")),
    hr(style = paste0("border-color:", CAU$line, ";opacity:1;")),
    uiOutput("chain_status")
  ),
  uiOutput("readiness_banner"),
  uiOutput("case_header"),
  navset_card_tab(
    nav_panel("1 · Identify", uiOutput("identify")),
    nav_panel("2 · Assemble", uiOutput("assemble")),
    nav_panel("3 · Apply",    uiOutput("apply_ui")),
    nav_panel("4 · Decide",   uiOutput("decide")),
    nav_panel("5 · Prove",    uiOutput("prove")),
    nav_panel("Assist",       uiOutput("assist")),
    nav_panel("Policy Search", uiOutput("policy_search")),
    nav_panel("Status",       uiOutput("status_page"))
  )
)

server <- function(input, output, session) {
  ready_now <- reactiveVal(READY)
  observeEvent(input$readiness_recheck, ready_now(kb_readiness()))
  output$readiness_banner <- renderUI(readiness_banner(ready_now(), "instrument"))
  output$status_page <- renderUI(readiness_panel(ready_now(), "instrument"))

  cases <- SYNTHETIC_CASES()
  selected <- reactiveVal(cases$case_id[1])
  bump <- reactiveVal(0)                       # forces re-read after a write

  current <- reactive({
    bump()
    cases[cases$case_id == selected(), ]
  })
  gates <- reactive({
    bump()
    cc <- current()
    case_gates(cc$case_id, cc$received, cc$expedited)
  })

  output$case_list <- renderUI({
    bump()
    tagList(lapply(seq_len(nrow(cases)), function(i) {
      cc <- cases[i, ]
      g <- case_gates(cc$case_id, cc$received, cc$expedited)
      worst <- if (any(g$status == "breached")) "breached"
               else if (any(g$status == "due soon")) "due soon"
               else if (all(g$status == "met")) "met" else "open"
      actionLink(paste0("pick_", i), class = "d-block mb-2 text-decoration-none",
        div(class = "p-2",
            style = if (cc$case_id == selected())
              paste0("background:", CAU$active_bg, ";box-shadow:inset 4px 0 0 ", CAU$blue, ";")
              else "",
            div(class = "d-flex justify-content-between align-items-center",
                tags$code(cc$case_id), status_badge(worst)),
            div(class = "small text-muted", substr(cc$category, 1, 44))))
    }))
  })
  lapply(seq_len(nrow(cases)), function(i)
    observeEvent(input[[paste0("pick_", i)]], selected(cases$case_id[i])))

  output$case_header <- renderUI({
    cc <- current()
    div(class = "mb-3 pb-3 cau-rule",
        eyebrow(pulse = TRUE, paste0("Case / ", cc$case_id,
                if (!is.na(cc$subject_ref)) paste0("  \u00b7  reviewing ", cc$subject_ref) else "")),
        div(class = "cau-display", style = "font-size:30px;margin:.5rem 0 .45rem;",
            cc$category),
        div(style = paste0("font-size:12.5px;color:", CAU$ink_soft, ";"),
            "member ", tags$code(cc$member),
            " \u00b7 received ", format(cc$received, "%Y-%m-%d %H:%M"),
            if (cc$expedited) span(class = "cau-badge ms-2",
                style = paste0("background:", CAU$signal, ";color:#fff;"), "EXPEDITED")))
  })

  # --- 1 Identify -------------------------------------------------------------
  output$identify <- renderUI({
    cc <- current()
    ev <- ledger_current(cc$case_id)
    done <- any(ev$event_type == "operator.confirmed" & ev$gate_id == "CLASSIFY")
    tagList(
      p(class = "text-muted", "Resolve the subject and confirm the machine's reading of the intake."),
      div(class = "cau-panel p-3 mb-3",
          eyebrow("Intake text"),
          p(cc$intake)),
      div(class = "cau-panel p-3 mb-3",
          div(class = "d-flex align-items-center gap-2 mb-2",
              span(class = "cau-badge",
                   style = paste0("background:", CAU$ink, ";color:#fff;"), "MACHINE \u00b7 ADVISORY"),
              span(style = paste0("font-size:11.5px;color:", CAU$ink_soft, ";"),
                   "proposed classification — not a determination")),
          tags$ul(
            tags$li(strong("Type: "), "Grievance (not an inquiry)"),
            tags$li(strong("Expedited criteria: "),
                    if (cc$expedited) "appears met — urgent clinical risk asserted"
                    else "not apparent from intake"),
            tags$li(strong("Subject: "), cc$member))),
      if (done) div(class = "alert alert-success py-2",
                    "Confirmed by ", strong(OPERATOR), " — recorded in the ledger.")
      else tagList(
        # Intake covariates are captured HERE, before any assistance is
        # possible, because the measurement contract requires them at intake:
        # a covariate recorded after the assistant is consulted may have been
        # affected by it, and adjusting for such a variable damages the
        # estimate rather than protecting it.
        div(class = "cau-panel p-3 mb-3",
            eyebrow("Intake assessment"),
            div(style = paste0("font-size:12.5px;color:", CAU$ink_soft, ";margin:.3rem 0 .5rem;"),
                "Required by the measurement contract. Recorded before the framework ",
                "assistant is available on this case."),
            sliderInput("intake_complexity", "How involved is this case? (1 simple - 10 complex)",
                        1, 10, value = 5, step = 1, width = "100%"),
            div(style = paste0("font-size:11.5px;color:", CAU$ink_soft, ";"),
                "Queue depth and your tenure are recorded automatically; ",
                "social barriers need a member-record connector this deployment lacks.")),
        textAreaInput("classify_why", "Rationale (required)", width = "100%", rows = 2,
                      placeholder = "Why is this classification correct?"),
        actionButton("confirm_class", "Confirm classification", class = "btn-primary"),
        div(class = "form-text",
            "Confirming records a human act. Misclassification restarts the clock under the wrong gate."))
    )
  })

  observeEvent(input$confirm_class, {
    why <- trimws(input$classify_why %||% "")
    if (!nzchar(why)) {
      showNotification("A rationale is required — the ledger will not accept the act without one.",
                       type = "error"); return()
    }
    cc <- current()
    # Intake first: the covariates must precede the classification act, and
    # the append-only ledger makes that ordering verifiable rather than
    # asserted.
    if (!any(ledger_events(cc$case_id)$event_type == "case.created"))
      record_intake(cc$case_id, OPERATOR, expedited = cc$expedited,
                    complexity = input$intake_complexity %||% NA_real_,
                    subject_ref = cc$subject_ref, category = cc$category,
                    occurred_at = cc$received)
    ledger_append(cc$case_id, "operator.confirmed", OPERATOR, "human",
                  rationale = why, gate_id = "CLASSIFY",
                  authority = "APL 21-011", framework_version = SPEC_VERSION,
                  subject_ref = cc$subject_ref,
                  payload = list(classification = "grievance"))
    bump(bump() + 1)
    showNotification("Classification confirmed and written to the ledger.", type = "message")
  })

  # --- 2 Assemble -------------------------------------------------------------
  output$assemble <- renderUI({
    cc <- current()
    sources <- list(
      list(n = "Grievance intake", s = "connected", d = "1 record — the intake above"),
      list(n = "Claims history", s = "unavailable", d = "no connector configured in this deployment"),
      list(n = "Authorizations", s = "unavailable", d = "no connector configured in this deployment"),
      list(n = "Call recordings", s = "unavailable", d = "no connector configured in this deployment"),
      # Read from the store, not written in: a fixed count here said
      # "connected" on installations that had no corpus at all.
      local({
        r <- ready_now(); row <- r[r$id == "store", ]
        if (ready(r, "store")) list(n = "Policy corpus", s = "connected", d = row$detail)
        else list(n = "Policy corpus", s = "unavailable",
                  d = "not built on this installation — see the Status tab")
      }))
    tagList(
      p(class = "text-muted",
        "Pull each source in one pass and label what could not be reached. An unavailable system is shown, never silently omitted — a case decided on partial evidence must show which part was missing."),
      div(class = "cau-panel", lapply(sources, function(s)
        div(class = "d-flex justify-content-between align-items-center p-2 border-bottom",
            div(strong(s$n), div(class = "small text-muted", s$d)),
            span(class = if (s$s == "connected") "badge bg-success" else "badge bg-secondary",
                 toupper(s$s))))),
      div(class = "small text-muted mt-2",
          "Provenance is preserved per fact; sensitive fields are minimised at retrieval."))
  })

  # --- 3 Apply ----------------------------------------------------------------
  output$apply_ui <- renderUI({
    g <- gates()
    tagList(
      p(class = "text-muted",
        "The authorized framework and its clocks. Gate text is retrieved from the policy corpus with its source; the instrument does not paraphrase policy."),
      readiness_notice(ready_now(), "store",
        "Gate clocks and statuses below are computed from the instrument spec and the ledger and are complete. The policy passage that each gate cites cannot be shown until the corpus is built."),
      div(class = "cau-panel", lapply(seq_len(nrow(g)), function(i) {
        row <- g[i, ]
        auth <- gate_authority_text(row$basis, gate_terms(row$gate_id, row$obligation))
        div(class = "p-3 border-bottom",
            div(class = "d-flex justify-content-between",
                div(strong(row$obligation),
                    div(class = "small text-muted",
                        row$clock, " · ", row$basis, " · due ",
                        format(row$due, "%Y-%m-%d %H:%M"))),
                div(status_badge(row$status),
                    div(class = "small text-muted text-end mt-1",
                        fmt_remaining(row$remaining, row$met)))),
            div(class = "small mt-2",
                span(class = "text-uppercase text-muted", "Automatable: "), row$automatable),
            if (!is.null(auth)) div(class = "mt-2 p-2 cau-panel",
                div(class = "d-flex justify-content-between align-items-start",
                    div(style = paste0("font-size:11px;color:", CAU$ink_soft, ";"),
                        "Retrieved from ", tags$code(auth$plan_id[1]), " \u00b7 ",
                        substr(auth$title[1], 1, 52), " \u00b7 p.", auth$page[1]),
                    if (pdf_exists(auth$plan_id[1], auth$filename[1]))
                      pdf_open_link(pdf_url(auth$plan_id[1], auth$filename[1], auth$page[1]),
                        paste0(auth$policy_number[1] %||% auth$plan_id[1], " \u00b7 p.", auth$page[1]),
                        "OPEN PDF",
                        style = paste0("background:", CAU$blue, ";color:#fff;text-decoration:none;"))),
                div(class = "mt-1", style = "font-size:12.5px;font-style:italic;",
                    paste0(substr(gsub("[[:space:]]+", " ", auth$passage[1]), 1, 400), "\u2026")))
            else div(class = "mt-2 small text-muted fst-italic",
                     "No corpus passage bound to this gate in this deployment."),
            local({
              pol <- applicable_policies(row$basis, limit = 6)
              if (is.null(pol) || !nrow(pol)) return(NULL)
              div(class = "mt-2",
                eyebrow("Applicable plan policies"),
                div(class = "mt-1", lapply(seq_len(nrow(pol)), function(j) {
                  ex <- pdf_exists(pol$plan_id[j], pol$filename[j])
                  pg <- if (ex) policy_page_for(pol$plan_id[j], pol$filename[j],
                                                gate_terms(row$gate_id, row$obligation)) else NA
                  div(class = "d-flex justify-content-between align-items-center py-1",
                      style = paste0("font-size:12.5px;border-bottom:1px solid ", CAU$line, ";"),
                      div(tags$code(style = "font-size:11px;", pol$plan_id[j]),
                          span(class = "ms-2", substr(pol$label[j], 1, 58))),
                      if (ex) pdf_open_link(pdf_url(pol$plan_id[j], pol$filename[j], pg),
                                     paste0(pol$plan_id[j], " \u00b7 ", substr(pol$label[j], 1, 60)),
                                     if (is.na(pg)) "OPEN" else paste0("p.", pg),
                                     class = "",
                                     style = paste0("color:", CAU$blue, ";font-size:11.5px;",
                                                    "font-family:", CAU$mono, ";text-decoration:none;",
                                                    "cursor:pointer;"))
                      else span(style = paste0("color:", CAU$ink_soft, ";font-size:11px;"),
                                "not in corpus"))
                })))
            }))
      })))
  })

  # --- 4 Decide ---------------------------------------------------------------
  output$decide <- renderUI({
    cc <- current(); g <- gates()
    ev <- ledger_current(cc$case_id)
    decided <- any(ev$event_type == "disposition.recorded")
    open_gate <- g$gate_id[!g$met & g$gate_id != "CLASSIFY"]
    chk <- independence_check(cc$case_id, OPERATOR, cc$subject_ref)
    prior <- ledger_events(cc$case_id)
    prior <- prior[prior$event_type == "prior_decision.attested", , drop = FALSE]

    tagList(
      p(class = "text-muted",
        "The determination is a human act. Machine assistance cannot answer a gate or issue the disposition — the ledger rejects the write."),

      # Independence is shown BEFORE the form, not enforced only on submit: an
      # operator who cannot lawfully decide this case should learn that when
      # they open it, not after composing a rationale.
      div(class = if (chk$clear) "cau-panel p-3 mb-3" else "cau-strip p-3 mb-3",
          eyebrow("Reviewer independence"),
          div(class = "mt-1", style = paste0("font-weight:", if (chk$clear) "500" else "700", ";"),
              chk$statement),
          div(class = "small text-muted mt-1",
              "Resolver: ", tags$code(OPERATOR), " · ",
              if (nrow(prior))
                paste0(nrow(prior), " attested prior determination(s) on ", cc$subject_ref)
              else "no prior determination attested for this subject"),
          if (!chk$clear) div(class = "small mt-2",
              "The ledger will refuse this disposition. Reassign to a reviewer who did not participate in the prior decision and does not report to anyone who did.")),

      if (decided) div(class = "alert alert-success",
        strong("Disposition recorded."), " See the Prove tab for the ledger entry.")
      else if (!chk$clear) div(class = "text-muted fst-italic",
        "Disposition unavailable to this operator.")
      else tagList(
        selectInput("gate_pick", "Gate being answered", choices = open_gate, width = "420px"),
        radioButtons("disposition", "Disposition",
                     choices = c("Upheld — plan acted correctly" = "upheld",
                                 "Overturned — remedy required" = "overturned",
                                 "Partially upheld" = "partial"), width = "100%"),
        textAreaInput("decide_why", "Rationale (required)", rows = 3, width = "100%",
                      placeholder = "What evidence supports this determination, and under which provision?"),
        actionButton("record_decision", "Record disposition", class = "btn-primary"),
        div(class = "form-text",
            "Writes actor, rationale, gate, authority and framework version to the append-only ledger."))
    )
  })

  observeEvent(input$record_decision, {
    why <- trimws(input$decide_why %||% "")
    if (!nzchar(why)) {
      showNotification("A rationale is required — the ledger will not accept the act without one.",
                       type = "error"); return()
    }
    cc <- current()
    ok <- tryCatch({
      ledger_append(cc$case_id, "disposition.recorded", OPERATOR, "human",
                    rationale = why, gate_id = input$gate_pick,
                    authority = "APL 21-011", framework_version = SPEC_VERSION,
                    subject_ref = cc$subject_ref,
                    payload = list(disposition = input$disposition)); TRUE
    }, error = function(e) { showNotification(conditionMessage(e), type = "error",
                                              duration = 12); FALSE })
    if (!ok) return()
    bump(bump() + 1)
    showNotification("Disposition written to the ledger.", type = "message")
  })

  # --- 5 Prove ----------------------------------------------------------------
  output$prove <- renderUI({
    cc <- current()
    ev <- ledger_events(cc$case_id)
    tagList(
      p(class = "text-muted",
        "The record produced by the work. Append-only: a correction is a new event that supersedes an earlier one; nothing is edited or removed."),
      if (!nrow(ev)) div(class = "text-muted fst-italic", "No events recorded for this case yet.")
      else div(class = "cau-panel", lapply(seq_len(nrow(ev)), function(i) {
        e <- ev[i, ]
        div(class = "p-2 border-bottom small",
            div(class = "d-flex justify-content-between",
                div(tags$code(e$event_type),
                    if (!is.na(e$gate_id)) span(class = "ms-2 badge bg-light text-dark", e$gate_id)),
                div(class = "text-muted", format(e$occurred_at, "%Y-%m-%d %H:%M:%S"))),
            div(class = "mt-1",
                span(class = if (e$actor_kind == "human") "badge bg-primary" else "badge bg-secondary",
                     toupper(e$actor_kind)),
                span(class = "ms-2", e$actor),
                if (!is.na(e$authority)) span(class = "ms-2 text-muted", "· ", e$authority)),
            if (!is.na(e$rationale)) div(class = "mt-1 fst-italic", e$rationale),
            div(class = "mt-1 text-muted",
                tags$code(style = "font-size:.75em", substr(e$hash, 1, 32), "…")))
      })))
  })

  # --- In-app document viewer -------------------------------------------------
  observeEvent(input$open_pdf, {
    info <- input$open_pdf
    if (is.null(info$url)) return()
    showModal(modalDialog(
      title = div(class = "d-flex justify-content-between align-items-center",
                  div(eyebrow("Source document"),
                      div(class = "cau-display", style = "font-size:17px;margin-top:3px;",
                          info$label %||% "Document")),
                  # An escape hatch, not the default: a browser tab is the
                  # right place to print or to keep a document open beside
                  # the case, and refusing that would be its own annoyance.
                  tags$a(href = info$url, target = "_blank", class = "cau-badge",
                         style = paste0("background:", CAU$strip_bg, ";color:",
                                        CAU$strip_fg, ";text-decoration:none;"),
                         "OPEN IN NEW TAB")),
      tags$iframe(src = info$url,
                  style = "width:100%;height:74vh;border:1px solid #d4d0c5;border-radius:3px;"),
      size = "xl", easyClose = TRUE,
      footer = modalButton("Close")))
  })

  # --- Policy search ----------------------------------------------------------
  # State guidance only. The scope is a product boundary, not a default: a
  # plan's own library is tenant data and does not ship with the instrument.
  SCOPE <- grievance_scope()
  sq <- reactiveVal(""); sf_status <- reactiveVal(character()); sf_apl <- reactiveVal(character())

  observeEvent(input$ps_go, sq(trimws(input$ps_q %||% "")))
  observeEvent(input$ps_status, sf_status(input$ps_status), ignoreNULL = FALSE)
  observeEvent(input$ps_apl, sf_apl(input$ps_apl), ignoreNULL = FALSE)

  output$policy_search <- renderUI({
    # No scope means no store (or no APLs in it). Say so rather than render
    # a search box that can only ever answer "no match".
    if (is.null(SCOPE) || !nrow(SCOPE)) return(tagList(
      eyebrow("State guidance · grievances"),
      div(class = "mt-2",
          readiness_notice(ready_now(), "store",
            "Policy Search ranks passages from the DHCS All Plan Letters in the corpus. No corpus is built on this installation, so there is nothing to search.") %||%
          div(class = "cau-strip p-3", style = "font-size:13px;",
              "The corpus is built but contains no DHCS All Plan Letters about grievances. ",
              "Fetch the dhcs_apl corpus and re-ingest: ",
              tags$code("Rscript -e 'source(\"R/fetch.R\"); fetch_all(\"dhcs_apl\")'")))))
    q <- sq()
    t0 <- Sys.time()
    hits <- if (nzchar(q)) apl_search(q, SCOPE, status = sf_status(),
                                      apls = sf_apl(), k = 25) else NULL
    ms <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")) * 1000)
    fac <- if (nzchar(q)) search_facets(q, SCOPE) else NULL

    tagList(
      div(class = "d-flex justify-content-between align-items-end mb-2",
          div(eyebrow("State guidance \u00b7 grievances"),
              div(style = paste0("font-size:12.5px;color:", CAU$ink_soft, ";margin-top:3px;"),
                  nrow(SCOPE), " DHCS All Plan Letters materially about grievances and appeals.",
                  " Plan policy libraries are tenant data and do not ship with the instrument.")),
          if (!is.null(fac)) div(style = paste0("font-family:", CAU$mono, ";font-size:11px;color:", CAU$ink_soft, ";"),
                                 fac$total, " results \u00b7 ", ms, " ms")),
      div(class = "d-flex gap-2 mb-3",
          div(style = "flex:1;", textInput("ps_q", NULL, value = q, width = "100%",
                                           placeholder = "Search state guidance \u2014 e.g. expedited grievance timeframe")),
          actionButton("ps_go", "Search", class = "btn-primary", style = "height:38px;")),

      if (!nzchar(q)) div(class = "cau-panel p-3",
          eyebrow("Letters in scope"),
          div(class = "mt-2", lapply(seq_len(min(10, nrow(SCOPE))), function(i)
            div(class = "d-flex justify-content-between py-1",
                style = paste0("font-size:12.5px;border-bottom:1px solid ", CAU$line, ";"),
                div(tags$code(SCOPE$policy_number[i]),
                    span(class = "ms-2", substr(sub("^APL [0-9-]+: ", "", SCOPE$title[i]), 1, 62))),
                div(span(class = "cau-badge",
                         style = paste0("background:",
                           if (SCOPE$status[i] == "Current") CAU$blue else CAU$strip_bg,
                           ";color:", if (SCOPE$status[i] == "Current") "#fff" else CAU$strip_fg, ";"),
                         toupper(SCOPE$status[i])))))))
      else div(class = "row",
        div(class = "col-3",
            div(class = "cau-panel p-3",
                eyebrow("Status"),
                checkboxGroupInput("ps_status", NULL, selected = sf_status(),
                  choiceNames = if (!is.null(fac)) sprintf("%s (%d)", names(fac$status), as.integer(fac$status)) else character(),
                  choiceValues = if (!is.null(fac)) names(fac$status) else character()),
                hr(style = paste0("border-color:", CAU$line)),
                eyebrow("Letter"),
                checkboxGroupInput("ps_apl", NULL, selected = sf_apl(),
                  choiceNames = if (!is.null(fac)) sprintf("%s (%d)", head(names(fac$apl), 8), head(as.integer(fac$apl), 8)) else character(),
                  choiceValues = if (!is.null(fac)) head(names(fac$apl), 8) else character()))),
        div(class = "col-9",
            if (is.null(hits)) div(class = "cau-panel p-3 fst-italic",
                                   "No passage in the scoped letters matches that query.")
            else div(lapply(seq_len(nrow(hits)), function(i) {
              h <- hits[i, ]
              div(class = "cau-panel p-3 mb-2",
                  div(class = "d-flex justify-content-between align-items-start",
                      div(tags$code(style = paste0("color:", CAU$blue, ";"), h$policy_number),
                          span(class = "cau-badge ms-2",
                               style = paste0("background:",
                                 if (h$status == "Current") CAU$blue else CAU$strip_bg,
                                 ";color:", if (h$status == "Current") "#fff" else CAU$strip_fg, ";"),
                               toupper(h$status)),
                          div(style = paste0("font-size:12.5px;color:", CAU$ink_soft, ";margin-top:3px;"),
                              substr(sub("^APL [0-9-]+: ", "", h$title), 1, 78), " \u00b7 p.", h$page)),
                      pdf_open_link(pdf_url(SEARCH_SOURCE, h$filename, h$page),
                        paste0(h$policy_number, " \u00b7 p.", h$page),
                        "OPEN PDF",
                        style = paste0("background:", CAU$blue, ";color:#fff;text-decoration:none;"))),
                  div(class = "mt-2", style = "font-size:13.5px;line-height:1.55;",
                      HTML(h$snippet)))
            }))))
    )
  })

  # --- Framework assistant ----------------------------------------------------
  asst <- reactiveVal(NULL)

  output$assist <- renderUI({
    cc <- current(); res <- asst()
    auth <- unique(gates()$basis[nzchar(gates()$basis)])
    tagList(
      p(style = paste0("color:", CAU$ink_soft, ";"),
        "Ask what the authorized framework requires. The assistant retrieves and",
        " cites; it cannot answer a gate or issue a disposition, and every",
        " exchange is written to the ledger."),
      div(class = "cau-panel p-3 mb-3",
          eyebrow("Scope"),
          div(class = "mt-1", style = "font-size:13px;",
              "Searching ", tags$code(paste(auth, collapse = ", ")),
              " only \u2014 the case narrative is never sent to the model.")),
      readiness_notice(ready_now(), "store",
        "The assistant answers only from corpus passages, and no corpus is built. Questions are still written to the ledger, and determination requests are still refused, but no passage can be retrieved."),
      readiness_notice(ready_now(), "llm",
        "Without a language model the assistant can retrieve and show passages, but cannot compose an answer from them."),
      textAreaInput("ask_q", NULL, width = "100%", rows = 2,
                    placeholder = "e.g. How long do we have to acknowledge a grievance?"),
      actionButton("ask_go", "Ask the framework", class = "btn-primary"),
      if (!is.null(res)) div(class = "mt-3",
        if (isTRUE(res$refused))
          div(class = "cau-strip p-3",
              eyebrow("Refused"),
              div(class = "mt-1", res$answer))
        else tagList(
          div(class = "cau-panel p-3",
              eyebrow("Machine \u00b7 advisory"),
              div(class = "mt-2", style = "font-size:14.5px;line-height:1.55;",
                  res$answer %||% res$note)),
          if (!is.null(res$citations) && length(res$citations$unverified))
            div(class = "cau-strip p-3 mt-2",
                eyebrow("Unverified citation"),
                div(class = "mt-1",
                    "The answer cites ",
                    paste(sub("#", " page ", res$citations$unverified), collapse = ", "),
                    ", which was not among the passages retrieved. Do not rely on it."))
          else if (!is.null(res$citations) && isTRUE(res$citations$uncited))
            div(class = "cau-strip p-3 mt-2", eyebrow("No citation"),
                div(class = "mt-1", "The answer cites no passage. Treat it as unsourced."))
          else if (!is.null(res$citations) && length(res$citations$cited))
            div(class = "mt-2", style = paste0("font-size:12px;color:", CAU$ink_soft, ";"),
                "Citations verified against retrieved passages: ",
                paste(sub("#", " p.", res$citations$cited), collapse = ", ")),
          if (!is.null(res$passages)) div(class = "mt-3",
            eyebrow("Passages shown to the model"),
            div(class = "cau-panel mt-2", lapply(seq_len(nrow(res$passages)), function(i)
              div(class = "p-2 border-bottom", style = "font-size:12.5px;",
                  div(style = paste0("color:", CAU$blue, ";font-family:", CAU$mono, ";font-size:11px;"),
                      res$passages$policy_number[i], " \u00b7 p.", res$passages$page[i]),
                  div(class = "mt-1", substr(gsub("[[:space:]]+", " ",
                      res$passages$passage[i]), 1, 300), "\u2026")))))
        ))
    )
  })

  observeEvent(input$ask_go, {
    q <- trimws(input$ask_q %||% "")
    if (!nzchar(q)) return()
    cc <- current()
    auth <- unique(gates()$basis[nzchar(gates()$basis)])
    asst(tryCatch(
      ask_framework(q, cc$case_id, authorities = auth, operator = OPERATOR,
                    spec_version = SPEC_VERSION),
      error = function(e) list(refused = FALSE, answer = paste("Error:", conditionMessage(e)))))
    bump(bump() + 1)
  })

  output$chain_status <- renderUI({
    bump()
    v <- ledger_verify()
    tagList(
      eyebrow("Decision ledger"),
      div(style = "font-size:12px;margin-top:3px;",
          tags$code(v$events), " events \u00b7 ",
          if (v$ok) span(style = paste0("color:", CAU$ink, ";font-weight:600;"), "CHAIN INTACT")
          else span(style = paste0("color:", CAU$signal, ";font-weight:700;"),
                    paste("BROKEN AT", v$broken_at))),
      div(class = "mt-2", eyebrow("Control passport")),
      div(style = "font-size:11px;margin-top:2px;",
          "NIST SP 800-53 Rev 5 \u00b7 LOW + 3"),
      div(class = "mt-2", eyebrow("Instrument spec")),
      div(tags$code(style = "font-size:10px;", substr(SPEC_VERSION, 8, 30))))
  })
}

shinyApp(ui, server)
