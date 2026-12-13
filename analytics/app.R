# Outcome analytics for the instrument — a Causalytics product.
#
# Audience is a supervisor or compliance lead, not a case operator, which is
# why it is a separate app rather than a tab: the case worker needs the clock
# and the framework, this reader needs the estimate and its assumptions.
#
# The order of the page is the argument: the diagram first, because it decides
# what is adjusted for; then whether matching produced comparable groups; then
# the estimate; then the reading. Presenting the number before the design is
# how an analysis becomes a claim nobody can check.

suppressPackageStartupMessages({
  library(shiny); library(bslib); library(DiagrammeR)
})

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d)
    d <- dirname(d)
  for (f in c("fetch_common.R", "config.R", "causalytics_theme.R", "contract.R",
              "readiness.R"))
    source(file.path(d, "R", f))
  for (f in c("passport.R", "ledger.R", "intake.R"))
    source(file.path(d, "instrument", "R", f))
  for (f in c("dag.R", "dataset.R", "causal.R", "interpret.R"))
    source(file.path(d, "analytics", "R", f))
})


# What this installation has; printed now, shown as a banner and a Status
# page. See R/readiness.R.
READY <- kb_readiness()
readiness_report(READY, "analytics")

fmt_ci <- function(e, lo, hi) sprintf("%+.1f h  [%.1f, %.1f]", e, lo, hi)

# Four pages, not one scroll. Beyond legibility this is a load-time
# decision: Shiny suspends outputs on hidden tabs, so the interpretation —
# a live model call measured at 7.75 s — does not run until someone opens
# the page that shows it. The first screen is the result, and it arrives in
# about a second.
page_head <- function(title, blurb)
  div(class = "mb-3",
      div(class = "cau-display", style = "font-size:24px;margin-bottom:.25rem;", title),
      div(style = paste0("color:", CAU$ink_soft, ";font-size:13.5px;max-width:78ch;"), blurb))

ui <- page_navbar(
  title = div(class = "cau-brand", "Causalytics"),
  theme = cau_theme(), header = cau_head("Outcome Analytics"),
  sidebar = sidebar(width = 300, bg = CAU$paper,
    eyebrow(pulse = TRUE, "Outcome analytics"),
    div(class = "cau-display", style = "font-size:17px;margin:.5rem 0 .3rem;",
        "Does the framework assistant change grievance timeliness?"),
    hr(style = paste0("border-color:", CAU$line, ";opacity:1;")),
    uiOutput("controls"),
    div(class = "mt-3", uiOutput("provenance"))),

  nav_panel("Result",
    uiOutput("readiness_banner"),
    page_head("What the effect is, and what it is worth",
              paste("The naive comparison is shown beside the adjusted ones because on",
                    "this problem they disagree: assistance is sought on harder cases,",
                    "so raw means say it makes things worse.")),
    uiOutput("headline"), div(class = "mt-4", uiOutput("roi_panel"))),

  nav_panel("Design",
    page_head("What was committed before deployment",
              paste("The measurement contract fixes the outcome, the diagram, the fields",
                    "the instrument must capture and the ROI formula in advance. The",
                    "adjustment set is derived from the diagram, never chosen by hand.")),
    uiOutput("contract_panel"), div(class = "mt-4", uiOutput("dag_panel"))),

  nav_panel("Diagnostics",
    page_head("Whether the comparison is admissible",
              paste("Overlap decides whether a like-for-like comparison exists at all;",
                    "balance decides whether matching achieved one. The contract sets",
                    "thresholds for both and withholds the estimate when they are missed.")),
    uiOutput("overlap_panel"), div(class = "mt-4", uiOutput("balance_panel"))),

  nav_panel("Reading",
    page_head("The estimates in plain language",
              paste("Generated on request. The interpreter states the effect — unlike the",
                    "instrument's assistant, which may not — because a design was chosen",
                    "and an estimator run. It may not invent a figure or omit an interval.")),
    uiOutput("interpretation")),

  nav_panel("Status",
    page_head("What this installation has",
              paste("Each component the analytics can use, whether it is built, and the",
                    "command that builds it. Nothing here is required to start the app.")),
    uiOutput("status_page"))
)

server <- function(input, output, session) {
  ready_now <- reactiveVal(READY)
  observeEvent(input$readiness_recheck, ready_now(kb_readiness()))
  output$readiness_banner <- renderUI(readiness_banner(ready_now(), "analytics"))
  output$status_page <- renderUI(readiness_panel(ready_now(), "analytics"))

  res <- reactiveVal(NULL)
  # The reading is cached against the estimate it describes, so switching
  # pages does not re-bill a model call for an answer already given.
  reading <- reactiveVal(NULL); reading_key <- reactiveVal("")

  observeEvent(input$run, {
    df <- if (identical(input$source, "ledger")) case_outcomes() else
      simulate_from_cohort(n = input$n %||% 900, true_effect = input$effect %||% -9)
    truth <- if (identical(input$source, "ledger")) NA_real_ else (input$effect %||% -9)
    reading(NULL); reading_key("")     # a new estimate invalidates the old reading
    # An empty ledger is a state of the installation, not an analysis error.
    if (identical(input$source, "ledger") && (is.null(df) || !nrow(df))) {
      res(list(error = paste("The decision ledger has no cases yet, so there is nothing to",
                             "analyse. Work cases in the instrument, or seed a demonstration",
                             "history with: Rscript instrument/scripts/seed_history.R")))
      return()
    }
    res(tryCatch(run_analysis(df, true_effect = truth),
                 error = function(e) list(error = conditionMessage(e))))
    # ignoreNULL = FALSE is required, not stylistic: the Estimate button is
    # created inside renderUI, so input$run is NULL when the server starts
    # and the default (ignoreNULL = TRUE) means the page loads with every
    # panel blank until someone clicks. The first view should already show
    # an analysis.
  }, ignoreInit = FALSE, ignoreNULL = FALSE)

  # Provenance is deterministic, never delegated to the model. The
  # interpreter is instructed to lead with "simulated" and did not in
  # testing — it mentioned it last, which is exactly the sentence someone
  # screenshots away. So the banner is rendered by the app, above the
  # numbers, and cannot be omitted.
  output$provenance <- renderUI({
    r <- res(); if (is.null(r) || !is.null(r$error) || isTRUE(r$blocked)) return(NULL)
    if (isTRUE(r$frame$simulated))
      div(class = "cau-strip p-2 mt-3", style = "font-size:13px;",
          strong("SIMULATED DATA. "),
          "The instrument is pre-operational, so grievances are generated against a known ",
          "true effect of ", strong(sprintf("%+.1f hours", r$true_effect)), ". ",
          # Which cohort supplied the members is stated, never assumed: the
          # parametric fallback's distributions are invented, and a reader
          # must not take them for Synthea's.
          if (identical(r$frame$cohort_source, "parametric")) tagList(
            "Member covariates come from a ", strong("built-in parametric cohort"),
            " (", r$frame$cohort_members, " invented members) because the Synthea ",
            "cohort is not built on this installation. ")
          else if (identical(r$frame$cohort_source, "synthea")) tagList(
            "Member covariates come from ", strong(paste(r$frame$cohort_members, "Synthea patients")),
            " (MITRE, no PHI) — condition burden, urgent diagnoses and social ",
            "barriers are real distributions, not invented ones. ")
          else NULL,
          "These are not operational findings.")
    else div(class = "cau-panel p-2 mt-3", style = "font-size:13px;",
          strong("LEDGER DATA. "), r$frame$cases, " cases from the decision ledger.")
  })

  output$controls <- renderUI({
    div(class = "cau-panel p-3",
        eyebrow("Data"),
        radioButtons("source", NULL, inline = FALSE,
          choices = c("Synthea member cohort" = "sim", "Instrument ledger" = "ledger"),
          selected = input$source %||% "sim"),
        conditionalPanel("input.source == 'sim'",
          sliderInput("n", "Cases", 200, 3000, value = input$n %||% 900, step = 100),
          sliderInput("effect", "True effect (hours)", -30, 10,
                      value = input$effect %||% -9, step = 1)),
        actionButton("run", "Estimate", class = "btn-primary w-100"))
  })

  output$headline <- renderUI({
    r <- res()
    if (is.null(r)) return(div(class = "cau-panel p-3", "Choose a source and estimate."))
    if (!is.null(r$error)) return(div(class = "cau-strip p-3", r$error))
    if (isTRUE(r$blocked)) return(div(class = "cau-strip p-3",
      strong("No estimate. "), r$readiness$message,
      div(style = "font-size:12.5px;margin-top:.5rem;",
          "The contract declines rather than producing a number with a caveat. ",
          "An adjustment set missing a confounder does not estimate a smaller ",
          "effect — it estimates a different quantity.")))
    p <- r$psm; d <- r$did
    div(class = "row g-2",
      div(class = "col-3", div(class = "cau-panel p-3",
          div(class = "stat-label", "Naive difference"),
          div(class = "stat", style = paste0("color:", CAU$signal, ";"),
              sprintf("%+.1f", p$naive)),
          div(style = paste0("font-size:11.5px;color:", CAU$ink_soft, ";"),
              "hours — confounded by which cases get help"))),
      div(class = "col-3", div(class = "cau-panel p-3",
          div(class = "stat-label", "Matched (PSM)"),
          div(class = "stat", style = paste0("color:", CAU$blue, ";"),
              sprintf("%+.1f", p$estimate)),
          div(style = paste0("font-size:11.5px;color:", CAU$ink_soft, ";"),
              sprintf("95%% CI [%.1f, %.1f] · p=%.3f", p$ci[1], p$ci[2], p$p)))),
      div(class = "col-3", div(class = "cau-panel p-3",
          div(class = "stat-label", "Weighted (IPTW)"),
          div(class = "stat", style = paste0("color:", CAU$blue, ";"),
              if (is.null(r$iptw)) "—" else sprintf("%+.1f", r$iptw$estimate)),
          div(style = paste0("font-size:11.5px;color:", CAU$ink_soft, ";"),
              if (is.null(r$iptw)) "unavailable"
              else sprintf("95%% CI [%.1f, %.1f] · all cases kept",
                           r$iptw$ci[1], r$iptw$ci[2])))),
      div(class = "col-3", div(class = "cau-panel p-3",
          div(class = "stat-label", "Diff-in-diff"),
          div(class = "stat", style = paste0("color:", CAU$blue, ";"),
              if (is.null(d)) "—" else sprintf("%+.1f", d$estimate)),
          div(style = paste0("font-size:11.5px;color:", CAU$ink_soft, ";"),
              if (is.null(d)) "not identified — no operator panel"
              else sprintf("95%% CI [%.1f, %.1f] · %d operators · intent-to-treat",
                           d$ci[1], d$ci[2], d$clusters)))),
      if (!is.null(d) && !is.null(p) && sign(d$estimate) != sign(p$estimate))
        div(class = "col-12", div(style = paste0("font-size:12.5px;color:", CAU$ink_soft, ";"),
          "The difference-in-differences answers a different question: what offering the ",
          "assistant does, across every case an adopter handles, most of which did not use it. ",
          "A smaller or null figure beside a clearly negative matched estimate is the ",
          "expected pattern rather than a contradiction.")),
      if (!is.na(r$recovered)) div(class = "col-12 mt-1",
        div(style = paste0("font-size:12.5px;color:", CAU$ink_soft, ";"),
            if (isTRUE(r$recovered))
              paste0("The true effect (", sprintf("%+.1f", r$true_effect),
                     " h) lies inside the matched interval — the estimator recovered it, ",
                     "while the naive comparison had the sign backwards.")
            else paste0("The true effect (", sprintf("%+.1f", r$true_effect),
                     " h) lies OUTSIDE the matched interval. Worth investigating before ",
                     "trusting this specification."))))
  })

  output$contract_panel <- renderUI({
    r <- res(); if (is.null(r)) return(NULL)
    ct <- r$contract; if (is.null(ct)) return(NULL)
    rd <- r$readiness
    div(class = "cau-panel p-3",
      div(class = "d-flex justify-content-between align-items-start",
          div(eyebrow(pulse = TRUE, "Measurement contract"),
              div(class = "cau-display", style = "font-size:19px;margin:.4rem 0 .2rem;",
                  ct$intervention$name),
              div(style = paste0("font-size:12.5px;color:", CAU$ink_soft, ";"),
                  "v", ct$contract$version, " \u00b7 ", ct$contract$status,
                  " \u00b7 written ", ct$contract$written)),
          if (!is.null(rd)) cau_badge(if (isTRUE(rd$ready)) "satisfiable" else "not satisfiable",
                                      if (isTRUE(rd$ready)) "done" else "warn")),
      div(style = paste0("font-size:13px;color:", CAU$ink_soft, ";max-width:80ch;margin-top:.4rem;"),
          "Declared before deployment: the outcome, the diagram, the fields the instrument ",
          "must capture, the rollout design, the estimators and the ROI formula. ",
          "Fixing them in advance is what makes the evaluation able to fail."),
      if (!is.null(rd)) div(class = if (isTRUE(rd$ready)) "mt-2" else "cau-strip p-2 mt-2",
          style = "font-size:13px;", rd$message),
      div(class = "row mt-3",
        div(class = "col-6",
          tags$table(
            tags$tr(tags$th("Required at intake"), tags$th("Source"), tags$th("")),
            apply(contract_fields(ct), 1, function(f)
              tags$tr(tags$td(tags$code(f[["name"]])),
                      tags$td(style = "font-size:12px;", substr(f[["source"]], 1, 40)),
                      tags$td(cau_badge(if (f[["measurable"]] == "TRUE") "recorded" else "no connector",
                                        if (f[["measurable"]] == "TRUE") "done" else "warn")))))),
        div(class = "col-6",
          tags$table(
            tags$tr(tags$th("Estimator"), tags$th("Assumption")),
            lapply(ct$estimators, function(e)
              tags$tr(tags$td(tags$code(e$name)),
                      tags$td(style = "font-size:12px;", substr(e$assumption, 1, 70))))),
          div(style = paste0("font-size:12px;color:", CAU$ink_soft, ";margin-top:.5rem;"),
              strong("Rollout: "), ct$rollout$design, " \u00b7 minimum ",
              ct$rollout$minimum_cases, " cases, ", ct$rollout$minimum_operators,
              " operators"))))
  })

  output$roi_panel <- renderUI({
    r <- res(); if (is.null(r) || isTRUE(r$blocked) || is.null(r$roi)) return(NULL)
    roi <- r$roi; i <- roi$inputs
    money <- function(x) paste0(if (x < 0) "-$" else "$",
                                format(round(abs(x)), big.mark = ","))
    div(class = "cau-panel p-3",
      eyebrow("Return"),
      div(class = "cau-display", style = "font-size:19px;margin:.4rem 0 .3rem;",
          "What the effect is worth, as an interval"),
      div(class = "row g-2",
        div(class = "col-4", div(class = "cau-panel p-3",
            div(class = "stat-label", "Net annual benefit"),
            div(class = "stat", style = paste0("color:",
                if (roi$crosses_zero) CAU$strip_fg else CAU$blue, ";font-size:1.4rem;"),
                money(roi$net_annual_benefit[1]), " to ", money(roi$net_annual_benefit[2])))),
        div(class = "col-4", div(class = "cau-panel p-3",
            div(class = "stat-label", "Hours saved per case"),
            div(class = "stat", style = "font-size:1.4rem;",
                sprintf("%.1f to %.1f", roi$hours_saved[1], roi$hours_saved[2])))),
        div(class = "col-4", div(class = "cau-panel p-3",
            div(class = "stat-label", "Break-even"),
            div(class = "stat", style = "font-size:1.4rem;",
                sprintf("%.2f h", roi$break_even_hours_per_case)),
            div(style = paste0("font-size:11.5px;color:", CAU$ink_soft, ";"),
                "saved per case to cover the licence")))),
      if (roi$crosses_zero) div(class = "cau-strip p-2 mt-2", style = "font-size:13px;",
          strong("The return is not yet distinguishable from nothing. "),
          "The effect interval crosses zero, so the benefit interval crosses the annual cost. ",
          "A single figure quoted from the midpoint would be a promise the data does not support."),
      div(style = paste0("font-size:12px;color:", CAU$ink_soft, ";margin-top:.6rem;"),
          tags$code(roi$formula)),
      div(style = paste0("font-size:12px;color:", CAU$ink_soft, ";margin-top:.3rem;"),
          "Buyer-supplied inputs: ", i$cases_per_year, " cases/year at $",
          i$loaded_hourly_cost, "/hour loaded; $", format(i$annual_cost, big.mark = ","),
          " annual cost. Effect size comes from the estimator, not from these."))
  })

  output$dag_panel <- renderUI({
    r <- res(); if (is.null(r) || !is.null(r$error) || isTRUE(r$blocked)) return(NULL)
    s <- r$dag
    div(class = "cau-panel p-3",
      eyebrow(pulse = TRUE, "Identification"),
      div(class = "cau-display", style = "font-size:19px;margin:.4rem 0 .2rem;",
          "What is adjusted for, and why"),
      div(style = paste0("font-size:13px;color:", CAU$ink_soft, ";max-width:78ch;"),
          "The adjustment set is derived from this diagram by the backdoor criterion, ",
          "not chosen by hand. Changing what is controlled for means changing a claim ",
          "about the operation."),
      div(class = "row mt-2",
        div(class = "col-7", DiagrammeR::grVizOutput("dag_plot", height = "300px")),
        div(class = "col-5",
          tags$table(
            tags$tr(tags$th("Adjusted for")),
            tags$tr(tags$td(paste(s$adjust, collapse = ", ")))),
          tags$table(class = "mt-2",
            tags$tr(tags$th("Backdoor paths closed")),
            lapply(s$backdoor_paths, function(p) tags$tr(tags$td(tags$code(p))))),
          div(class = "cau-strip p-2 mt-2", style = "font-size:12px;",
              strong("Deliberately excluded: "), paste(s$excluded_mediators, collapse = ", "),
              " — ", s$excluded_reason))))
  })

  output$dag_plot <- DiagrammeR::renderGrViz({
    r <- res(); if (is.null(r) || !is.null(r$error) || isTRUE(r$blocked)) return(NULL)
    roles <- dag_roles(); e <- grievance_dag()
    col <- c(exposure = CAU$blue, outcome = CAU$ink,
             `confounder (adjusted)` = "#8fa3c9",
             `downstream (not adjusted)` = CAU$strip_bg, other = "#cccccc")
    nodes <- paste(sprintf(
      '"%s" [style=filled, fillcolor="%s", fontcolor="%s", shape=box, fontsize=11]',
      roles$node, col[roles$role],
      ifelse(roles$role %in% c("exposure", "outcome"), "white", CAU$ink)), collapse = "\n")
    edges <- paste(sprintf('"%s" -> "%s"', e$from, e$to), collapse = "\n")
    DiagrammeR::grViz(sprintf("digraph { rankdir=LR; bgcolor=\"%s\";
      node [fontname=Helvetica]; edge [color=\"%s\"];\n%s\n%s }",
      CAU$paper, CAU$ink_soft, nodes, edges))
  })

  output$overlap_panel <- renderUI({
    r <- res(); if (is.null(r) || !is.null(r$error) || isTRUE(r$blocked) || is.null(r$overlap)) return(NULL)
    o <- r$overlap
    div(class = if (isTRUE(o$ok)) "cau-panel p-3" else "cau-strip p-3",
      eyebrow("Overlap"),
      div(class = "mt-1", style = "font-size:13.5px;",
          strong(if (isTRUE(o$ok)) "Comparable groups exist. "
                 else "OVERLAP PROBLEM. "),
          o$message),
      div(style = paste0("font-size:12.5px;color:", CAU$ink_soft, ";margin-top:.4rem;max-width:80ch;"),
          if (isTRUE(o$ok))
            "Every assisted case has unassisted cases with a similar chance of being assisted, so a like-for-like comparison is possible."
          else
            "Assisted cases sit where almost no unassisted case does. No adjustment method can repair that — a number produced here would describe the shape of the sample, not the effect of the assistant."))
  })

  output$balance_panel <- renderUI({
    r <- res(); if (is.null(r) || !is.null(r$error) || isTRUE(r$blocked)) return(NULL)
    p <- r$psm
    div(class = "cau-panel p-3",
      eyebrow("Comparability after matching"),
      div(style = paste0("font-size:13px;color:", CAU$ink_soft, ";max-width:78ch;margin:.3rem 0 .5rem;"),
          "Standardised mean difference per covariate. Below 0.1 is the usual bar; ",
          "above it, the groups still differ on something the estimate then attributes ",
          "to the assistant."),
      tags$table(
        tags$tr(tags$th("Covariate"), tags$th("Std. mean diff (matched)"), tags$th("")),
        apply(p$balance, 1, function(row) {
          v <- as.numeric(row[["std_diff_matched"]])
          tags$tr(tags$td(row[["covariate"]]),
                  tags$td(sprintf("%.3f", v)),
                  tags$td(span(style = paste0("color:", if (abs(v) < 0.1) CAU$blue else CAU$signal,
                                              ";font-family:", CAU$mono, ";font-size:11px;"),
                               if (abs(v) < 0.1) "OK" else "IMBALANCED")))
        })),
      div(style = paste0("font-size:12px;color:", CAU$ink_soft, ";margin-top:.5rem;"),
          p$n_matched, " matched rows; ", p$n_unmatched_treated,
          " assisted cases had no acceptable match within the caliper and were dropped."))
  })

  observeEvent(input$read_go, {
    r <- res(); if (is.null(r) || isTRUE(r$blocked)) return()
    key <- paste(round(r$psm$estimate, 4), round(r$psm$ci[1], 4), r$frame$cases)
    if (identical(key, reading_key()) && !is.null(reading())) return()
    reading(interpret_results(r)); reading_key(key)
  })

  output$interpretation <- renderUI({
    r <- res(); if (is.null(r) || !is.null(r$error) || isTRUE(r$blocked)) return(NULL)
    i <- reading()
    if (is.null(i) && !ready(ready_now(), "llm")) return(
      readiness_notice(ready_now(), "llm",
        "The Reading page sends the estimates (never case data) to a language model for a plain-language summary. No API key is configured, so it is unavailable. Every estimate on the other pages is computed locally and is unaffected."))
    if (is.null(i)) return(div(class = "cau-panel p-3",
      div(style = paste0("color:", CAU$ink_soft, ";font-size:13.5px;margin-bottom:.7rem;"),
          "A live model call takes several seconds, so it runs when you ask for it ",
          "rather than on every page load."),
      actionButton("read_go", "Interpret these estimates", class = "btn-primary")))
    div(class = "cau-panel p-3",
      div(class = "d-flex justify-content-between align-items-center",
          eyebrow("Reading"),
          span(style = paste0("font:650 .55rem ", CAU$mono, ";letter-spacing:.05em;",
                              "background:", CAU$ink, ";color:#fff;padding:3px 7px;border-radius:2px;"),
               "MACHINE · INTERPRETS ESTIMATES ONLY")),
      div(class = "mt-2", style = "font-size:14.5px;line-height:1.6;white-space:pre-wrap;",
          i$answer %||% "(interpreter unavailable — the estimates stand on their own)"),
      div(class = "mt-3", actionButton("read_go", "Regenerate", class = "btn-primary")))
  })
}

shinyApp(ui, server)
