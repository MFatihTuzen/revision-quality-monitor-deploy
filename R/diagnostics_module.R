# M5.5a: selected-series diagnostics, with no automatic advanced computation.
diagnostics_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class="rqm-overview rqm-diagnostics",
    shiny::tags$style(shiny::HTML("
      .rqm-diagnostics .rqm-diag-controls {display:flex;flex-wrap:wrap;gap:20px;align-items:flex-end}
      .rqm-diagnostics .rqm-diag-controls .form-group {margin-bottom:0}
      .rqm-diagnostics .rqm-diag-picker {flex:1 1 260px;min-width:0}
      .rqm-diagnostics .rqm-diag-measure {flex:1 1 240px;min-width:0}
      .rqm-diagnostics .rqm-diag-actions {padding-bottom:1px}
      .rqm-diagnostics .rqm-diag-actions .btn {background:#226b9c;border-color:#226b9c;border-radius:8px;font-weight:700;padding:9px 20px}
      .rqm-diagnostics .rqm-diag-actions .btn:disabled {opacity:.55}
      .rqm-diagnostics .rqm-diag-context {margin-top:18px}
      .rqm-diagnostics .rqm-diag-context .rqm-context-grid {grid-template-columns:repeat(3,minmax(0,1fr))}
      .rqm-diagnostics .rqm-diag-status {font-weight:600;color:#385b76}
      .rqm-summary-overall {background:#f3f7fa;border-left:3px solid #477fb0;padding:14px 18px;margin:12px 0 20px;border-radius:6px}
      .rqm-summary-metrics {display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:12px;margin-bottom:18px}
      @media(max-width:767px){.rqm-summary-metrics {grid-template-columns:1fr}}
      .rqm-summary-overall p {margin:7px 0 0;line-height:1.6}
      .rqm-summary-review {padding-left:22px;line-height:1.6}
      .rqm-summary-review li {margin:6px 0}
      .rqm-diagnostics .rqm-finding-row {padding:10px 0;border-bottom:1px solid #e1e8f0}
      .rqm-diagnostics .rqm-finding-row strong {color:#245c87}
      .rqm-diagnostics .rqm-finding-row p {margin:5px 0;line-height:1.55}
      .rqm-diagnostics .rqm-diag-share-bar {display:flex;height:12px;border-radius:6px;overflow:hidden;margin:16px 0}
      .rqm-diagnostics .rqm-diag-share-label {font-size:13px;color:#43566d}
      .rqm-diagnostics .rqm-diag-context {padding:16px 20px}
      .rqm-diagnostics .rqm-diag-sticky {position:sticky;top:52px;z-index:1020;background:#f8fafc; padding:4px 0; margin-bottom:12px}
      .rqm-diagnostics .rqm-diag-sticky > .rqm-section {margin-bottom:0;padding:12px 18px;box-shadow:0 3px 14px rgba(22,43,68,.06)}
      .rqm-diagnostics .rqm-diag-help {margin:10px 0 18px;font-size:13px;color:#43566d;border:1px solid #dce7f1;border-radius:10px;background:#f7fafc}
      .rqm-diagnostics .rqm-diag-help > summary {padding:11px 14px;color:#245c87;font-weight:650}
      .rqm-info-symbol {display:inline-flex;align-items:center;justify-content:center;width:22px;height:22px;flex:0 0 22px;border-radius:50%;background:#e0edf7;color:#245c87;font-family:Georgia,serif;font-weight:700;font-size:15px}
      .rqm-diagnostics .rqm-diag-help-body {padding:4px 18px 14px;border-top:1px solid #dce7f1;line-height:1.65}
      .rqm-diagnostics .rqm-diag-help-body p {margin:10px 0}
      .rqm-diag-formula {overflow-x:auto; padding:8px 12px; margin:10px 0; background:#ffffff; border:1px solid #e1e8f0; border-radius:7px; color:#243d55; font-size:15px}
      .rqm-diagnostics .rqm-diag-help-body a {text-decoration:underline;text-underline-offset:2px}
      .rqm-diagnostics .rqm-glossary > summary {padding:10px 12px;background:#f5f8fb;border:1px solid #e1e8f0}
      .rqm-diagnostics .rqm-glossary[open] > summary {margin-bottom:12px}
      @media(max-width:767px){.rqm-diagnostics .rqm-diag-sticky {position:static}}
      @media(max-width:767px){.rqm-diagnostics .rqm-diag-context .rqm-context-grid {grid-template-columns:1fr}}
    ")),
    shiny::div(class="rqm-eyebrow","Selected-series assessment"),
    shiny::h2(class="rqm-page-title","Statistical Diagnostics"),
    shiny::p(class="rqm-lead","Examine revision behaviour beyond the operational monitoring indicators."),
    shiny::uiOutput(ns("controls"),class="rqm-diag-sticky"),
    shiny::uiOutput(ns("context")),
    shiny::uiOutput(ns("results")))
}

# Replace a repeated series/measure result rather than append duplicates.
diagnostic_cache_put <- function(cache, value) {
  keep <- vapply(cache,function(x) !(identical(x$series_id,value$series_id) &&
    identical(x$measure,value$measure)),logical(1))
  c(cache[keep],list(value))
}

diagnostics_server <- function(id, active, handoff = NULL, cache = NULL) {
  shiny::moduleServer(id,function(input,output,session) {
    ns <- session$ns
    result <- shiny::reactiveVal(NULL)
    run_error <- shiny::reactiveVal(FALSE)
    # Include structurally common series even when no finite comparison exists.
    ids <- shiny::reactive({
      a <- active()
      if(is.null(a)||!identical(a$status,"ready")) return(character())
      sort(unique(a$comparison$series_id[a$comparison$period_match=="both"]))
    })
    pending_series <- shiny::reactiveVal(NULL)
    shiny::observeEvent(active(), {
      pending_series(NULL)
      if (!is.null(cache)) cache(list())
    }, ignoreNULL=FALSE, priority=200)
    if(!is.null(handoff)) shiny::observeEvent(handoff(), {
      target <- handoff()
      if(length(target)!=1L || is.na(target) || !target %in% ids()) return()
      result(NULL); run_error(FALSE)
      # Same-series handoff needs no browser acknowledgement event.
      pending_series(if(identical(input$series,target)) NULL else target)
      shiny::updateSelectizeInput(session,"series",selected=target)
    },ignoreNULL=TRUE,priority=150)
    shiny::observeEvent(input$series, {
      if(identical(input$series,pending_series())) pending_series(NULL)
    },ignoreNULL=TRUE,priority=120)
    selection <- shiny::reactive({
      x <- pending_series()
      if(is.null(x)) x <- input$series
      if(length(x)!=1L||is.na(x)||!x %in% ids()) return(NULL)
      x
    })
    measure <- shiny::reactive({
      x <- input$measure
      if(length(x)!=1L||is.na(x)||!x %in% c("level","short","annual")) return(NULL)
      x
    })
    frequency <- shiny::reactive({
      a <- active(); x <- selection()
      if(is.null(a)||is.null(x)) return(NULL)
      f <- unique(a$comparison$frequency[a$comparison$series_id==x])
      if(length(f)!=1L) return(NULL)
      f
    })
    output$controls <- shiny::renderUI({
      available <- ids()
      if(!length(available)) return(shiny::div(class="rqm-empty",
        "No active common series. Upload both exports and run the analysis first."))
      selected <- pending_series()
      if(is.null(selected)) selected <- shiny::isolate(input$series)
      if(length(selected)!=1L||!selected %in% available) selected <- available[1L]
      shiny::div(class="rqm-section",
        shiny::div(class="rqm-diag-controls",
          shiny::div(class="rqm-diag-picker",shiny::selectizeInput(ns("series"),
            "Find a series by ID",choices=available,selected=selected,width="100%")),
          shiny::div(class="rqm-diag-measure",shiny::uiOutput(ns("measure_control"))),
          shiny::div(class="rqm-diag-actions",shiny::actionButton(ns("run"),
            "Run Diagnostics",class="btn-primary",icon=shiny::icon("play")))),
        shiny::p(class="rqm-muted",style="margin-top:12px;margin-bottom:0",
          "Advanced diagnostics run only on request for the selected series and measure."))
    })
    output$measure_control <- shiny::renderUI({
      f <- frequency()
      if(is.null(f)) return(NULL)
      chosen <- shiny::isolate(input$measure)
      if(length(chosen)!=1L||!chosen %in% c("level","short","annual")) chosen <- "level"
      shiny::selectInput(ns("measure"),"Diagnostic measure",
        choices=stats::setNames(c("level","short","annual"),
          c("Level",if(f==12L) "Monthly growth (M/M)" else "Quarterly growth (Q/Q)",
            "Annual growth (Y/Y)")),selected=chosen,width="100%")
    })
    sample <- shiny::reactive({
      a <- active(); x <- selection(); m <- measure()
      if(is.null(a)||is.null(x)||is.null(m)) return(NULL)
      tryCatch(prepare_diagnostic_sample(a,x,m),error=function(e) NULL)
    })
    # High-priority invalidation prevents reuse after any context change.
    shiny::observeEvent(list(active(),selection(),measure()),{
      result(NULL); run_error(FALSE)
    },ignoreNULL=FALSE,priority=100)
    shiny::observeEvent(input$run,{
      # A zero-valued action input is initialization, not a user request.
      if (length(input$run) != 1L || !is.numeric(input$run) ||
          !is.finite(input$run) || input$run <= 0) return()
      if(!is.null(pending_series()) && !identical(input$series,pending_series())) return()
      a <- active(); x <- selection(); m <- measure()
      result(NULL); run_error(FALSE)
      if(is.null(a)||is.null(x)||is.null(m)||is.null(sample())) return()
      value <- shiny::withProgress(message="Running selected-series diagnostics",
        detail="Computing established revision diagnostics…",value=NULL,
        tryCatch(run_series_diagnostics(a,x,m),error=function(e) NULL))
      if(is.null(value)) run_error(TRUE) else {
        result(value)
        if (!is.null(cache)) cache(diagnostic_cache_put(cache(),value))
      }
    },ignoreInit=TRUE)
    current_result <- shiny::reactive({
      r <- result()
      if(is.null(active())||is.null(r)||!identical(r$series_id,selection())||
         !identical(r$measure,measure())) return(NULL)
      r
    })
    output$context <- shiny::renderUI({
      a <- active(); s <- sample()
      if(is.null(a)||is.null(s)) return(NULL)
      entry <- function(label,value) shiny::div(
        shiny::span(class="rqm-context-label",label),
        shiny::div(class="rqm-context-value",value))
      shiny::div(class="rqm-section rqm-diag-context",
        shiny::h3("Diagnostic context"),
        shiny::div(class="rqm-context-grid",
          entry("Previous export",a$provenance$previous_filename),
          entry("Current export",a$provenance$current_filename),
          entry("Component / frequency",paste(csv_component_display(a$provenance),
            if(s$frequency==12L) "Monthly" else "Quarterly",sep=" · ")),
          entry("Eligible sample",if(s$n) paste(s$start,"to",s$end) else "No eligible sample"),
          entry("Eligible observations",paste(s$n,"of",s$n_common,"common rows")),
          entry("Internal missing periods",s$internal_missing)),
        shiny::p(class="rqm-muted",style="margin-top:14px",
          "Diagnostics use full common finite history, independently of the operational monitoring window. Growth revisions are in percentage points; level revisions use source units."),
        if(s$n && !s$contiguous) shiny::div(class="rqm-note",
          "Internal calendar gaps: methods are unavailable under the current contiguous-sample policy. No missing periods are filled."),
        if(s$negative_denominator) shiny::div(class="rqm-note",
          "Negative growth denominators are present; regression diagnostics may be unsuitable."),
        if(identical(a$provenance$csv_component_hint_status,"conflicting_filename_hints"))
          shiny::div(class="rqm-note","CSV filename component hints disagree. Confirm the inputs refer to the same component before interpreting results."))
    })
    method_labels <- c(descriptive_statistics="Revision distribution",bias="Systematic bias",
      theil="Theil U1",theil2="Theil U2",efficiencyModel1="Efficiency Model 1",
      bg="Breusch–Godfrey",adf_previous="ADF — Previous",adf_current="ADF — Current")
    status_labels <- c(executed="Computed",executed_with_warnings="Computed with warnings",
      executed_with_nonfinite_fields="Computed with unavailable fields",no_sample="No eligible sample",
      internal_gaps="Internal calendar gaps",insufficient_sample="Insufficient observations",
      degenerate_sample="Degenerate sample",unsuitable_growth="Unsuitable growth",
      invalid_benchmark="Invalid benchmark",invalid_denominator="Invalid denominator",
      package_unavailable="Supporting package unavailable",failed="Calculation unavailable")
    output$distribution_plot <- plotly::renderPlotly({
      r <- current_result()
      shiny::req(!is.null(r),diag_available(r$results$descriptive_statistics))
      diag_distribution_plotly(r)
    })
    output$efficiency_plot <- plotly::renderPlotly({
      r <- current_result()
      shiny::req(!is.null(r),identical(r$measure,"short"),
        diag_available(r$results$efficiencyModel1))
      diag_efficiency_plotly(r)
    })
    output$results <- shiny::renderUI({
      if(is.null(active())||is.null(selection())||is.null(measure())) return(NULL)
      r <- current_result()
      if(is.null(r)) return(shiny::div(class="rqm-section",
        shiny::h3(if(run_error()) "Diagnostics unavailable" else "Ready to run"),
        shiny::p(class="rqm-muted",if(run_error())
          "The diagnostic request could not be completed. Review the selected sample and try again."
          else paste("Click Run Diagnostics to compute:",
            paste(unname(method_labels[diagnostic_methods(measure())]),collapse=", ")))))
      rows <- lapply(r$results,function(x) shiny::tags$tr(
        shiny::tags$td(unname(method_labels[x$method])),
        shiny::tags$td(class="rqm-diag-status",unname(status_labels[x$status])),
        shiny::tags$td(if(x$status=="failed") "Calculation could not be completed." else x$reason),
        shiny::tags$td(length(x$warnings))))
      shiny::withMathJax(shiny::tagList(diag_findings_panel(r),diag_distribution_panel(r,ns),diag_bias_panel(r),
        diag_theil_panel(r),diag_efficiency_panel(r,ns),
        diag_assumptions_panel(r),
      shiny::div(class="rqm-section",
        shiny::tags$details(class="rqm-glossary",
        shiny::tags$summary("Diagnostic execution summary"),
        shiny::p(class="rqm-muted",paste("Selected series:",r$series_id,"· Native R backend")),
        shiny::div(class="rqm-table-scroll",
          shiny::tags$table(class="table table-striped",
            shiny::tags$thead(shiny::tags$tr(lapply(c("Diagnostic","Status","Details","Warnings"),shiny::tags$th))),
            shiny::tags$tbody(rows))),
        shiny::p(class="rqm-note","Computed means the calculation returned a result, not that assumptions hold or revision quality is satisfactory.")))))
    })
    # Shared reactive result for later report integration; never global.
    current_result
  })
}
