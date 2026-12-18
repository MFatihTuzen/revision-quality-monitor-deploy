# M6: presentation data only; no revision estimation or diagnostic execution.
# Source bootstrap, diagnostics_runner and diagnostics_findings before use.
build_report_data <- function(analysis, scope = c("portfolio", "series"),
                              audience = c("technical", "executive"),
                              series_id = NULL, diagnostics = NULL) {
  scope <- match.arg(scope)
  audience <- match.arg(audience)
  if (!inherits(analysis, "revision_analysis") ||
      !identical(analysis$status, "ready") || !isTRUE(analysis$validation$ok))
    stop("A ready, validated revision analysis is required.")
  ids <- explorer_series_ids(analysis)
  if (scope == "series" &&
      (length(series_id) != 1L || is.na(series_id) || !series_id %in% ids))
    stop("Select one available series.")
  if (scope == "portfolio" && (!is.null(series_id) || !is.null(diagnostics)))
    stop("Portfolio reports do not include selected-series diagnostics.")
  m <- analysis$metrics
  groups <- unique(m[c("frequency", "window_start", "window_end")])
  coverage <- do.call(rbind, lapply(seq_len(nrow(groups)), function(i) {
    g <- groups[i, , drop = FALSE]
    z <- m[m$frequency == g$frequency &
             m$window_start == g$window_start &
             m$window_end == g$window_end, , drop = FALSE]
    data.frame(g, series_n = nrow(z),
      level_complete_n = sum(z$n_level == z$requested_n),
      RMAR_rank_n = sum(z$RMAR_rank_eligible %in% TRUE),
      short_rank_n = sum(z$growth_rank_eligible_short %in% TRUE),
      annual_rank_n = sum(z$growth_rank_eligible_annual %in% TRUE))
  }))
  # Only explicit display metadata; never raw upload objects or server paths.
  keys <- c("previous_vintage", "current_vintage", "component",
    "previous_assurance", "current_assurance", "previous_filename",
    "current_filename", "input_profile", "csv_component_hint",
    "csv_component_hint_status", "frequency_selection", "previous_sheet",
    "current_sheet", "component_identification", "component_label",
    "csv_component_hint_previous", "csv_component_hint_current")
  provenance <- analysis$provenance[intersect(keys, names(analysis$provenance))]
  for (key in intersect(c("previous_filename", "current_filename"), names(provenance)))
    provenance[[key]] <- basename(gsub("\\\\", "/", provenance[[key]]))
  pkgs <- c("shiny", "DT", "plotly", "htmltools", "readxl", "lmtest", "urca",
            "knitr", "rmarkdown", "ggplot2")
  versions <- setNames(vapply(pkgs, function(p)
    tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_),
    character(1)), pkgs)
  result <- list(schema_version = "1.0", scope = scope, audience = audience,
    generated_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
    provenance = provenance, component_label = csv_component_display(provenance),
    window_spec = analysis$window_spec,
    validation = analysis$validation[c("summary", "warnings")],
    coverage = coverage, portfolio = NULL, series = NULL, diagnostics = NULL,
    diagnostics_status = "not_applicable", software = list(
      R = R.version.string, packages = versions))
  if (scope == "portfolio") {
    result$portfolio <- list(metrics = m, rankings = analysis$rankings)
  } else {
    result$series <- list(id = series_id,
      metrics = m[m$series_id == series_id, , drop = FALSE],
      indicators = explorer_indicator_data(analysis, series_id),
      transitions = explorer_transition_summary(analysis, series_id),
      levels = explorer_level_data(analysis, series_id),
      short_growth = explorer_growth_data(analysis, series_id, "short"),
      annual_growth = explorer_growth_data(analysis, series_id, "annual"),
      events = explorer_event_export(analysis, series_id))
    result$diagnostics_status <- "not_run"
    if (!is.null(diagnostics)) {
      if (!identical(diagnostics$series_id, series_id) ||
          !identical(diagnostics$provenance, analysis$provenance) ||
          !identical(diagnostics$backend, "native_R"))
        stop("Diagnostics do not match the selected analysis and series.")
      # Validate identity against the current sample, not just vintage labels.
      expected <- prepare_diagnostic_sample(analysis, series_id, diagnostics$measure)
      if (!identical(diagnostics$sample, expected))
        stop("Diagnostic sample no longer matches the active analysis.")
      # Keep numerical results and safe status metadata; do not pass raw data
      # frames or arbitrary error/warning messages from the backend to reports.
      sample <- expected[setdiff(names(expected),
        c("data", "previous", "current", "revision"))]
      methods <- lapply(diagnostics$results, function(x) {
        x$warning_count <- length(x$warnings)
        x$warnings <- NULL
        if (identical(x$status, "failed")) x$reason <- "Calculation unavailable."
        x
      })
      result$diagnostics <- list(measure = diagnostics$measure,
        sample = sample, results = methods, summary = diagnostic_summary(diagnostics),
        backend = diagnostics$backend, r_version = diagnostics$r_version)
      result$diagnostics_status <- "results_available"
    }
  }
  class(result) <- c("revision_report_data", "list")
  result
}

# Multi-measure projection preserves the existing single-result contract.
build_series_report_with_cache <- function(analysis, series_id, diagnostics = list()) {
  report <- build_report_data(analysis, "series", "technical", series_id=series_id)
  selected <- Filter(function(d) identical(d$series_id,series_id), diagnostics)
  measures <- vapply(selected,function(d) d$measure,character(1))
  if(anyDuplicated(measures) || !all(measures %in% c("level","short","annual")))
    stop("Invalid diagnostic measures.")
  report$diagnostic_sets <- setNames(lapply(selected,function(d)
    build_report_data(analysis,"series","technical",series_id=series_id,diagnostics=d)$diagnostics),measures)
  report$diagnostics_status <- if(length(selected)) "results_available" else "not_included"
  report
}
