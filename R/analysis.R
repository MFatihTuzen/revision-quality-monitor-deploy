# M2.2: single, session-local computation contract for the Shiny and Quarto layers.
# Reuses all existing revision definitions; does not run Java diagnostics on upload.
build_revision_analysis <- function(previous, current,
                                    window_mode = "Default", k = NULL) {
  validation <- validate_pair_contract(previous, current)
  output <- list(
    status = if (validation$ok) "ready" else "blocked",
    validation = validation[c("ok", "errors", "warnings", "summary")],
    provenance = list(
      previous_vintage = if (validation$ok) unique(previous$vintage_id) else NULL,
      current_vintage = if (validation$ok) unique(current$vintage_id) else NULL,
      comparison_group = if (validation$ok) unique(previous$comparison_group_id) else NULL,
      component = if (validation$ok) validation$summary$component else NA_character_,
      previous_assurance = if (validation$ok) unique(previous$component_assurance) else NULL,
      current_assurance = if (validation$ok) unique(current$component_assurance) else NULL,
      # No absolute upload paths or production data appear in display metadata.
      previous_filename = if (validation$ok) unique(basename(previous$source_file)) else NULL,
      current_filename = if (validation$ok) unique(basename(current$source_file)) else NULL
    ),
    previous = if (validation$ok) previous else NULL,
    current = if (validation$ok) current else NULL,
    comparison = if (validation$ok) validation$comparison else NULL,
    window = NULL,
    metrics = NULL,
    rankings = NULL,
    window_spec = list(mode = window_mode, k = k),
    diagnostics = NULL,
    diagnostics_status = "not_run"
  )
  if (!validation$ok) {
    class(output) <- c("revision_analysis", "list")
    return(output)
  }
  # Invalid window settings are blocking for the requested computation but do
  # not erase the successfully validated full-history comparison.
  window <- tryCatch(select_window(validation$comparison, mode = window_mode, k = k),
                     error = function(e) e)
  if (inherits(window, "error") || is.null(window) || !nrow(window)) {
    detail <- if (inherits(window, "error")) conditionMessage(window) else
      "No structurally common periods in the requested window"
    output$status <- "blocked"
    output$validation$ok <- FALSE
    output$validation$errors <- rbind(output$validation$errors,
      validation_message("invalid_window", detail))
    class(output) <- c("revision_analysis", "list")
    return(output)
  }
  metrics <- core_metrics(window)
  # The existing rank_metrics() may return NULL when no series is eligible.
  # Return an empty data.frame with metric columns instead of NULL in that case.
  rankings <- lapply(c("RMAR", "MAGR_short", "MAGR_annual"), function(metric) {
    ranked <- rank_metrics(metrics, metric)
    if (is.null(ranked)) return(metrics[FALSE, , drop = FALSE])
    ranked
  })
  names(rankings) <- c("RMAR", "MAGR_short", "MAGR_annual")
  output$window <- window
  output$metrics <- metrics
  output$rankings <- rankings
  class(output) <- c("revision_analysis", "list")
  output
}
