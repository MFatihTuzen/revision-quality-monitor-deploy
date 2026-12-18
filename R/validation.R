# M2: machine-readable input/comparison validation without changing the engine.
# This file never guesses unknown CSV component identity or fills absent values.
validation_message <- function(code, message) {
  data.frame(code = code, message = message, stringsAsFactors = FALSE)
}

validate_pair_contract <- function(previous, current) {
  errors <- validation_message(character(), character())
  warnings <- validation_message(character(), character())
  append_error <- function(code, message) {
    errors <<- rbind(errors, validation_message(code, message))
  }
  append_warning <- function(code, message) {
    warnings <<- rbind(warnings, validation_message(code, message))
  }
  # Structural failure is blocking; don't let a partly parsed pair into the UI.
  for (role in c("Previous", "Current")) {
    x <- if (role == "Previous") previous else current
    problem <- tryCatch({ validate_vintage(x); NULL }, error = function(e) conditionMessage(e))
    if (!is.null(problem)) append_error("invalid_vintage",
      paste0(role, " vintage invalid: ", problem))
  }
  if (nrow(errors)) return(list(ok = FALSE, errors = errors, warnings = warnings,
                                 summary = NULL, comparison = NULL))
  p_ids <- unique(previous$series_id); c_ids <- unique(current$series_id)
  common <- intersect(p_ids, c_ids)
  p_only <- setdiff(p_ids, c_ids); c_only <- setdiff(c_ids, p_ids)
  if (length(p_only) || length(c_only))
    append_warning("unmatched_series", sprintf(
      "Unmatched series: %d Previous-only and %d Current-only.",
      length(p_only), length(c_only)))
  pc <- unique(na.omit(previous$component))
  cc <- unique(na.omit(current$component))
  if (length(pc) != 1L || length(cc) != 1L ||
      !identical(pc, cc) ||
      !identical(unique(previous$component_assurance),
                 unique(current$component_assurance))) {
    # Lack of label/provenance is not proof of a mismatch. A known conflict
    # is caught by construct_pair; an unknown label stays explicitly unverified.
    if (length(pc) == 1L && length(cc) == 1L && !identical(pc, cc))
      append_error("component_conflict", "Previous and Current components disagree.")
    else append_warning("component_unverified",
      "Component identity is not independently verified for both vintages.")
  }
  if (!length(pc) || !length(cc))
    if (!any(warnings$code == "component_unverified"))
      append_warning("component_unverified",
        "Component identity is not independently verified for both vintages.")
  if (nrow(errors)) return(list(ok = FALSE, errors = errors, warnings = warnings,
                                 summary = NULL, comparison = NULL))
  # Interpretation warning, not a change to eligibility or calculations.
  if (length(pc) == 1L && identical(pc, cc) && pc %in% c("y", "ycal"))
    append_warning("short_growth_contains_seasonality",
      "Short-term growth rates may include seasonal effects and should not be interpreted as seasonally adjusted growth rates.")
  # Reuse the authoritative construction checks (group, IDs, frequency, pairs).
  result <- tryCatch(construct_pair(previous, current), error = function(e) e)
  if (inherits(result, "error")) {
    append_error("comparison_blocked", conditionMessage(result))
    return(list(ok = FALSE, errors = errors, warnings = warnings,
                summary = NULL, comparison = NULL))
  }
  matched <- result$period_match == "both"
  unavailable <- sum(matched & !result$eligible_level)
  p_period_only <- sum(result$period_match == "previous_only")
  c_period_only <- sum(result$period_match == "current_only")
  if (p_period_only || c_period_only)
    append_warning("unmatched_periods", sprintf(
      "Unmatched observation records: %d Previous-only and %d Current-only.",
      p_period_only, c_period_only))
  if (unavailable)
    append_warning("unavailable_pairs", sprintf(
      "%d matched observation records have no eligible finite level revision.",
      unavailable))
  summary <- list(
    previous_series = length(p_ids),
    current_series = length(c_ids),
    common_series = length(common),
    previous_only_series = length(p_only),
    current_only_series = length(c_only),
    matched_observation_records = sum(matched),
    eligible_level_records = sum(result$eligible_level),
    unavailable_matched_records = unavailable,
    previous_only_observation_records = p_period_only,
    current_only_observation_records = c_period_only,
    frequency = sort(unique(result$frequency)),
    component = if (length(pc) == 1L && length(cc) == 1L &&
                    identical(pc, cc)) pc else NA_character_
  )
  list(ok = TRUE, errors = errors, warnings = warnings,
       summary = summary, comparison = result)
}
