# Exact calendar lags are constructed within each vintage before any window.
add_growth <- function(x) {
  validate_vintage(x)
  key <- paste(x$series_id, x$frequency, x$index, sep = "\r")
  for (measure in c("short", "annual")) {
    lag <- if (measure == "short") 1L else x$frequency
    j <- match(paste(x$series_id, x$frequency, x$index - lag, sep = "\r"), key)
    denominator <- x$value[j]
    ok <- is.finite(x$value) & is.finite(denominator) & denominator != 0
    growth <- rep(NA_real_, nrow(x)); growth[ok] <- 100 * (x$value[ok] / denominator[ok] - 1)
    reason <- ifelse(is.na(j), "lag_absent", ifelse(!is.finite(x$value), "value_unavailable",
      ifelse(!is.finite(denominator), "lag_unavailable", ifelse(denominator == 0, "zero_denominator",
        ifelse(!is.finite(growth), "nonfinite_growth", "eligible")))))
    growth[!is.finite(growth)] <- NA_real_
    x[[paste0("growth_", measure)]] <- growth
    x[[paste0("reason_", measure)]] <- reason
    x[[paste0("denominator_", measure)]] <- denominator
    x[[paste0("negative_denominator_", measure)]] <- is.finite(denominator) & denominator < 0
  }
  x
}

construct_pair <- function(previous, current) {
  validate_vintage(previous); validate_vintage(current)
  if (unique(previous$vintage_id) == unique(current$vintage_id)) stop("Distinct vintage IDs required")
  if (!identical(unique(previous$comparison_group_id), unique(current$comparison_group_id))) stop("Comparison group mismatch")
  pc <- unique(na.omit(previous$component)); cc <- unique(na.omit(current$component))
  if (length(pc) && length(cc) && !identical(pc, cc)) stop("Component mismatch")
  ids <- intersect(unique(previous$series_id), unique(current$series_id))
  for (id in ids) if (!identical(unique(previous$frequency[previous$series_id == id]),
                                unique(current$frequency[current$series_id == id]))) stop("Frequency mismatch: ", id)
  p <- add_growth(previous); c <- add_growth(current)
  p$present <- TRUE; c$present <- TRUE
  z <- merge(p, c, by = c("series_id", "index", "frequency", "comparison_group_id"),
             all = TRUE, suffixes = c("_previous", "_current"), sort = TRUE)
  z$period <- ifelse(is.na(z$period_previous), z$period_current, z$period_previous)
  z$from_vintage_id <- unique(previous$vintage_id); z$to_vintage_id <- unique(current$vintage_id)
  z$series_match <- ifelse(z$series_id %in% ids, "common",
    ifelse(z$series_id %in% previous$series_id, "previous_only", "current_only"))
  z$period_match <- ifelse(is.na(z$present_previous), "current_only",
                          ifelse(is.na(z$present_current), "previous_only", "both"))
  z$value_status_previous[is.na(z$present_previous)] <- "absent"
  z$value_status_current[is.na(z$present_current)] <- "absent"
  z$eligible_level <- is.finite(z$value_previous) & is.finite(z$value_current)
  z$revision_level <- ifelse(z$eligible_level, z$value_current - z$value_previous, NA_real_)
  for (m in c("short", "annual")) {
    a <- z[[paste0("growth_", m, "_previous")]]; b <- z[[paste0("growth_", m, "_current")]]
    valid <- is.finite(a) & is.finite(b)
    z[[paste0("eligible_", m)]] <- valid
    z[[paste0("revision_", m)]] <- ifelse(valid, b - a, NA_real_)
    z[[paste0("direction_change_", m)]] <- ifelse(valid, sign(a) != sign(b), NA)
    z[[paste0("strict_reversal_", m)]] <- ifelse(valid, sign(a) * sign(b) == -1, NA)
  }
  if (!any(z$eligible_level)) stop("No valid comparison pairs")
  z
}

select_window <- function(pair, mode = c("Default", "Full", "Custom"), k = NULL) {
  mode <- match.arg(mode)
  if (mode == "Custom" && (length(k) != 1L || !is.finite(k) || k < 1 || k != as.integer(k))) stop("Custom k must be a positive integer")
  result <- lapply(split(pair, pair$series_id), function(z) {
    common <- z$index[z$period_match == "both"]
    if (!length(common)) return(NULL)
    f <- unique(z$frequency); anchor <- max(common)
    requested <- if (mode == "Default") if (f == 12L) 36L else 12L else
      if (mode == "Custom") k else anchor - min(common) + 1L
    start <- anchor - requested + 1L
    z <- z[z$index >= start & z$index <= anchor, , drop = FALSE]
    z$window_mode <- mode; z$requested_n <- requested
    z$window_start <- period_label(start, f); z$window_end <- period_label(anchor, f)
    z
  })
  do.call(rbind, result)
}
