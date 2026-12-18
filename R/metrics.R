finite_mean <- function(x) if (any(is.finite(x))) mean(x[is.finite(x)]) else NA_real_

core_metrics <- function(window) {
  do.call(rbind, lapply(split(window, window$series_id), function(z) {
    r <- z$revision_level; valid <- is.finite(r); n <- sum(valid)
    den <- sum(abs(z$value_current[valid])); num <- sum(abs(r[valid]))
    # Relative floating-point cancellation flag, not an economic materiality cutoff.
    scale <- sum(abs(z$value_previous[valid]))
    near <- n > 0 && den > 0 && den <= .Machine$double.eps * scale
    status <- if (!n) "no_sample" else if (!is.finite(den)) "nonfinite_denominator" else
      if (den == 0) "zero_denominator" else if (near) "numerically_near_zero" else "eligible"
    out <- data.frame(series_id = z$series_id[1], frequency = z$frequency[1],
      window_mode = z$window_mode[1], window_start = z$window_start[1], window_end = z$window_end[1],
      requested_n = z$requested_n[1], common_n = sum(z$period_match == "both"), n_level = n,
      insufficient_level = n < z$requested_n[1], MR = finite_mean(r), MAR = finite_mean(abs(r)),
      RMAR = if (n && is.finite(den) && den > 0) num / den else NA_real_,
      RMAR_denominator = den, RMAR_status = status,
      min_abs_current = if (n) min(abs(z$value_current[valid])) else NA_real_,
      MaxAR = if (n) max(abs(r[valid])) else NA_real_,
      MaxAR_periods = if (n) paste(z$period[valid][abs(r[valid]) == max(abs(r[valid]))], collapse = ";") else NA_character_,
      RMAR_rank_eligible = status == "eligible" && n == z$requested_n[1])
    for (m in c("short", "annual")) {
      good <- z[[paste0("eligible_", m)]]; ng <- sum(good)
      neg <- z[[paste0("negative_denominator_", m, "_previous")]] |
        z[[paste0("negative_denominator_", m, "_current")]]
      out[[paste0("n_", m)]] <- ng
      out[[paste0("missing_invalid_", m)]] <- out$requested_n - ng
      out[[paste0("MAGR_", m)]] <- finite_mean(abs(z[[paste0("revision_", m)]]))
      out[[paste0("direction_cases_", m)]] <- sum(z[[paste0("direction_change_", m)]], na.rm = TRUE)
      out[[paste0("direction_share_", m)]] <- if (ng) out[[paste0("direction_cases_", m)]] / ng else NA_real_
      out[[paste0("strict_reversals_", m)]] <- sum(z[[paste0("strict_reversal_", m)]], na.rm = TRUE)
      out[[paste0("negative_denominators_", m)]] <- sum(neg & good, na.rm = TRUE)
      out[[paste0("growth_rank_eligible_", m)]] <- ng == out$requested_n && !any(neg & good, na.rm = TRUE)
    }
    out
  }))
}

rank_metrics <- function(metrics, metric = "RMAR", n = 10L) {
  flag <- if (metric == "RMAR") "RMAR_rank_eligible" else
    if (metric %in% c("MAGR_short", "MAGR_annual")) paste0("growth_rank_eligible_", sub("MAGR_", "", metric)) else
      stop("Ranking is limited to validated relative/growth metrics")
  z <- metrics[metrics[[flag]] & is.finite(metrics[[metric]]), , drop = FALSE]
  # Never combine different frequencies or date intervals into one ranking.
  groups <- split(z, interaction(z$frequency, z$window_start, z$window_end, drop = TRUE))
  do.call(rbind, lapply(groups, function(g) head(g[order(-g[[metric]], g$series_id), ], n)))
}
