# M4.1: presentation-only adapter; uses the accepted construction object.
# The monitoring interval is NOT the same as the stored full comparison.
explorer_series_ids <- function(analysis) {
  if (is.null(analysis) || !identical(analysis$status, "ready") ||
      is.null(analysis$metrics)) return(character())
  sort(unique(as.character(analysis$metrics$series_id)))
}

# Move only within the currently supplied ordered series list. This is deliberately
# independent of alphabetical ordering so future Overview drill-down can reuse it.
explorer_neighbor <- function(ids, selected, direction = c("previous", "next")) {
  direction <- match.arg(direction)
  if (!length(ids) || length(selected) != 1L || is.na(selected))
    return(NULL)
  pos <- match(selected, ids)
  if (is.na(pos)) return(NULL)
  target <- pos + if (direction == "next") 1L else -1L
  if (target < 1L || target > length(ids)) return(NULL)
  ids[[target]]
}

explorer_level_data <- function(analysis, series_id, monitoring_only = TRUE) {
  if (is.null(analysis) || !identical(analysis$status, "ready"))
    return(data.frame())
  if (length(series_id) != 1L || is.na(series_id) || !nzchar(series_id) ||
      !(series_id %in% explorer_series_ids(analysis))) return(data.frame())
  z <- analysis$comparison[analysis$comparison$series_id == series_id, , drop = FALSE]
  if (!nrow(z)) return(data.frame())
  z <- z[order(z$index), , drop = FALSE]
  z$in_window <- TRUE
  if (isTRUE(monitoring_only)) {
    window <- analysis$window[analysis$window$series_id == series_id, , drop = FALSE]
    if (!nrow(window)) return(data.frame())
    low <- min(window$index)
    high <- max(window$index)
    # Show a Current-only terminal point as context, not in the monitoring sample.
    trailing_current <- z$index > high & z$period_match == "current_only"
    z$in_window <- z$index >= low & z$index <= high
    z <- z[z$in_window | trailing_current, , drop = FALSE]
  }
  data.frame(
    series_id = z$series_id, period = z$period, index = z$index,
    frequency = z$frequency, previous = z$value_previous,
    current = z$value_current, period_match = z$period_match,
    eligible_level = z$eligible_level, revision_level = z$revision_level,
    in_window = z$in_window, stringsAsFactors = FALSE
  )
}

# Reindex by exact calendar period so Plotly cannot bridge missing months or
# quarters. Keep Current-only observations as isolated coverage markers.
explorer_level_coordinates <- function(z) {
  if (!nrow(z)) return(data.frame())
  z <- z[order(z$index), , drop = FALSE]
  idx <- seq.int(min(z$index), max(z$index))
  match_rows <- match(idx, z$index)
  previous <- z$previous[match_rows]
  current <- z$current[match_rows]
  comparison_current <- current
  only <- !is.na(match_rows) & z$period_match[match_rows] == "current_only"
  comparison_current[only] <- NA_real_
  previous[!is.finite(previous)] <- NA_real_
  comparison_current[!is.finite(comparison_current)] <- NA_real_
  data.frame(index = idx, previous = previous, current = comparison_current,
             row_index = match_rows, stringsAsFactors = FALSE)
}

# Tooltip values are taken directly from the paired construction record.
# A one-sided observation is explicitly described as coverage, not revision.
explorer_level_tooltips <- function(z) {
  if (!nrow(z)) return(character())
  number <- function(x) ifelse(is.finite(x), formatC(x, format = "fg", digits = 8), "Unavailable")
  period <- htmltools::htmlEscape(as.character(z$period))
  status <- ifelse(z$period_match == "current_only", "Current-only coverage (no revision)",
    ifelse(z$period_match == "previous_only", "Previous-only coverage (no revision)",
    ifelse(z$eligible_level, "Eligible level comparison", "Comparison unavailable")))
  revision <- ifelse(z$eligible_level, number(z$revision_level), "Unavailable")
  paste0("<b>", period, "</b>",
    "<br>Previous: ", number(z$previous),
    "<br>Current: ", number(z$current),
    "<br>Revision (Current - Previous): ", revision,
    "<br>", status)
}

# Shared chart presentation settings (no changes to computed indicators).
explorer_vintage_style <- function(vintage = c("previous", "current")) {
  vintage <- match.arg(vintage)
  if (vintage == "previous") {
    list(color = "#8754A1", dash = "dash", symbol = "square-open")
  } else {
    list(color = "#087F8C", dash = "solid", symbol = "circle")
  }
}

explorer_time_ticks <- function(index, period, max_ticks = 10L) {
  if (!length(index)) return(list(values = numeric(), labels = character()))
  stopifnot(length(index) == length(period), max_ticks >= 2L)
  n <- length(index)
  at <- unique(as.integer(round(seq(1, n, length.out = min(n, max_ticks)))))
  list(values = index[at], labels = as.character(period[at]))
}

# The slider only changes the rendered x-axis range, never the monitoring
# window, eligible sample, ranks or any metric.
explorer_time_slider <- function() {
  list(visible = TRUE, thickness = 0.10, bgcolor = "#F5F8FC",
       bordercolor = "#DDE6EF", borderwidth = 1)
}

# Interactive display only. Does not change the analysis/monitoring sample.
# Explicitly fills the integer calendar index to avoid lines bridging gaps.
explorer_level_plotly <- function(z) {
  if (!requireNamespace("plotly", quietly = TRUE))
    stop("Interactive level plots require the plotly package.")
  if (!requireNamespace("htmltools", quietly = TRUE))
    stop("Interactive plot tooltips require htmltools.")
  if (!nrow(z)) return(plotly::plot_ly())
  z <- z[order(z$index), , drop = FALSE]
  coords <- explorer_level_coordinates(z)
  tip <- explorer_level_tooltips(z)
  tips <- tip[coords$row_index]
  tips[is.na(coords$row_index)] <- "No observation for this calendar period"
  previous_style <- explorer_vintage_style("previous")
  current_style <- explorer_vintage_style("current")
  p <- plotly::plot_ly()
  p <- plotly::add_trace(p, x = coords$index, y = coords$previous,
    type = "scatter", mode = "lines+markers", name = "Previous",
    line = list(color = previous_style$color, width = 2.5, dash = previous_style$dash),
    marker = list(color = previous_style$color, size = 6, symbol = previous_style$symbol),
    connectgaps = FALSE, text = tips, hoverinfo = "text")
  p <- plotly::add_trace(p, x = coords$index, y = coords$current,
    type = "scatter", mode = "lines+markers", name = "Current",
    line = list(color = current_style$color, width = 2.8),
    marker = list(color = current_style$color, size = 5, symbol = current_style$symbol),
    connectgaps = FALSE, text = tips, hoverinfo = "text")
  current_only <- which(z$period_match == "current_only" & is.finite(z$current))
  if (length(current_only)) {
    p <- plotly::add_trace(p, x = z$index[current_only], y = z$current[current_only],
      type = "scatter", mode = "markers", name = "Current-only (coverage)",
      marker = list(color = current_style$color, size = 11, symbol = "triangle-up"),
      text = tip[current_only], hoverinfo = "text")
  }
  ticks <- explorer_time_ticks(z$index, z$period)
  p <- plotly::layout(p,
    hovermode = "closest",
    dragmode = "zoom",
    margin = list(l = 78, r = 26, b = 92, t = 56),
    paper_bgcolor = "#FFFFFF", plot_bgcolor = "#FFFFFF",
    font = list(family = "Arial, sans-serif", size = 12, color = "#31445B"),
    legend = list(orientation = "h", x = 0, y = 1.2,
                  xanchor = "left", yanchor = "top"),
    xaxis = list(title = "Reference period", tickmode = "array",
                 tickvals = ticks$values, ticktext = ticks$labels,
                 showgrid = FALSE, zeroline = FALSE,
                 linecolor = "#CFD9E4", tickfont = list(size = 11),
                 rangeslider = explorer_time_slider()),
    yaxis = list(title = "Level (source units)", zeroline = FALSE,
                 gridcolor = "#EBF0F5", linecolor = "#CFD9E4",
                 tickfont = list(size = 11)))
  plotly::config(p, displaylogo = FALSE, responsive = TRUE,
                 modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

# M4.2: use existing level revisions; no recomputation of paired vintages.
explorer_revision_data <- function(z) {
  if (!nrow(z)) return(data.frame())
  z <- z[order(z$index), , drop = FALSE]
  # The actual display sample, not Current-only context outside the window.
  z <- z[z$in_window, , drop = FALSE]
  z$revision_display <- ifelse(z$eligible_level & is.finite(z$revision_level),
                               z$revision_level, NA_real_)
  z
}

explorer_revision_plotly <- function(z, max_indices = numeric(), focus_range = NULL) {
  if (!requireNamespace("plotly", quietly = TRUE))
    stop("Interactive revision plots require plotly.")
  if (!requireNamespace("htmltools", quietly = TRUE))
    stop("Interactive revision plots require htmltools.")
  d <- explorer_revision_data(z)
  if (!nrow(d)) return(plotly::plot_ly())
  valid <- which(is.finite(d$revision_display))
  if (!length(valid)) return(plotly::layout(plotly::plot_ly(),
    annotations = list(list(text = "No eligible level revisions in this window",
                            x = .5, y = .5, xref = "paper", yref = "paper",
                            showarrow = FALSE))))
  signs <- ifelse(d$revision_display[valid] > 0, "#087F8C",
                  ifelse(d$revision_display[valid] < 0, "#B86745", "#7B8DA1"))
  hover <- paste0("<b>", htmltools::htmlEscape(as.character(d$period[valid])), "</b>",
    "<br>Previous: ", formatC(d$previous[valid], digits = 8, format = "fg"),
    "<br>Current: ", formatC(d$current[valid], digits = 8, format = "fg"),
    "<br>Revision (Current - Previous): ",
    formatC(d$revision_display[valid], digits = 8, format = "fg"))
  ticks <- explorer_time_ticks(d$index, d$period)
  p <- plotly::plot_ly(x = d$index[valid], y = d$revision_display[valid],
    type = "bar", marker = list(color = signs),
    hovertext = hover, hoverinfo = "text", textposition = "none",
    name = "Signed revision")
  # A thin dotted marker indicates each MaxAR date; bars retain original values.
  markers <- intersect(unique(max_indices), d$index[valid])
  highlight <- lapply(markers, function(x) list(type = "line",
    xref = "x", yref = "paper", x0 = x, x1 = x, y0 = 0, y1 = 1,
    line = list(color = "#7B4F9D", width = 1.5, dash = "dot")))
  p <- plotly::layout(p, showlegend = FALSE, dragmode = "zoom",
    bargap = 0.30,
    shapes = highlight,
    margin = list(l = 78, r = 26, b = 92, t = 22),
    paper_bgcolor = "#FFFFFF", plot_bgcolor = "#FFFFFF",
    font = list(family = "Arial, sans-serif", size = 12, color = "#31445B"),
    xaxis = list(title = "Reference period", tickmode = "array",
                 tickvals = ticks$values, ticktext = ticks$labels,
                 showgrid = FALSE, zeroline = FALSE, linecolor = "#CFD9E4",
                 range = if (is.null(focus_range)) NULL else focus_range,
                 rangeslider = explorer_time_slider()),
    yaxis = list(title = "Signed revision (source units)", zeroline = TRUE,
                 zerolinecolor = "#8192A5", zerolinewidth = 1.2,
                 gridcolor = "#EBF0F5"))
  plotly::config(p, displaylogo = FALSE, responsive = TRUE,
    modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

# M4.3: consume growth rates and growth revisions already constructed within
# each vintage. Window selection is only a display filter, never a new lag.
explorer_growth_data <- function(analysis, series_id, measure = c("short", "annual")) {
  measure <- match.arg(measure)
  if (is.null(analysis) || !identical(analysis$status, "ready") ||
      length(series_id) != 1L || is.na(series_id) ||
      !series_id %in% explorer_series_ids(analysis)) return(data.frame())
  z <- analysis$window[analysis$window$series_id == series_id, , drop = FALSE]
  if (!nrow(z)) return(data.frame())
  z <- z[order(z$index), , drop = FALSE]
  prev <- z[[paste0("growth_", measure, "_previous")]]
  curr <- z[[paste0("growth_", measure, "_current")]]
  eligible <- z[[paste0("eligible_", measure)]]
  revisions <- z[[paste0("revision_", measure)]]
  data.frame(
    period = z$period, index = z$index, frequency = z$frequency,
    previous = ifelse(is.finite(prev), prev, NA_real_),
    current = ifelse(is.finite(curr), curr, NA_real_),
    eligible = eligible,
    revision = ifelse(eligible & is.finite(revisions), revisions, NA_real_),
    stringsAsFactors = FALSE
  )
}

explorer_growth_label <- function(frequency, measure = c("short", "annual")) {
  measure <- match.arg(measure)
  if (measure == "annual") return("Y/Y")
  if (identical(as.integer(frequency), 12L)) "M/M" else "Q/Q"
}

# This is a pure chart-data contract, including true calendar gaps.
explorer_growth_coordinates <- function(z) {
  if (!nrow(z)) return(data.frame())
  z <- z[order(z$index), , drop = FALSE]
  ids <- seq.int(min(z$index), max(z$index))
  j <- match(ids, z$index)
  data.frame(index = ids, previous = z$previous[j], current = z$current[j],
             row_index = j, stringsAsFactors = FALSE)
}

explorer_growth_plotly <- function(z, measure = c("short", "annual"),
                                   view = c("rates", "revision")) {
  measure <- match.arg(measure)
  view <- match.arg(view)
  if (!requireNamespace("plotly", quietly = TRUE) ||
      !requireNamespace("htmltools", quietly = TRUE))
    stop("Interactive growth plots require plotly and htmltools.")
  if (!nrow(z)) return(plotly::plot_ly())
  z <- z[order(z$index), , drop = FALSE]
  tag <- explorer_growth_label(unique(z$frequency), measure)
  ticks <- explorer_time_ticks(z$index, z$period)
  number <- function(x) ifelse(is.finite(x),
                                  formatC(x, digits = 8, format = "fg"),
                                  "Unavailable")
  tip <- paste0("<b>", htmltools::htmlEscape(z$period), "</b>",
                "<br>Previous ", tag, ": ", number(z$previous), "%",
                "<br>Current ", tag, ": ", number(z$current), "%",
                "<br>Revision: ", number(z$revision),
                ifelse(is.finite(z$revision), " pp", " (unavailable)"))
  if (view == "rates") {
    xy <- explorer_growth_coordinates(z)
    hover <- tip[xy$row_index]
    hover[is.na(xy$row_index)] <- "No observation for this calendar period"
    p <- plotly::plot_ly()
    p <- plotly::add_trace(p, x = xy$index, y = xy$previous,
      type = "scatter", mode = "lines+markers", name = "Previous",
      line = list(color = explorer_vintage_style("previous")$color, width = 2.5, dash = "dash"),
      marker = list(color = explorer_vintage_style("previous")$color,
                    size = 6, symbol = "square-open"),
      connectgaps = FALSE, text = hover, hoverinfo = "text")
    p <- plotly::add_trace(p, x = xy$index, y = xy$current,
      type = "scatter", mode = "lines+markers", name = "Current",
      line = list(color = explorer_vintage_style("current")$color, width = 2.8),
      marker = list(color = explorer_vintage_style("current")$color,
                    size = 5, symbol = "circle"),
      connectgaps = FALSE, text = hover, hoverinfo = "text")
    ytitle <- paste0(tag, " growth (%)")
  } else {
    eligible <- which(z$eligible & is.finite(z$revision))
    if (!length(eligible)) {
      return(plotly::layout(plotly::plot_ly(),
        annotations = list(list(text = "No eligible growth revisions in this window",
          x = .5, y = .5, xref = "paper", yref = "paper", showarrow = FALSE))))
    }
    values <- z$revision[eligible]
    colors <- ifelse(values > 0, "#087F8C",
                     ifelse(values < 0, "#B86745", "#7B8DA1"))
    p <- plotly::plot_ly(x = z$index[eligible], y = values,
      type = "bar", marker = list(color = colors), hovertext = tip[eligible],
      hoverinfo = "text", textposition = "none", name = "Growth revision")
    ytitle <- paste0(tag, " growth revision (pp)")
  }
  p <- plotly::layout(p, showlegend = view == "rates", hovermode = "closest",
    dragmode = "zoom", margin = list(l = 84, r = 26, b = 92,
                                    t = if (view == "rates") 56 else 22),
    paper_bgcolor = "#FFFFFF", plot_bgcolor = "#FFFFFF",
    font = list(family = "Arial, sans-serif", size = 12, color = "#31445B"),
    legend = list(orientation = "h", x = 0, y = 1.2,
                  xanchor = "left", yanchor = "top"),
    xaxis = list(title = "Reference period", tickmode = "array",
                 tickvals = ticks$values, ticktext = ticks$labels,
                 showgrid = FALSE, zeroline = FALSE, linecolor = "#CFD9E4",
                 rangeslider = explorer_time_slider()),
    yaxis = list(title = ytitle, zeroline = TRUE,
                 zerolinecolor = "#8192A5", gridcolor = "#EBF0F5"))
  plotly::config(p, displaylogo = FALSE, responsive = TRUE,
    modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

# M4.4: presentation contract for already computed core_metrics().
# Descriptive values are shown even when a series does not qualify for
# complete-sample ranking. Never replace missing values with zero.
explorer_indicator_data <- function(analysis, series_id) {
  if (is.null(analysis) || !identical(analysis$status, "ready") ||
      length(series_id) != 1L || is.na(series_id) ||
      !series_id %in% explorer_series_ids(analysis)) return(NULL)
  m <- analysis$metrics[analysis$metrics$series_id == series_id, , drop = FALSE]
  if (nrow(m) != 1L) return(NULL)
  req <- m$requested_n[1]
  values <- c(MR = m$MR[1], MAR = m$MAR[1], RMAR = m$RMAR[1],
              MaxAR = m$MaxAR[1], MAGR_short = m$MAGR_short[1],
              MAGR_annual = m$MAGR_annual[1])
  samples <- c(MR = m$n_level[1], MAR = m$n_level[1],
               RMAR = m$n_level[1], MaxAR = m$n_level[1],
               MAGR_short = m$n_short[1], MAGR_annual = m$n_annual[1])
  rank_eligible <- c(
    MR = NA, MAR = NA, RMAR = m$RMAR_rank_eligible[1], MaxAR = NA,
    MAGR_short = m$growth_rank_eligible_short[1],
    MAGR_annual = m$growth_rank_eligible_annual[1])
  data.frame(metric = names(values), value = unname(values),
    n = unname(samples), requested_n = rep(req, length(values)),
    rank_eligible = unname(rank_eligible),
    unit = c("source units", "source units", "ratio", "source units", "pp", "pp"),
    stringsAsFactors = FALSE)
}

explorer_indicator_format <- function(value, metric) {
  if (length(value) != 1L || !is.finite(value)) return("Unavailable")
  if (identical(metric, "RMAR")) return(sprintf("%.2f%%", value * 100))
  sprintf("%.4f", value)
}

explorer_max_revision_event <- function(analysis, series_id) {
  if (is.null(analysis) || !identical(analysis$status, "ready") ||
      length(series_id) != 1L || is.na(series_id) ||
      !series_id %in% explorer_series_ids(analysis)) return(NULL)
  m <- analysis$metrics[analysis$metrics$series_id == series_id, , drop = FALSE]
  if (nrow(m) != 1L) return(NULL)
  if (!is.finite(m$MaxAR[1]))
    return(list(magnitude = NA_real_, periods = character(), n_ties = 0L))
  # Existing engine's MaxAR_periods are authoritative; do not choose an
  # arbitrary first occurrence if the maximum is tied.
  periods <- strsplit(m$MaxAR_periods[1], ";", fixed = TRUE)[[1]]
  list(magnitude = m$MaxAR[1], periods = periods, n_ties = length(periods))
}

# Ordered navigation list derived from the currently displayed Overview table.
# DT row indices refer to the underlying data rows; order comes from the
# browser's current filtered/sorted table state. Never use a cross-group rank.
explorer_overview_navigation <- function(table_ids, visible_row_indices,
                                         selected_row_index) {
  if (!length(table_ids) || !length(visible_row_indices) ||
      length(selected_row_index) != 1L ||
      is.na(selected_row_index)) return(NULL)
  idx <- as.integer(visible_row_indices)
  if (anyNA(idx) || any(idx < 1L | idx > length(table_ids)) ||
      anyDuplicated(idx) || !selected_row_index %in% idx) return(NULL)
  ids <- as.character(table_ids[idx])
  if (anyNA(ids) || anyDuplicated(ids)) return(NULL)
  list(series_id = as.character(table_ids[[selected_row_index]]),
       ordered_ids = ids)
}

# M4.6: The event view is a projection of the *existing* comparison window.
# Reindex missing structural calendar periods, never interpret them as zeros.
explorer_revision_events <- function(analysis, series_id) {
  if (is.null(analysis) || !identical(analysis$status, "ready") ||
      length(series_id) != 1L || is.na(series_id) ||
      !series_id %in% explorer_series_ids(analysis)) return(data.frame())
  z <- analysis$window[analysis$window$series_id == series_id, , drop = FALSE]
  m <- analysis$metrics[analysis$metrics$series_id == series_id, , drop = FALSE]
  if (!nrow(z) || nrow(m) != 1L) return(data.frame())
  z <- z[order(z$index), , drop = FALSE]
  # Window end is the latest structurally common observation. The requested
  # period count, rather than nrow(z), defines the assessment calendar.
  last_index <- max(z$index)
  indices <- seq.int(last_index - m$requested_n[1] + 1L, last_index)
  j <- match(indices, z$index)
  level <- z$revision_level[j]
  eligible <- z$eligible_level[j]
  finite <- !is.na(eligible) & eligible & is.finite(level)
  signed <- ifelse(finite, level, NA_real_)
  short <- z$revision_short[j]
  annual <- z$revision_annual[j]
  short_ok <- !is.na(z$eligible_short[j]) & z$eligible_short[j] & is.finite(short)
  annual_ok <- !is.na(z$eligible_annual[j]) & z$eligible_annual[j] & is.finite(annual)
  p <- z$value_previous[j]
  curr <- z$value_current[j]
  status <- ifelse(is.na(j), "Calendar period absent",
             ifelse(z$period_match[j] == "current_only", "Current only",
             ifelse(z$period_match[j] == "previous_only", "Previous only",
             ifelse(!finite, "Level unavailable",
             ifelse(signed == 0, "Zero revision", "Comparable")))))
  data.frame(
    period = period_label(indices, m$frequency[1]),
    index = indices,
    previous = ifelse(is.finite(p), p, NA_real_),
    current = ifelse(is.finite(curr), curr, NA_real_),
    revision = signed,
    abs_revision = abs(signed),
    growth_short_previous = z$growth_short_previous[j],
    growth_short_current = z$growth_short_current[j],
    growth_revision_short = ifelse(short_ok, short, NA_real_),
    growth_annual_previous = z$growth_annual_previous[j],
    growth_annual_current = z$growth_annual_current[j],
    growth_revision_annual = ifelse(annual_ok, annual, NA_real_),
    direction_change_short = z$direction_change_short[j],
    direction_change_annual = z$direction_change_annual[j],
    strict_reversal_short = z$strict_reversal_short[j],
    strict_reversal_annual = z$strict_reversal_annual[j],
    status = status, stringsAsFactors = FALSE
  )
}

# All tied maxima in core_metrics() are preserved. Focus is visual, not a
# recomputed monitoring window or a new MaxAR definition.
explorer_max_focus <- function(analysis, series_id, pad = 3L) {
  event <- explorer_max_revision_event(analysis, series_id)
  if (is.null(event) || !length(event$periods)) return(NULL)
  m <- analysis$metrics[analysis$metrics$series_id == series_id, , drop = FALSE]
  d <- explorer_revision_events(analysis, series_id)
  matched <- d$index[d$period %in% event$periods]
  if (!length(matched)) return(NULL)
  bounds <- range(d$index)
  list(indices = matched, periods = event$periods,
       range = c(max(min(matched) - pad, bounds[1]),
                 min(max(matched) + pad, bounds[2])))
}


# M4.7: transition summaries are projections of the accepted core_metrics().
# Do not invent a new sign-event definition or an ad-hoc quality threshold.
explorer_transition_summary <- function(analysis, series_id) {
  if (is.null(analysis) || !identical(analysis$status, "ready") ||
      length(series_id) != 1L || is.na(series_id) ||
      !series_id %in% explorer_series_ids(analysis)) return(data.frame())
  m <- analysis$metrics[analysis$metrics$series_id == series_id, , drop = FALSE]
  if (nrow(m) != 1L) return(data.frame())
  data.frame(
    measure = c("short", "annual"),
    growth_label = c(explorer_growth_label(m$frequency[1], "short"), "Y/Y"),
    direction_cases = c(m$direction_cases_short[1], m$direction_cases_annual[1]),
    direction_share = c(m$direction_share_short[1], m$direction_share_annual[1]),
    strict_reversals = c(m$strict_reversals_short[1], m$strict_reversals_annual[1]),
    eligible_n = c(m$n_short[1], m$n_annual[1]),
    requested_n = rep(m$requested_n[1], 2L), stringsAsFactors = FALSE
  )
}

explorer_event_flag_label <- function(x) {
  ifelse(is.na(x), "—", ifelse(x, "Yes", "No"))
}

# An exact, machine-readable export of the unrounded events data.
# CSV output avoids DT display rounding and keeps missingness as blank cells.
explorer_event_export <- function(analysis, series_id) {
  z <- explorer_revision_events(analysis, series_id)
  if (!nrow(z)) return(z)
  for (name in c("direction_change_short", "direction_change_annual",
                 "strict_reversal_short", "strict_reversal_annual"))
    z[[name]] <- explorer_event_flag_label(z[[name]])
  z
}
