# M6.3c.1: immutable presentation snapshot for all analyzed series.
# Reuse report projections and existing chart coordinate adapters.
# No diagnostics are run by this function.
build_archive_data <- function(analysis, diagnostics = list(), batch_coverage = NULL) {
  base <- build_report_data(analysis, "portfolio", "technical")
  ids <- explorer_series_ids(analysis)
  if (!length(ids)) stop("No analyzed series available.")
  if (!is.list(diagnostics)) stop("Diagnostics must be a list of runner results.")
  if (length(diagnostics)) {
    for (d in diagnostics) {
      if (length(d$series_id) != 1L || !d$series_id %in% ids ||
          length(d$measure) != 1L || !d$measure %in% c("level","short","annual"))
        stop("Invalid archive diagnostic series or measure.")
    }
    keys <- vapply(diagnostics, function(d)
      paste(match(d$series_id, ids), d$measure, sep=":"), character(1))
    if (anyDuplicated(keys)) stop("Duplicate diagnostic series/measure.")
  }
  series <- lapply(ids, function(id) {
    r <- build_report_data(analysis, "series", series_id=id)
    z <- r$series
    z$level_coordinates <- explorer_level_coordinates(z$levels)
    z$short_coordinates <- explorer_growth_coordinates(z$short_growth)
    z$annual_coordinates <- explorer_growth_coordinates(z$annual_growth)
    z$max_revision <- explorer_max_revision_event(analysis, id)
    z$diagnostics <- setNames(vector("list", 3L), c("level","short","annual"))
    z$diagnostic_status <- setNames(as.list(rep("not_included", 3L)), names(z$diagnostics))
    for (d in diagnostics) {
      if (!identical(d$series_id,id)) next
      checked <- build_report_data(analysis, "series", series_id=id, diagnostics=d)
      z$diagnostics[d$measure] <- list(checked$diagnostics)
      z$diagnostic_status[d$measure] <- "results_available"
    }
    z
  })
  if (!is.null(batch_coverage)) {
    required <- c("series_id","measure","execution","computed_methods","total_methods")
    stopifnot(is.data.frame(batch_coverage),all(required %in% names(batch_coverage)))
    g <- batch_coverage[required]
    stopifnot(nrow(g)>0L,all(g$series_id %in% ids),all(g$measure %in% c("level","short","annual")),
      !anyDuplicated(g[c("series_id","measure")]),
      all(g$execution %in% c("new","reused","runner_failed")),
      all(g$computed_methods>=0 & g$computed_methods<=g$total_methods))
    stopifnot(nrow(g)==length(ids)*length(unique(g$measure)))
    for (i in seq_len(nrow(g))) {
      j <- match(g$series_id[i],ids)
      z <- series[[j]]
      stored <- !is.null(z$diagnostics[[g$measure[i]]])
      stopifnot(stored == (g$execution[i]!="runner_failed"))
      if (!stored) {
        stopifnot(g$computed_methods[i]==0L)
        z$diagnostic_status[g$measure[i]] <- "runner_failed"
        series[[j]] <- z
      }
    }
    stopifnot(sum(g$execution!="runner_failed")==length(diagnostics))
    base$diagnostic_coverage <- g
  }
  base$scope <- "archive"
  base$schema_version <- "archive-1.0"
  base$series <- series
  base$series_ids <- ids
  base$diagnostics_status <- if(is.null(batch_coverage)) "only_supplied_matching_results" else "explicit_portfolio_execution"
  class(base) <- c("revision_archive_data","list")
  base
}
