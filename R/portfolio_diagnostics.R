# Explicit batch execution using the accepted selected-series runner.
# No Shiny state mutation, no new methods, no automatic quality classification.
run_portfolio_diagnostics <- function(analysis, measures=c("level","short","annual"),
                                      cache=list(), progress=NULL) {
  if (!inherits(analysis,"revision_analysis") || !identical(analysis$status,"ready") ||
      !isTRUE(analysis$validation$ok)) stop("A ready validated analysis is required.")
  allowed <- c("level","short","annual")
  if (!length(measures) || anyNA(measures) || anyDuplicated(measures) ||
      !all(measures %in% allowed)) stop("Invalid diagnostic measures.")
  if (!is.list(cache)) stop("Invalid diagnostic cache.")
  ids <- explorer_series_ids(analysis)
  if (!length(ids)) stop("No analyzed series.")
  grid <- expand.grid(measure=measures,series_id=ids,stringsAsFactors=FALSE)
  grid <- grid[c("series_id","measure")]
  grid$execution <- "pending"
  grid$computed_methods <- 0L
  grid$total_methods <- 0L
  results <- vector("list",nrow(grid))
  for (i in seq_len(nrow(grid))) {
    id <- grid$series_id[i]; m <- grid$measure[i]
    expected_methods <- diagnostic_methods(m)
    grid$total_methods[i] <- length(expected_methods)
    candidates <- Filter(function(d) identical(d$series_id,id) && identical(d$measure,m),cache)
    expected <- tryCatch(prepare_diagnostic_sample(analysis,id,m),error=function(e) NULL)
    valid <- function(d) !is.null(expected) &&
      identical(d$provenance,analysis$provenance) &&
      identical(d$backend,"native_R") &&
      identical(d$sample,expected) &&
      identical(names(d$results),expected_methods)
    if (length(candidates)==1L && valid(candidates[[1L]])) {
      d <- candidates[[1L]]
      grid$execution[i] <- "reused"
    } else {
      d <- tryCatch(run_series_diagnostics(analysis,id,m),error=function(e) NULL)
      grid$execution[i] <- if(is.null(d)) "runner_failed" else "new"
    }
    if (!is.null(d)) {
      results[i] <- list(d)
      grid$computed_methods[i] <- sum(vapply(d$results,function(x)
        x$status %in% c("executed","executed_with_warnings","executed_with_nonfinite_fields"),logical(1)))
    }
    if (!is.null(progress)) progress(i,nrow(grid))
  }
  list(results=Filter(Negate(is.null),results), coverage=grid,
       requested=nrow(grid), reused=sum(grid$execution=="reused"),
       new=sum(grid$execution=="new"), failed=sum(grid$execution=="runner_failed"))
}
