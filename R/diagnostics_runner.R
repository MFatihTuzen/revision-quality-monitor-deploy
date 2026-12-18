# Shared selected-series adapter; no Shiny or Java dependency.
# Source native and supporting diagnostic modules before using this file.
diagnostic_methods <- function(measure) {
  switch(match.arg(measure,c("level","short","annual")),
    level=c("descriptive_statistics","bias","theil","theil2"),
    short=c("descriptive_statistics","bias","efficiencyModel1","bg","adf_previous","adf_current"),
    annual=c("descriptive_statistics","bias"))
}

prepare_diagnostic_sample <- function(analysis, series_id, measure) {
  measure <- match.arg(measure,c("level","short","annual"))
  if (!identical(analysis$status,"ready")) stop("No active ready analysis")
  if (length(series_id)!=1L || is.na(series_id)) stop("Select one series")
  pair <- analysis$comparison
  z <- pair[pair$series_id==series_id & pair$period_match=="both",,drop=FALSE]
  if (!nrow(z)) stop("No common series periods")
  z <- z[order(z$index),,drop=FALSE]
  f <- unique(z$frequency)
  if (length(f)!=1L || !f %in% c(4L,12L) || anyDuplicated(z$index))
    stop("Invalid diagnostic calendar")
  fields <- if (measure=="level") c("value_previous","value_current") else
    paste0("growth_",measure,c("_previous","_current"))
  r <- z[[paste0("revision_",measure)]]
  ok <- z[[paste0("eligible_",measure)]] %in% TRUE &
    is.finite(z[[fields[1]]]) & is.finite(z[[fields[2]]]) & is.finite(r)
  s <- z[ok,,drop=FALSE]
  n <- nrow(s)
  span <- if(n) max(s$index)-min(s$index)+1L else 0L
  list(series_id=series_id,measure=measure,frequency=f,
    policy="full common finite span; internal gaps not compressed",
    n=n,n_common=nrow(z),span_n=span,internal_missing=span-n,
    start=if(n) s$period[1] else NA_character_,
    end=if(n) tail(s$period,1) else NA_character_,
    contiguous=n>0L && span==n && all(diff(s$index)==1L),
    data=s,previous=s[[fields[1]]],current=s[[fields[2]]],
    revision=s[[paste0("revision_",measure)]],
    negative_denominator=if(measure=="level") FALSE else
      any(s[[paste0("negative_denominator_",measure,"_previous")]] %in% TRUE |
          s[[paste0("negative_denominator_",measure,"_current")]] %in% TRUE))
}

run_series_diagnostics <- function(analysis,series_id,measure,
                                   methods=diagnostic_methods(measure)) {
  s <- prepare_diagnostic_sample(analysis,series_id,measure)
  allowed <- diagnostic_methods(measure)
  if (!length(methods) || anyNA(methods) || anyDuplicated(methods) ||
      !all(methods %in% allowed)) stop("Invalid diagnostic method selection")
  one <- function(method) {
    n <- s$n; p <- s$previous; c <- s$current; r <- s$revision
    warnings <- character()
    out <- function(status,reason="",value=NULL) list(method=method,status=status,
      reason=reason,value=value,warnings=warnings,n_input=n,
      n_comparisons=if(method=="theil2") max(0L,n-1L) else n)
    if (!n) return(out("no_sample","No finite paired observations"))
    # Preserve the legacy full contiguous-span policy for every method.
    if (!s$contiguous) return(out("internal_gaps","Internal missing or absent calendar periods; no compression"))
    min_n <- switch(method,bias=3L,theil2=2L,efficiencyModel1=4L,bg=5L,
      adf_previous=7L,adf_current=7L,1L)
    if(n<min_n) return(out("insufficient_sample","Computational minimum not met"))
    if(method %in% c("efficiencyModel1","bg") && s$negative_denominator)
      return(out("unsuitable_growth","Negative growth denominator"))
    if(method %in% c("bias","efficiencyModel1","bg") && stats::sd(r)==0)
      return(out("degenerate_sample","Zero revision variance"))
    if(method %in% c("efficiencyModel1","bg") && length(unique(p))<3L)
      return(out("degenerate_sample","Insufficient distinct Previous values"))
    if(method=="theil" && all(p==0) && all(c==0))
      return(out("invalid_denominator","Both vintage norms are zero"))
    if(method=="theil2" && (any(head(c,-1L)==0) || all(diff(c)==0)))
      return(out("invalid_benchmark","Zero lagged Current or constant benchmark"))
    if(method %in% c("adf_previous","adf_current") &&
       stats::sd(if(method=="adf_previous") p else c)==0)
      return(out("degenerate_sample","Constant vintage"))
    value <- tryCatch(withCallingHandlers(switch(method,
      descriptive_statistics=native_descriptive(r),bias=native_bias(r),
      theil=native_theil_u1(p,c),theil2=native_theil_u2(p,c),
      efficiencyModel1=native_regression(p,c,"efficiency"),
      bg=native_bg(p,c,order=1L),
      adf_previous=native_adf(p,type="drift",lags=1L),
      adf_current=native_adf(c,type="drift",lags=1L)),
      warning=function(w) {warnings <<- c(warnings,conditionMessage(w));invokeRestart("muffleWarning")}),
      error=function(e)e)
    if(inherits(value,"error")) return(out("failed",conditionMessage(value)))
    if(is.list(value) && identical(value$status,"package_unavailable"))
      return(out("package_unavailable",paste(value$package,"not installed"),value))
    status <- if(is.numeric(value) && any(!is.finite(value))) "executed_with_nonfinite_fields"
      else if(length(warnings)) "executed_with_warnings" else "executed"
    out(status,value=value)
  }
  results <- setNames(lapply(methods,one),methods)
  list(series_id=series_id,measure=measure,provenance=analysis$provenance,
    sample=s,results=results,backend="native_R",r_version=R.version.string)
}
