# Pure R interpretation layer for Shiny and future reports.
# No refitting, imputation, quality scoring or new statistical tests.
diagnostic_field <- function(r,method,field=NULL) {
  item <- r$results[[method]]
  if(is.null(item) || !item$status %in% c("executed","executed_with_warnings",
      "executed_with_nonfinite_fields")) return(NA_real_)
  x <- if(is.null(field)) item$value else if(is.list(item$value)) item$value[[field]] else item$value[field]
  if(!is.numeric(x)||length(x)!=1L||!is.finite(x)) return(NA_real_)
  unname(x)
}
diagnostic_p_decision <- function(p) {
  if(length(p)!=1L || !is.finite(p) || p<0 || p>1) return(NA)
  p<.05
}
diagnostic_findings <- function(r) {
  rows <- list()
  add <- function(topic,message) {
    rows[[length(rows)+1L]] <<- data.frame(topic=topic,message=message,stringsAsFactors=FALSE)
  }
  field <- function(method,name=NULL) diagnostic_field(r,method,name)
  decide <- function(method,name) diagnostic_p_decision(field(method,name))
  m <- field("descriptive_statistics","mean revision")
  if(is.finite(m)) {
    direction <- if(m>0) "upward" else if(m<0) "downward" else "zero on average"
    add("Revision direction",paste("Observed signed revisions are",direction,
      "over the diagnostic sample. Direction alone does not measure accuracy."))
  } else add("Revision direction","Descriptive results unavailable.")
  p <- decide("bias","pvalue"); q <- decide("bias","pvalue.adjusted")
  label <- function(x) if(is.na(x)) "unavailable" else if(x) "rejects" else "does not reject"
  if(is.na(p)||is.na(q)) {
    add("Systematic bias",paste("At 5%, classical test:",label(p),
      "; AR(1)-adjusted test:",label(q),". Available results are conditional on their assumptions."))
  } else {
    msg <- if(p&&q) "Both tests reject the zero-mean revision null at 5%."
      else if(!p&&!q) "Neither test rejects the zero-mean revision null at 5%."
      else if(p) "Only the classical test rejects the zero-mean revision null at 5%; the conclusion changes under AR(1) adjustment."
      else "Only the AR(1)-adjusted test rejects the zero-mean revision null at 5%; the conclusion changes under adjustment."
    add("Systematic bias",paste(msg,"Neither result alone establishes operational importance."))
  }
  if(r$measure=="level") {
    u <- field("theil2")
    add("Relative revision magnitude",if(!is.finite(u)) "Theil U2 benchmark comparison unavailable."
      else paste("Scaled revision errors are",if(u<1) "smaller than" else if(u>1) "larger than" else "equal to",
        "the Current-change benchmark. This is not a quality acceptance threshold."))
  }
  if(r$measure=="short") {
    s <- field("efficiencyModel1","slope.estimate")
    k <- decide("efficiencyModel1","slope.pvalue")
    j <- decide("efficiencyModel1","intercept.pvalue")
    add("Revision efficiency",paste(
      if(is.na(k)||!is.finite(s)) "Slope inference unavailable."
      else if(k) paste("The individual slope test rejects zero at 5%, with a",
        if(s<0) "negative" else if(s>0) "positive" else "zero","estimated slope.")
      else "The individual slope test does not reject zero at 5%.",
      if(is.na(j)) "Intercept inference unavailable." else if(j)
        "The individual intercept test rejects zero." else "The individual intercept test does not reject zero.",
      "These are conditional coefficient tests, not a joint efficiency verdict."))
    tests <- c(JB=decide("efficiencyModel1","JarqueBera.pvalue"),
      BP=decide("efficiencyModel1","BreuschPagan.pvalue"),
      BG=decide("bg","p_value"),White=decide("efficiencyModel1","White.pvalue"),
      ARCH=decide("efficiencyModel1","arch.pvalue"))
    issues <- c(JB="normality",BP="constant variance",BG="absence of lag-1 serial correlation",
      White="constant variance",ARCH="absence of lag-1 squared-residual dependence")
    rejected <- unique(unname(issues[names(tests)[which(tests %in% TRUE)]]))
    msg <- if(length(rejected)) paste("Residual tests indicate evidence against",
      paste(rejected,collapse="; "),". Interpret conventional OLS inference with caution.")
      else if(all(is.na(tests))) "Residual inference unavailable."
      else "Available residual tests do not reject at 5%; model assumptions are not established."
    if(anyNA(tests)) msg <- paste(msg,"Some residual diagnostics are unavailable.")
    add("Interpretation caution",msg)
    decisions <- vapply(c("adf_previous","adf_current"),function(method) {
      stat <- field(method,"statistic")
      item <- r$results[[method]]
      cv <- if(is.null(item) || !is.list(item$value)) NA_real_ else item$value$critical_values["5pct"]
      if(length(cv)!=1L||!is.finite(cv)||!is.finite(stat)) return("unavailable")
      if(stat<cv) "rejects unit root" else "does not reject unit root"
    },"")
    add("Stationarity",paste0("ADF (intercept, fixed lag 1): Previous ",decisions[1],
      "; Current ",decisions[2],". Decisions use 5% critical values and are specification-dependent."))
  }
  if(identical(r$measure,"annual")) add("Dependence caution",
    "Overlapping annual growth can induce dependence not captured by an AR(1) adjustment.")
  do.call(rbind,rows)
}

# Report-ready narrative derived exclusively from stored diagnostic fields.
# No new tests or thresholds. Numeric values are formatted for reading only.
diagnostic_summary <- function(r) {
  field <- function(method,name=NULL) diagnostic_field(r,method,name)
  decide <- function(method,name) diagnostic_p_decision(field(method,name))
  num <- function(x) if(!is.finite(x)) "unavailable" else
    format(signif(x,4),trim=TRUE,scientific=abs(x)>0 && (abs(x)<1e-5 || abs(x)>=1e6))
  pv <- function(x) if(!is.finite(x)||x<0||x>1) "unavailable" else
    if(x==0) "approximately zero (numerical limit)" else num(x)
  unit <- if(r$measure=="level") "source units" else "percentage points"
  m <- field("descriptive_statistics","mean revision")
  mar <- field("descriptive_statistics","mean absolute revision")
  neg <- field("descriptive_statistics","% negative")
  pos <- field("descriptive_statistics","% positive")
  zero <- field("descriptive_statistics","% zero")
  n <- field("descriptive_statistics","N")
  p <- decide("bias","pvalue"); q <- decide("bias","pvalue.adjusted")
  direction <- if(!is.finite(m)) "Revision direction could not be assessed."
    else if(m==0) "Revisions have a zero signed average in the observed sample."
    else paste0("Current estimates are ",if(m<0) "lower" else "higher",
      " than Previous estimates on average, by ",num(abs(m))," ",unit,".")
  bias <- if(is.na(p)&&is.na(q)) "Neither mean-bias test could be evaluated."
    else if(is.na(p)||is.na(q)) {
      available <- if(is.na(p)) q else p
      paste0("Only the ",if(is.na(p)) "AR(1)-adjusted" else "classical",
        " test is available; it ",if(available) "detects evidence of mean bias" else "does not detect statistically significant mean bias",
        " at 5%.")
    } else if(p&&q) "Both mean-bias tests detect evidence of systematic mean bias at 5%."
    else if(!p&&!q) "Neither mean-bias test detects statistically significant mean bias at 5%."
    else paste0("Evidence of mean bias at 5% depends on the dependence adjustment: only the ",
      if(p) "classical" else "AR(1)-adjusted"," test detects it.")
  overview <- paste(direction,bias)
  behaviour <- direction
  if(is.finite(mar)) behaviour <- paste(behaviour,paste0("Average absolute revision: ",num(mar)," ",unit,"."))
  if(all(is.finite(c(pos,neg,zero)))) behaviour <- paste(behaviour,
    sprintf("Upward: %.1f%%; downward: %.1f%%; unchanged: %.1f%%.",100*pos,100*neg,100*zero))
  bias_detail <- paste0(bias," Classical p = ",pv(field("bias","pvalue")),
    "; adjusted p = ",pv(field("bias","pvalue.adjusted")),
    ". These decisions depend on the test assumptions and do not establish practical importance or absence of bias.")
  rho <- field("bias","ar(1)")
  item <- r$results$bias
  ne <- if(is.null(item)) NULL else attr(item$value,"effective_n")
  bias_n <- field("bias","N")
  dependence <- ""
  if(is.finite(rho) && length(ne)==1L && is.finite(ne) &&
      is.finite(bias_n) && bias_n>0 && ne>0) {
    dependence <- paste0("Lag-1 correlation: ",num(rho),
      ". Under the AR(1) approximation, effective N is ",num(ne),
      " versus ",num(bias_n)," observed values (",sprintf("%.1f%%",100*ne/bias_n)," of actual N).")
    if(ne<bias_n) dependence <- paste(dependence,"Positive dependence reduces the estimated precision of the mean.")
    if(ne>bias_n) dependence <- paste(dependence,"Negative dependence increases the estimated precision under this model; no additional observations are created.")
    if(ne==bias_n) dependence <- paste(dependence,"The effective sample size equals the observed count.")
    bias_detail <- paste(bias_detail,dependence)
  }
  details <- c("Revision behaviour"=behaviour,"Systematic bias"=bias_detail)
  review <- character()
  if(isTRUE(p)||isTRUE(q)) review <- c(review,
    "Investigate the direction, persistence and practical size of the mean revision; check changes in input data and production settings.")
  if(!is.na(p)&&!is.na(q)&&p!=q) review <- c(review,
    "Inspect serial dependence before relying on the classical mean-bias result.")
  if(nzchar(dependence) && ne<bias_n && !is.na(p) && !is.na(q) && p==q) review <- c(review,
    "Inspect serial dependence: the AR(1) approximation reduces effective sample size even though the two bias decisions agree.")
  if(is.na(p)||is.na(q)) review <- c(review,
    "Check the diagnostic execution summary for unavailable bias tests and sample limitations.")
  if(r$measure=="level") {
    u1 <- field("theil"); u2 <- field("theil2")
    details <- c(details,"Relative magnitude"=paste0("Theil U1 = ",num(u1),
      "; U2 = ",num(u2),". ",if(!is.finite(u2)) "The benchmark comparison is unavailable."
      else paste("Scaled revisions are",if(u2<1) "smaller than" else if(u2>1) "larger than" else "equal to",
        "changes in Current under the specified benchmark."),
      " Neither measure defines acceptable quality."))
    if(is.finite(u2)&&u2>=1) review <- c(review,
      "Inspect large revision events and the Current-change benchmark, including small denominators.")
    if(!is.finite(u1)||!is.finite(u2)) review <- c(review,
      "Check the available sample and denominator restrictions for Theil measures.")
  }
  if(r$measure=="short") {
    s <- field("efficiencyModel1","slope.estimate")
    k <- decide("efficiencyModel1","slope.pvalue")
    j <- decide("efficiencyModel1","intercept.pvalue")
    rs <- field("efficiencyModel1","R2")
    association <- if(!is.finite(s)||is.na(k)) "The slope test is unavailable."
      else if(k) paste0("The fitted model associates higher Previous growth with ",if(s<0) "more negative" else if(s>0) "more positive" else "unchanged",
        " revisions (slope = ",num(s),"; p = ",pv(field("efficiencyModel1","slope.pvalue")),").")
      else paste0("The individual slope test does not detect a linear association at 5% (p = ",
        pv(field("efficiencyModel1","slope.pvalue")),").")
    tests <- c(JB=decide("efficiencyModel1","JarqueBera.pvalue"),
      BP=decide("efficiencyModel1","BreuschPagan.pvalue"),
      BG=decide("bg","p_value"),White=decide("efficiencyModel1","White.pvalue"),
      ARCH=decide("efficiencyModel1","arch.pvalue"))
    issues <- c(JB="non-normal residuals",BP="changing variance",BG="serial correlation",
      White="changing variance",ARCH="dependence in squared residuals")
    rejected <- unique(unname(issues[names(tests)[which(tests %in% TRUE)]]))
    caution <- if(length(rejected)) paste0("Residual tests flag ",paste(rejected,collapse=", "),
      ". Conventional coefficient inference needs caution.")
      else if(all(is.na(tests))) "Residual assumptions could not be evaluated."
      else "Available residual tests do not reject at 5%; this does not establish model validity."
    if(anyNA(tests)&&!all(is.na(tests))) caution <- paste(caution,"Some residual tests are unavailable.")
    overview <- paste(overview,association,if(length(rejected)) "Residual diagnostics limit confidence in conventional regression inference." else "")
    details <- c(details,"Revision efficiency"=paste(association,
      if(is.na(j)) "Intercept inference unavailable." else if(j) "The intercept test also rejects zero." else "The intercept test does not reject zero.",
      if(is.finite(rs)) paste0("The fitted linear model explains ",sprintf("%.1f%%",100*rs)," of sample revision variation.") else "",
      "These are individual coefficient tests, not a joint efficiency verdict."),
      "Regression assumptions"=caution)
    if(length(rejected)) review <- c(review,
      "Inspect the scatter plot and unusual observations; assess residual dependence and variance before relying on conventional OLS significance.")
    if(anyNA(tests)) review <- c(review,"Check the execution summary for unavailable residual diagnostics.")
    if(isTRUE(k)||isTRUE(j)) review <- c(review,"Investigate the fitted association with Previous growth; do not infer a causal mechanism from the regression.")
    adf <- vapply(c("adf_previous","adf_current"),function(method) {
      stat <- field(method,"statistic"); item <- r$results[[method]]
      cv <- if(is.null(item)||!is.list(item$value)) NULL else item$value$critical_values["5pct"]
      if(length(cv)!=1L||!is.finite(cv)||!is.finite(stat)) return("unavailable")
      if(stat<cv) "unit-root null rejected" else "unit-root null not rejected"
    },"")
    details <- c(details,"Stationarity"=paste0("ADF: Previous — ",adf[1],"; Current — ",adf[2],
      ". These are specification-dependent results, not a test of revision quality."))
    if(any(adf!="unit-root null rejected")) review <- c(review,
      "Review the growth-series dynamics and ADF specification; non-rejection does not establish a unit root.")
  }
  if(r$measure=="annual") review <- c(review,
    "Consider dependence from overlapping annual growth periods; the AR(1) adjustment is not a general correction.")
  if(!is.finite(m)) review <- c(review,"Check sample availability and eligibility before interpreting revisions.")
  if(!length(review)) review <- "Review revision magnitude and individual events against the statistical product's production context; the tests do not establish acceptable quality."
  # Compact screen view; retain detailed narrative for reports and audit.
  compact <- details[setdiff(names(details),"Revision behaviour")]
  compact["Systematic bias"] <- if(nzchar(dependence)) dependence else
    if(is.na(p)||is.na(q)) "One or both tests are unavailable; consult the detailed results."
    else "See the bias panel for both p-values and their assumptions."
  if(r$measure=="short") {
    compact["Revision efficiency"] <- paste(
      if(is.na(j)) "Intercept inference unavailable." else if(j) "The intercept test rejects zero." else "The intercept test does not reject zero.",
      if(is.finite(rs)) paste0("The fitted model explains ",sprintf("%.1f%%",100*rs)," of sample revision variation.") else "",
      "Individual tests are not a joint efficiency verdict.")
    compact <- compact[c("Regression assumptions","Systematic bias","Revision efficiency","Stationarity")]
  }
  list(overall=trimws(overview),details=details,compact=compact,review=unique(review),
    n=n,unit=unit,metrics=c(mean=m,mar=mar,downward=neg),
    dependence=dependence)
}
