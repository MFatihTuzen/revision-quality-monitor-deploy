# Presentation only: consume the shared diagnostic result without refitting.
diag_number <- function(x) {
  if(length(x)!=1L || !is.finite(x)) return("Unavailable")
  if(x==0) return("0")
  if(abs(x)<0.001 || abs(x)>=1e6) return(formatC(x,format="e",digits=3))
  formatC(x,format="fg",digits=5,flag="#")
}
# Format only displayed coefficients; never round the stored result.
diag_p_number <- function(x) {
  if(length(x)!=1L || !is.finite(x) || x<0 || x>1) return("Unavailable")
  if(x==0) return("≈ 0 (numerical limit)")
  diag_number(x)
}
diag_theil_number <- function(x) {
  if(length(x)!=1L || !is.finite(x)) return("Unavailable")
  if(x==0) return("0")
  if(abs(x)<1e-8 || abs(x)>=1e6) return(diag_number(x))
  format(signif(x,5),scientific=FALSE,trim=TRUE)
}
# MathJax processes dynamically rendered UI via withMathJax.
diag_formula <- function(tex) {
  shiny::div(class="rqm-diag-formula",paste0("\\[",tex,"\\]"))
}
diag_available <- function(item) {
  !is.null(item) && item$status %in% c("executed","executed_with_warnings",
    "executed_with_nonfinite_fields") && !is.null(item$value)
}
diag_unavailable <- function(item) {
  shiny::div(class="rqm-note",if(is.null(item)) "Not computed." else
    if(item$status=="failed") "Calculation could not be completed." else item$reason)
}
diag_stat <- function(label,value,help=NULL) {
  shiny::div(class="rqm-indicator-card",shiny::div(class="rqm-indicator-name",label),
    shiny::div(class="rqm-indicator-value",value),
    if(!is.null(help)) shiny::div(class="rqm-indicator-definition",help))
}
diag_table <- function(labels,values) {
  shiny::div(class="rqm-table-scroll",shiny::tags$table(class="table table-striped",
    shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Statistic"),shiny::tags$th("Value"))),
    shiny::tags$tbody(lapply(seq_along(labels),function(i)
      shiny::tags$tr(shiny::tags$td(labels[i]),shiny::tags$td(values[i]))))))
}
diag_bias_statement <- function(p) {
  if(length(p)!=1L || !is.finite(p)) return("Inference unavailable.")
  if(p<0.05) "Rejects the zero-mean null at the 5% significance level, under the test assumptions."
  else "Does not reject the zero-mean null at the 5% significance level."
}
diag_method_help <- function(...) {
  shiny::tags$details(class="rqm-diag-help",
    shiny::tags$summary(shiny::span(class="rqm-info-symbol","i",`aria-hidden`="true"),
      shiny::span("Methodology & references")),
    shiny::div(class="rqm-diag-help-body",...))
}
diag_source <- function(label,url) {
  shiny::tags$a(label,href=url,target="_blank",rel="noopener noreferrer")
}
diag_reference_links <- function() {
  shiny::p("Further reading: ",
    diag_source("rjd3revisions methodology (Lemasson & Barthelemy)",
      "https://rjdverse.github.io/rjd3revisions/articles/rjd3revisions.html"),
    " · ",diag_source("OECD revision analysis (2018)",
      "https://one.oecd.org/document/SDD/CSSP/WPNA%282018%292/En/pdf"),
    " · ",diag_source("ESS Guidelines on Seasonal Adjustment (2024)",
      "https://ec.europa.eu/eurostat/web/products-manuals-and-guidelines/w/ks-gq-24-012"))
}
diag_distribution_help <- function() diag_method_help(
  shiny::h4("Definition"),
  diag_formula("R_t=C_t-P_t"),
  shiny::p("P and C are Previous and Current estimates for the same reference period. A positive revision means an upward change, not necessarily an improvement in accuracy."),
  shiny::h4("Summary measures"),
  diag_formula("\\bar R=\\frac{1}{N}\\sum_{t=1}^{N}R_t,\\qquad s_R=\\sqrt{\\frac{\\sum_{t=1}^{N}(R_t-\\bar R)^2}{N-1}}"),
  diag_formula("\\mathrm{MAR}=\\frac{1}{N}\\sum_{t=1}^{N}|R_t|,\\qquad \\mathrm{RMSR}=\\sqrt{\\frac{1}{N}\\sum_{t=1}^{N}R_t^2}"),
  shiny::p("Mean describes signed direction; opposing revisions can cancel. Median describes the centre and is less sensitive to extremes. Standard deviation is the sample dispersion around the mean (denominator N − 1). MAR describes average absolute magnitude; RMSR gives larger revisions more weight."),
  shiny::p("The 10th and 90th percentiles describe the empirical distribution, not confidence limits. Direction shares count exact positive, zero and negative revisions. Distinct values are exact numerical values, not an assessment of practical significance."),
  shiny::p("The histogram displays counts in bins over the full eligible sample. Its shape depends on binning; the dashed line denotes zero and the solid line denotes the mean. A later vintage is not necessarily final truth."),
  diag_reference_links())
diag_bias_help <- function() diag_method_help(
  shiny::h4("Hypotheses and classical test"),
  diag_formula("H_0:\\mu_R=0,\\qquad H_1:\\mu_R\\ne0"),
  diag_formula("t=\\frac{\\bar R}{s_R/\\sqrt{N}}"),
  shiny::p("The classical statistic is evaluated against a t distribution with N − 1 degrees of freedom. The test is two-sided."),
  shiny::h4("AR(1) adjustment"),
  diag_formula("N_{\\mathrm{eff}}=N\\frac{1-\\hat\\rho_1}{1+\\hat\\rho_1},\\qquad t_{\\mathrm{adj}}=\\frac{\\bar R}{s_R/\\sqrt{N_{\\mathrm{eff}}}}"),
  shiny::p("The AR(1) adjustment estimates lag-one autocorrelation rho and uses effective N = N × (1 − rho) / (1 + rho). The adjusted standard error is SD / square root of effective N; the reference implementation convention uses effective N as t degrees of freedom. Negative rho may yield effective N larger than N."),
  shiny::p("Positive serial dependence can make the classical test appear more precise than warranted. The AR(1) adjustment is approximate; it is not a general HAC correction and may be inadequate for seasonal dependence, overlapping annual growth or structural breaks. Small samples and low variation warrant caution."),
  shiny::p("A p-value below 0.05 is evidence against the specified null under its assumptions, not a quality threshold. Consider the size and distribution of revisions. These tests compare two supplied vintages, not a sequence of first releases against final truth."),
  shiny::p("Implementation: native R, numerically checked against rjd3revisions 1.4.1 in the tested domain. The OECD paper discusses HAC-based inference as a separate approach; it does not prescribe this exact AR(1) adjustment."),
  diag_reference_links())
diag_distribution_panel <- function(r,ns) {
  item <- r$results$descriptive_statistics
  unit <- if(r$measure=="level") "source units" else "percentage points"
  if(!diag_available(item)) return(shiny::div(class="rqm-section",
    shiny::h3("Revision distribution"),diag_unavailable(item),diag_distribution_help()))
  d <- item$value
  direction <- if(d["mean revision"]>0) "positive" else if(d["mean revision"]<0) "negative" else "zero"
  shares <- 100*d[c("% positive","% zero","% negative")]
  shiny::div(class="rqm-section",
    shiny::h3("Revision distribution"),
    shiny::p(class="rqm-definition","How are signed revisions distributed over the full diagnostic sample? Units: ",unit,"."),
    diag_distribution_help(),
    shiny::div(class="rqm-indicator-grid",
      diag_stat("Mean revision",diag_number(d["mean revision"]),"Signed average"),
      diag_stat("Median revision",diag_number(d["median"]),"Middle observation"),
      diag_stat("Standard deviation",diag_number(d["st.dev."]),"Dispersion around the mean")),
    shiny::fluidRow(
      shiny::column(8,plotly::plotlyOutput(ns("distribution_plot"),height="330px")),
      shiny::column(4,shiny::h4("Revision direction"),
        shiny::tags$div(class="rqm-diag-share-bar",role="img",
          "aria-label"=paste("Positive",diag_number(shares[1]),"percent; zero",
            diag_number(shares[2]),"percent; negative",diag_number(shares[3]),"percent"),
          lapply(seq_along(shares),function(i) shiny::tags$span(style=paste0(
            "width:",shares[i],"%;background:",c("#238a88","#cbd5e1","#477fb0")[i],";")))),
        lapply(seq_along(shares),function(i) shiny::p(class="rqm-diag-share-label",
          shiny::strong(c("Positive","Zero","Negative")[i])," — ",diag_number(shares[i]),"%")),
        shiny::p(class="rqm-muted",paste("Distinct observed revision values:",length(unique(r$sample$revision)))))),
    shiny::p(class="rqm-note",paste("The observed mean revision is",direction,
      "(Current minus Previous). This describes the sample, not a causal explanation or evidence of statistical significance.")),
    shiny::tags$details(class="rqm-glossary",shiny::tags$summary("Detailed descriptive statistics"),
      diag_table(c("N","Minimum","10th percentile","90th percentile","Maximum",
        "Mean absolute revision","Root mean square revision"),
        c(as.character(as.integer(d["N"])),vapply(d[c("min","q.10","q.90","max","mean absolute revision","root mean square revision")],diag_number,"")))))
}
diag_bias_panel <- function(r) {
  item <- r$results$bias
  if(!diag_available(item)) return(shiny::div(class="rqm-section",
    shiny::h3("Systematic bias"),diag_unavailable(item),
    shiny::p(class="rqm-muted","A test that cannot be computed is not evidence for or against bias."),diag_bias_help()))
  d <- item$value
  shiny::div(class="rqm-section",
    shiny::h3("Systematic bias"),
    shiny::p(class="rqm-definition","Tests whether the population mean revision differs from zero (two-sided)."),
    diag_bias_help(),
    shiny::fluidRow(
      shiny::column(6,diag_stat("Classical p-value",diag_p_number(d["pvalue"]),diag_bias_statement(d["pvalue"]))),
      shiny::column(6,diag_stat("AR(1)-adjusted p-value",diag_p_number(d["pvalue.adjusted"]),diag_bias_statement(d["pvalue.adjusted"])))),
    shiny::p(class="rqm-definition",shiny::strong("Lag-1 autocorrelation: "),diag_number(d["ar(1)"]),
      "  ·  ",shiny::strong("Effective N: "),diag_number(attr(d,"effective_n")),
      "  ·  Actual N: ",as.character(as.integer(d["N"]))),
    shiny::div(class="rqm-note","The classical test assumes independent observations; the adjustment uses an approximate AR(1) dependence model, not a general correction for serial correlation. Failure to reject is not proof of no bias. Statistical significance does not establish operational importance."),
    shiny::tags$details(class="rqm-glossary",shiny::tags$summary("Test statistics and assumptions"),
      diag_table(c("Mean revision","Classical standard error","Classical t statistic",
        "Adjusted standard error","Adjusted t statistic","Adjusted degrees of freedom"),
        c(vapply(d[c("estimate","stderr","tstat","stderr.adjusted","tstat.adjusted")],diag_number,""),
          diag_number(attr(d,"adjusted_df")))),
      shiny::p("The adjustment uses N × (1 − rho) / (1 + rho) as effective N and as adjusted t degrees of freedom, following the validated reference convention. Effective N is not an actual observation count.")))
}

# Explicit histogram counts keep the plotted sample auditable.
diag_histogram_data <- function(x) {
  stopifnot(length(x)>0L,all(is.finite(x)))
  breaks <- if(length(unique(x))==1L) {
    h <- max(abs(x[1])*0.01,1e-8)
    c(x[1]-h,x[1]+h)
  } else "Sturges"
  h <- graphics::hist(x,breaks=breaks,plot=FALSE)
  data.frame(left=head(h$breaks,-1L),right=tail(h$breaks,-1L),
    midpoint=h$mids,width=diff(h$breaks),count=h$counts)
}
diag_distribution_plotly <- function(r) {
  x <- r$sample$revision
  z <- diag_histogram_data(x)
  unit <- if(r$measure=="level") "source units" else "percentage points"
  tip <- paste0("Bin: ",vapply(z$left,diag_number,"")," to ",
    vapply(z$right,diag_number,"")," (",unit,")",
    "<br>Observations: ",z$count,"<br>Share: ",sprintf("%.1f%%",100*z$count/length(x)))
  p <- plotly::plot_ly(x=z$midpoint,y=z$count,width=z$width*.94,
    type="bar",name="Revision frequency",marker=list(color="#477fb0",
      line=list(color="#315d85",width=.5)),hovertext=tip,hoverinfo="text")
  ymax <- max(z$count)*1.08
  p <- plotly::add_trace(p,x=c(0,0),y=c(0,ymax),type="scatter",mode="lines",
    name="Zero",line=list(color="#526174",dash="dash",width=2),inherit=FALSE,
    hoverinfo="skip")
  p <- plotly::add_trace(p,x=rep(mean(x),2),y=c(0,ymax),type="scatter",mode="lines",
    name="Mean",line=list(color="#bd893c",width=2.5),inherit=FALSE,
    hoverinfo="skip")
  p <- plotly::layout(p,hovermode="closest",dragmode="zoom",bargap=.06,
    margin=list(l=60,r=22,b=55,t=45),paper_bgcolor="#ffffff",plot_bgcolor="#ffffff",
    font=list(family="Arial, sans-serif",size=13,color="#31445b"),
    legend=list(orientation="h",x=0,y=1.15),
    xaxis=list(title=paste0("Revision (",unit,")"),zeroline=FALSE,gridcolor="#ebf0f5"),
    yaxis=list(title="Observations",rangemode="tozero",gridcolor="#ebf0f5"))
  plotly::config(p,displaylogo=FALSE,responsive=TRUE,
    modeBarButtonsToRemove=c("lasso2d","select2d","autoScale2d"))
}

# M5.5c: measure-specific panels; no model fitting in presentation code.
diag_theil_statement <- function(value,method) {
  if(length(value)!=1L || !is.finite(value)) return("Interpretation unavailable.")
  if(method=="theil") {
    if(value==0) return("No discrepancy between the paired vintages.")
    return("Smaller values indicate smaller discrepancies relative to vintage scale; there is no universal acceptance threshold.")
  }
  if(value<1) "Scaled revision errors are smaller than the Current-change benchmark."
  else if(value>1) "Scaled revision errors exceed the Current-change benchmark."
  else "Scaled revision errors equal the Current-change benchmark."
}
diag_theil_panel <- function(r) {
  if(!identical(r$measure,"level")) return(NULL)
  card <- function(method,label,definition) {
    item <- r$results[[method]]
    shiny::column(6,if(diag_available(item))
      shiny::tagList(diag_stat(label,diag_theil_number(item$value),definition),
        shiny::p(class="rqm-muted",diag_theil_statement(item$value,method)),
        shiny::p(class="rqm-muted",paste("Comparison terms:",item$n_comparisons)))
      else shiny::tagList(diag_stat(label,"Unavailable",definition),diag_unavailable(item)))
  }
  shiny::div(class="rqm-section",
    shiny::h3("Relative revision magnitude"),
    shiny::p(class="rqm-definition","Compare revisions with the scale of the vintages and with changes in Current levels."),
    diag_method_help(
      shiny::h4("Definition"),
      shiny::p("Let P and C denote Previous and Current levels, and R denote Current minus Previous."),
      diag_formula("U_1=\\frac{\\sqrt{\\sum_{t=1}^{N}R_t^2}}{\\sqrt{\\sum_{t=1}^{N}P_t^2}+\\sqrt{\\sum_{t=1}^{N}C_t^2}}"),
      shiny::p("U1 is dimensionless and lies between zero and one when defined."),
      diag_formula("U_2=\\sqrt{\\frac{\\sum_{t=2}^{N}(R_t/C_{t-1})^2}{\\sum_{t=2}^{N}((C_t-C_{t-1})/C_{t-1})^2}}"),
      shiny::p("U2 uses the same N−1 consecutive pairs in both sums and the Current-change benchmark, not final truth."),
      shiny::h4("Interpretation and limitations"),
      shiny::p("U1 = 0 indicates identical nonzero-scale vintages. For U2, one indicates equality with the stated benchmark, not an acceptance threshold. Near-zero lagged Current values can dominate U2. A zero lagged Current value or a zero benchmark makes U2 unavailable. Neither statistic is a test of bias or forecast accuracy."),
      diag_reference_links()),
    shiny::fluidRow(card("theil","Theil U1","Normalised discrepancy · range 0–1"),
      card("theil2","Theil U2","Relative to Current-change benchmark · reference 1")),
    shiny::p(class="rqm-note","These coefficients describe relative revision magnitude. They do not determine whether the revisions are acceptable for a particular statistical product."))
}
diag_efficiency_statement <- function(p) {
  if(length(p)!=1L || !is.finite(p)) return("Inference unavailable.")
  if(p<.05) "Rejects the individual zero-coefficient null at 5%."
  else "Does not reject the individual zero-coefficient null at 5%."
}
diag_efficiency_coordinates <- function(r) {
  s <- r$sample
  d <- r$results$efficiencyModel1$value
  bounds <- range(s$previous)
  list(points=data.frame(period=s$data$period,previous=s$previous,revision=s$revision),
    line=data.frame(previous=bounds,revision=unname(d["intercept.estimate"]+d["slope.estimate"]*bounds)))
}
diag_efficiency_plotly <- function(r) {
  z <- diag_efficiency_coordinates(r); d <- z$points; l <- z$line
  tag <- if(r$sample$frequency==12L) "M/M" else "Q/Q"
  tip <- paste0("<b>",htmltools::htmlEscape(d$period),"</b><br>Previous: ",
    vapply(d$previous,diag_number,""),"%<br>Revision: ",
    vapply(d$revision,diag_number,"")," pp")
  p <- plotly::plot_ly(x=d$previous,y=d$revision,type="scatter",mode="markers",
    name="Paired observations",marker=list(color="#477fb0",size=7,opacity=.72),
    hovertext=tip,hoverinfo="text")
  p <- plotly::add_trace(p,x=l$previous,y=l$revision,type="scatter",mode="lines",
    name="OLS fitted line",line=list(color="#bd893c",width=2.5),
    inherit=FALSE,hoverinfo="skip")
  p <- plotly::layout(p,hovermode="closest",dragmode="zoom",
    margin=list(l=65,r=22,b=60,t=45),paper_bgcolor="#ffffff",plot_bgcolor="#ffffff",
    font=list(family="Arial, sans-serif",size=13,color="#31445b"),
    legend=list(orientation="h",x=0,y=1.15),
    xaxis=list(title=paste0("Previous ",tag," growth (%)"),gridcolor="#ebf0f5",zeroline=TRUE,zerolinecolor="#8192a5"),
    yaxis=list(title="Revision (percentage points)",gridcolor="#ebf0f5",zeroline=TRUE,zerolinecolor="#8192a5"))
  plotly::config(p,displaylogo=FALSE,responsive=TRUE,
    modeBarButtonsToRemove=c("lasso2d","select2d","autoScale2d"))
}
diag_efficiency_panel <- function(r,ns) {
  if(!identical(r$measure,"short")) return(NULL)
  item <- r$results$efficiencyModel1
  help <- diag_method_help(
    shiny::h4("Definition"),
    diag_formula("R_t=\\alpha+\\beta P_t+\\varepsilon_t"),
    shiny::p("P is Previous short-period growth (%) and R is Current minus Previous growth (percentage points). The model is estimated by ordinary least squares."),
    diag_formula("H_{0,\\alpha}:\\alpha=0,\\qquad H_{0,\\beta}:\\beta=0"),
    shiny::h4("Interpretation"),
    shiny::p("The intercept describes fitted revision at zero Previous growth; the slope describes the fitted change in revision for a one percentage point increase in Previous growth. Each coefficient is tested separately against zero. These tests are not a joint test of efficiency. R-squared describes the fraction of sample revision variation explained by this linear model."),
    shiny::h4("Assumptions and limitations"),
    shiny::p("Classical coefficient inference depends on appropriate model specification and error assumptions. Serial dependence, changing variance, sparse revision variation and nonstationarity may affect interpretation. With two supplied vintages, the analysis cannot establish efficiency relative to final truth or the full information set. For calendar-adjusted or unverified components, short-period growth may still contain seasonality."),
    diag_reference_links())
  if(!diag_available(item)) return(shiny::div(class="rqm-section",
    shiny::h3("Revision efficiency"),help,diag_unavailable(item)))
  d <- item$value
  rows <- lapply(c("intercept","slope"),function(k) shiny::tags$tr(
    shiny::tags$td(if(k=="intercept") "Intercept (α)" else "Slope (β)"),
    shiny::tags$td(diag_number(d[paste0(k,".estimate")])),
    shiny::tags$td(diag_number(d[paste0(k,".stderr")])),
    shiny::tags$td(diag_p_number(d[paste0(k,".pvalue")])),
    shiny::tags$td(diag_efficiency_statement(d[paste0(k,".pvalue")]))))
  shiny::div(class="rqm-section",
    shiny::h3("Revision efficiency"),
    shiny::p(class="rqm-definition","Are short-period growth revisions linearly associated with previous growth estimates?"),
    help,plotly::plotlyOutput(ns("efficiency_plot"),height="350px"),
    shiny::div(class="rqm-table-scroll",shiny::tags$table(class="table table-striped",
      shiny::tags$thead(shiny::tags$tr(lapply(c("Parameter","Estimate","Std. error","p-value","Individual test"),shiny::tags$th))),
      shiny::tags$tbody(rows))),
    shiny::p(class="rqm-muted",paste("R-squared:",diag_number(d["R2"])," · N:",as.integer(d["N"]),
      " · Distinct revision values:",length(unique(r$sample$revision)))),
    shiny::p(class="rqm-note","These are conventional OLS coefficient tests, conditional on model assumptions. Failure to reject does not prove efficiency. Statistical association does not establish causality or operational importance."),
    shiny::tags$details(class="rqm-glossary",shiny::tags$summary("Additional regression statistics"),
      diag_table(c("Overall F statistic","Residual skewness","Residual excess kurtosis"),
        vapply(d[c("F","skewness","kurtosis")],diag_number,"")),
      shiny::p("The overall F statistic is shown for technical reference; no additional decision rule is applied.")))
}

# M5.5d: interpret stored supporting diagnostics; never refit.
diag_assumption_statement <- function(p, alternative) {
  if(length(p)!=1L || !is.finite(p)) return("Inference unavailable.")
  if(p<.05) paste("Evidence of",alternative,"at 5%, under test assumptions.")
  else "Null not rejected at 5%; assumption not established."
}
diag_adf_statement <- function(statistic, critical) {
  if(length(statistic)!=1L || length(critical)!=1L ||
     !is.finite(statistic) || !is.finite(critical)) return("Inference unavailable.")
  if(statistic<critical) "Unit-root null rejected at 5%."
  else "Unit-root null not rejected at 5%."
}
diag_support_rows <- function(r) {
  reg <- r$results$efficiencyModel1
  bg <- r$results$bg
  make <- function(label, statistic, p, alternative, reason="") {
    data.frame(label=label,statistic=diag_number(statistic),p=as.numeric(p),
      interpretation=if(nzchar(reason)) reason else diag_assumption_statement(p,alternative),
      stringsAsFactors=FALSE)
  }
  from_reg <- function(prefix,label,alternative) {
    if(!diag_available(reg)) return(make(label,NA_real_,NA_real_,alternative,
      "Regression diagnostics unavailable."))
    make(label,reg$value[paste0(prefix,".value")],
      reg$value[paste0(prefix,".pvalue")],alternative)
  }
  bgrow <- if(diag_available(bg)) make("Breusch–Godfrey F(1 lag)",
    bg$value$statistic,bg$value$p_value,"serial correlation through lag 1")
    else make("Breusch–Godfrey F(1 lag)",NA_real_,NA_real_,"serial correlation",
      if(is.null(bg)) "Not computed." else if(bg$status=="failed") "Calculation unavailable." else bg$reason)
  rbind(from_reg("JarqueBera","Jarque–Bera","departure from normality"),
    from_reg("BreuschPagan","Breusch–Pagan F","changing variance"),
    bgrow,from_reg("White","White","changing variance"),
    from_reg("arch","ARCH(1)","dependence in squared residuals"))
}
diag_adf_rows <- function(r) {
  do.call(rbind,lapply(c("Previous","Current"),function(vintage) {
    item <- r$results[[paste0("adf_",tolower(vintage))]]
    if(!diag_available(item)) return(data.frame(vintage=vintage,
      statistic=NA_real_,cv1=NA_real_,cv5=NA_real_,cv10=NA_real_,n=NA_integer_,
      interpretation=if(is.null(item)) "Not computed." else if(item$status=="failed")
        "Calculation unavailable." else item$reason))
    d <- item$value
    data.frame(vintage=vintage,statistic=d$statistic,cv1=unname(d$critical_values["1pct"]),
      cv5=unname(d$critical_values["5pct"]),cv10=unname(d$critical_values["10pct"]),
      n=d$n_regression,interpretation=diag_adf_statement(d$statistic,d$critical_values["5pct"]))
  }))
}
diag_support_table <- function(d) {
  shiny::div(class="rqm-table-scroll",shiny::tags$table(class="table table-striped",
    shiny::tags$thead(shiny::tags$tr(lapply(c("Diagnostic","Statistic","p-value","Interpretation"),shiny::tags$th))),
    shiny::tags$tbody(lapply(seq_len(nrow(d)),function(i) shiny::tags$tr(
      shiny::tags$td(d$label[i]),shiny::tags$td(d$statistic[i]),
      shiny::tags$td(diag_p_number(d$p[i])),shiny::tags$td(d$interpretation[i]))))))
}
diag_assumptions_panel <- function(r) {
  if(!identical(r$measure,"short")) return(NULL)
  d <- diag_support_rows(r); a <- diag_adf_rows(r)
  rejected <- sum(is.finite(d$p) & d$p<.05)
  unavailable <- sum(!is.finite(d$p))
  statement <- if(rejected>0L)
    "Some residual diagnostics reject their null hypotheses. Interpret conventional OLS inference with caution."
    else if(unavailable>0L) "Available tests do not reject, but some diagnostics are unavailable. Assumptions remain unverified."
    else "None of the displayed residual tests rejects at 5%. This does not establish that the assumptions hold."
  shiny::div(class="rqm-section",
    shiny::h3("Model assumptions & stationarity"),
    shiny::p(class="rqm-definition","Supporting diagnostics for interpreting the short-growth regression, not direct revision quality measures."),
    diag_method_help(
      shiny::h4("Residual diagnostics"),
      diag_formula("JB=\\frac{N-1}{6}\\left(G_1^2+\\frac{G_2^2}{4}\\right)"),
      shiny::p("Jarque–Bera uses the reference-compatible adjusted skewness G1 and excess kurtosis G2. Its null is normality. Breusch–Pagan uses an auxiliary squared-residual regression on Previous growth and an F statistic. White uses Previous growth and its square with an N times R-squared statistic. Their null is constant conditional variance under the respective specifications."),
      shiny::p("Breusch–Godfrey tests serial correlation through lag one using an auxiliary regression with lagged residuals, the F version and a trimmed sample. ARCH(1) tests dependence in squared residuals, not ordinary residual autocorrelation."),
      shiny::h4("Stationarity assessment"),
      diag_formula("\\Delta X_t=c+\\gamma X_{t-1}+\\phi_1\\Delta X_{t-1}+u_t"),
      diag_formula("H_0:\\gamma=0,\\qquad H_1:\\gamma<0"),
      shiny::p("ADF is applied separately to Previous and Current short-period growth, with intercept, no deterministic trend and one fixed lagged difference. The tau statistic uses nonstandard critical values, not ordinary t p-values. Rejection supports stationarity under the specification; non-rejection does not prove a unit root. Lag one is an MVP specification, not a universal optimal lag."),
      shiny::h4("Interpretation and limitations"),
      shiny::p("All displayed decisions use an individual 5% significance level. No multiple-testing adjustment, quality score or automatic model correction is applied. ADF and BG are supporting diagnostics implemented using established R packages, not replications of the entire reference unit-root battery."),
      diag_reference_links(),
      shiny::p("Software documentation: ",diag_source("lmtest::bgtest","https://cran.r-project.org/package=lmtest"),
        " · ",diag_source("urca::ur.df","https://cran.r-project.org/package=urca"))),
    shiny::h4("Residual diagnostics"),
    diag_support_table(d[1:3,,drop=FALSE]),
    shiny::p(class="rqm-note",statement,
      if(unavailable>0L) paste("Unavailable residual diagnostics:",unavailable,".") else ""),
    shiny::tags$details(class="rqm-glossary",shiny::tags$summary("Extended residual diagnostics"),
      diag_support_table(d[4:5,,drop=FALSE]),
      shiny::p("White and Breusch–Pagan have overlapping purposes. ARCH investigates a different form of temporal dependence.")),
    shiny::h4("Stationarity assessment"),
    shiny::p(class="rqm-muted","ADF · Intercept · Fixed lag 1 · Individual 5% decision"),
    shiny::div(class="rqm-table-scroll",shiny::tags$table(class="table table-striped",
      shiny::tags$thead(shiny::tags$tr(lapply(c("Vintage","ADF statistic","5% critical value","Regression N","Interpretation"),shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(a)),function(i) shiny::tags$tr(
        shiny::tags$td(a$vintage[i]),shiny::tags$td(diag_number(a$statistic[i])),
        shiny::tags$td(diag_number(a$cv5[i])),shiny::tags$td(if(is.na(a$n[i])) "Unavailable" else as.character(a$n[i])),
        shiny::tags$td(a$interpretation[i])))))),
    shiny::p(class="rqm-note","ADF is supporting context for regression interpretation. It does not classify revision quality or establish that the regression is valid."),
    shiny::tags$details(class="rqm-glossary",shiny::tags$summary("Additional ADF critical values"),
      diag_table(c("Previous — 1%","Previous — 10%","Current — 1%","Current — 10%"),
        vapply(c(a$cv1[1],a$cv10[1],a$cv1[2],a$cv10[2]),diag_number,""))))
}

diag_findings_panel <- function(r) {
  d <- diagnostic_summary(r)
  shiny::div(class="rqm-section",
    shiny::h3("Diagnostic summary"),
    shiny::p(class="rqm-definition",paste0("Selected-series assessment · ",
      if(is.finite(d$n)) paste0(as.integer(d$n)," observations · ") else "",
      "Individual tests at 5%")),
    shiny::div(class="rqm-summary-overall",
      shiny::strong("Overall assessment"),shiny::p(d$overall)),
    shiny::div(class="rqm-summary-metrics",
      diag_stat("Mean revision",diag_number(d$metrics["mean"]),d$unit),
      diag_stat("Mean absolute revision",diag_number(d$metrics["mar"]),d$unit),
      diag_stat("Downward revisions",if(is.finite(d$metrics["downward"]))
        sprintf("%.1f%%",100*d$metrics["downward"]) else "Unavailable","Share of eligible observations")),
    shiny::h4("Key findings"),
    lapply(seq_along(d$compact),function(i)
      shiny::div(class="rqm-finding-row",
        shiny::strong(names(d$compact)[i]),shiny::p(unname(d$compact[i])))),
    shiny::h4("Points for further review"),
    shiny::tags$ul(class="rqm-summary-review",lapply(d$review,shiny::tags$li)),
    shiny::p(class="rqm-muted","Rule-based interpretation of stored results. No automatic quality classification or model decision."))
}
