# Supporting diagnostics; experimental, not yet sourced by the application.
# Inputs must be finite, contiguous and calendar ordered. No gap compression.
# Package absence is an explicit status, not an adverse statistical finding.
native_bg <- function(previous, current, order = 1L) {
  z <- native_pair(previous, current, 4L)
  if (length(order) != 1L || !is.finite(order) || order < 1 ||
      order != floor(order) || length(z$p) <= 2 + 2*order)
    stop("Invalid BG order or insufficient sample", call. = FALSE)
  x <- z$p; y <- z$r
  fit <- stats::lm(y ~ x)
  if (fit$rank != 2L || max(abs(stats::residuals(fit))) <=
      .Machine$double.eps * max(abs(y)) * length(y))
    stop("Degenerate regression", call. = FALSE)
  if (!requireNamespace("lmtest", quietly = TRUE))
    return(list(status = "package_unavailable", package = "lmtest"))
  # Drop leading lagged-residual rows, do not fill them with zeros.
  result <- lmtest::bgtest(fit, order = as.integer(order), type = "F", fill = NA)
  if (any(!is.finite(c(result$statistic,result$parameter,result$p.value))))
    stop("Nonfinite BG result", call. = FALSE)
  list(status = "executed", statistic = unname(result$statistic),
    df = unname(result$parameter), p_value = result$p.value,
    n_input = length(y), n_auxiliary = length(y)-order,
    order = as.integer(order), type = "F",
    package = "lmtest", version = as.character(utils::packageVersion("lmtest")))
}

native_adf <- function(x, type = c("drift","none","trend"), lags = 1L) {
  type <- match.arg(type)
  x <- native_sample(x, 4L)
  if (length(lags) != 1L || !is.finite(lags) || lags < 0 ||
      lags != floor(lags) || length(x) <= 2*lags+4L)
    stop("Invalid ADF lag or insufficient sample", call. = FALSE)
  if (stats::sd(x) == 0) stop("Constant ADF sample", call. = FALSE)
  if (!requireNamespace("urca", quietly = TRUE))
    return(list(status = "package_unavailable", package = "urca"))
  fit <- urca::ur.df(x, type = type, lags = as.integer(lags), selectlags = "Fixed")
  tau <- switch(type, none = "tau1", drift = "tau2", trend = "tau3")
  statistic <- unname(fit@teststat[1,tau])
  critical <- fit@cval[tau,]
  if (any(!is.finite(c(statistic,critical))))
    stop("Nonfinite ADF result", call. = FALSE)
  list(status = "executed", statistic = statistic,
    critical_values = critical, n_input = length(x),
    n_regression = length(x)-lags-1L, type = type, lags = as.integer(lags),
    package = "urca", version = as.character(utils::packageVersion("urca")))
}
