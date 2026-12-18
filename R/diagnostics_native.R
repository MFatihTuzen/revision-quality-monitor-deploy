# M5 experimental native diagnostics; not yet wired into Shiny.
# Established formulas, independently expressed in base R/stats.
# Reference: https://rjdverse.github.io/rjd3revisions/articles/rjd3revisions.html
# Input must already be an eligible finite sample in calendar order.
native_sample <- function(x, minimum = 1L) {
  if (!is.numeric(x) || length(x) < minimum || any(!is.finite(x)))
    stop("Insufficient or nonfinite diagnostic sample", call. = FALSE)
  as.numeric(x)
}
native_pair <- function(previous, current, minimum = 1L) {
  p <- native_sample(previous, minimum)
  c <- native_sample(current, minimum)
  if (length(p) != length(c)) stop("Unequal paired samples", call. = FALSE)
  list(p = p, c = c, r = native_sample(c - p, minimum))
}
native_descriptive <- function(revision) {
  r <- native_sample(revision)
  q <- stats::quantile(r, c(.1, .5, .9), type = 7, names = FALSE)
  c("N" = length(r), "mean revision" = mean(r), "st.dev." = stats::sd(r),
    "min" = min(r), "q.10" = q[1], "median" = q[2], "q.90" = q[3],
    "max" = max(r), "% positive" = mean(r > 0), "% zero" = mean(r == 0),
    "% negative" = mean(r < 0), "mean absolute revision" = mean(abs(r)),
    "root mean square revision" = sqrt(mean(r^2)))
}
native_theil_u1 <- function(previous, current) {
  z <- native_pair(previous, current)
  # Scaling avoids squaring unnecessarily large original units.
  scale <- max(abs(c(z$p, z$c)))
  if (scale == 0) stop("Zero U1 denominator", call. = FALSE)
  p <- z$p / scale; c <- z$c / scale
  sqrt(mean((z$r / scale)^2)) / (sqrt(mean(p^2)) + sqrt(mean(c^2)))
}
native_theil_u2 <- function(previous, current) {
  z <- native_pair(previous, current, 2L)
  lag <- head(z$c, -1L)
  if (any(lag == 0)) stop("Zero lagged Current denominator", call. = FALSE)
  a <- native_sample(z$r[-1L] / lag)
  b <- native_sample(diff(z$c) / lag)
  scale <- max(abs(c(a, b)))
  if (scale == 0 || all(b == 0)) stop("Zero U2 benchmark", call. = FALSE)
  out <- sqrt(sum((a / scale)^2) / sum((b / scale)^2))
  if (!is.finite(out)) stop("Nonfinite U2", call. = FALSE)
  out
}
native_bias <- function(revision) {
  r <- native_sample(revision, 3L)
  n <- length(r); m <- mean(r); s <- stats::sd(r)
  if (!is.finite(s) || s <= 0) stop("Degenerate revision variance", call. = FALSE)
  se <- s / sqrt(n); t <- m / se
  rho <- as.numeric(stats::acf(r, lag.max = 1L, plot = FALSE)$acf[2])
  if (!is.finite(rho) || abs(rho) >= 1) stop("Invalid AR(1) estimate", call. = FALSE)
  ne <- n * (1 - rho) / (1 + rho)
  sea <- s / sqrt(ne); ta <- m / sea
  if (any(!is.finite(c(se, t, ne, sea, ta))) || min(se, ne, sea) <= 0)
    stop("Nonfinite bias calculation", call. = FALSE)
  out <- c("N" = n, "estimate" = m, "stderr" = se, "tstat" = t,
    "pvalue" = 2 * stats::pt(-abs(t), df = n - 1),
    "ar(1)" = rho, "stderr.adjusted" = sea, "tstat.adjusted" = ta,
    "pvalue.adjusted" = 2 * stats::pt(-abs(ta), df = ne))
  attr(out, "effective_n") <- ne
  attr(out, "adjusted_df") <- ne
  out
}

# Experimental shared OLS diagnostics; input is a prevalidated contiguous pair.
native_regression <- function(previous, current,
                              model = c("efficiency", "slope_drift")) {
  model <- match.arg(model)
  z <- native_pair(previous, current, 4L)
  x <- z$p
  y <- if (model == "efficiency") z$r else z$c
  n <- length(x)
  if (length(unique(x)) < 3L || stats::sd(y) == 0)
    stop("Degenerate regression sample", call. = FALSE)
  fit <- stats::lm(y ~ x)
  if (fit$rank != 2L || stats::df.residual(fit) < 2L)
    stop("Rank-deficient regression", call. = FALSE)
  e <- stats::residuals(fit)
  if (max(abs(e)) <= .Machine$double.eps * max(abs(y)) * n)
    stop("Degenerate regression residuals", call. = FALSE)
  sm <- summary(fit)
  co <- sm$coefficients
  null <- if (model == "efficiency") 0 else 1
  ec <- e - mean(e)
  ec <- ec / max(abs(ec))
  m2 <- mean(ec^2)
  g1 <- mean(ec^3) / m2^(3/2)
  g2 <- mean(ec^4) / m2^2 - 3
  G1 <- sqrt(n * (n - 1)) / (n - 2) * g1
  G2 <- (n - 1) / ((n - 2) * (n - 3)) * ((n + 1) * g2 + 6)
  jb <- (n - 1) / 6 * (G1^2 + G2^2 / 4)
  e2 <- (e / max(abs(e)))^2
  aux <- function(fit, rank) {
    if (fit$rank != rank || stats::sd(fit$model[[1]]) == 0 ||
        stats::df.residual(fit) <= 0L)
      stop("Degenerate auxiliary regression", call. = FALSE)
    summary(fit)
  }
  bp <- aux(stats::lm(e2 ~ x), 2L)
  bf <- bp$fstatistic
  wh <- aux(stats::lm(e2 ~ x + I(x^2)), 3L)
  ar <- aux(stats::lm(e2[-1L] ~ e2[-n]), 2L)
  w <- n * wh$r.squared
  a <- (n - 1) * ar$r.squared
  out <- c("N" = n, "R2" = sm$r.squared, "F" = unname(sm$fstatistic["value"]),
    "intercept.estimate" = co[1,1], "intercept.stderr" = co[1,2],
    "intercept.pvalue" = 2 * stats::pt(-abs(co[1,1]/co[1,2]), df = n-2),
    "slope.estimate" = co[2,1], "slope.stderr" = co[2,2],
    "slope.pvalue" = 2 * stats::pt(-abs((co[2,1]-null)/co[2,2]), df = n-2),
    "skewness" = G1, "kurtosis" = G2,
    "JarqueBera.value" = jb, "JarqueBera.pvalue" = stats::pchisq(jb,2,lower.tail=FALSE),
    "BreuschPagan.R2" = bp$r.squared, "BreuschPagan.value" = unname(bf["value"]),
    "BreuschPagan.pvalue" = unname(stats::pf(bf["value"],bf["numdf"],bf["dendf"],lower.tail=FALSE)),
    "White.R2" = wh$r.squared, "White.value" = w,
    "White.pvalue" = stats::pchisq(w,2,lower.tail=FALSE),
    "arch.R2" = ar$r.squared, "arch.value" = a,
    "arch.pvalue" = stats::pchisq(a,1,lower.tail=FALSE))
  if (any(!is.finite(out))) stop("Nonfinite regression diagnostic", call. = FALSE)
  out
}
