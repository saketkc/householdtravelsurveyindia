#' Domain contrasts and Fay-Herriot small-area shrinkage
#'
#' `domain_contrast()` estimates, in each domain (for example each district),
#' the difference between the design-weighted means of `y` in group 1 and in
#' group 0 of a 0/1 variable, with a design-based standard error. The standard
#' error adds the two variances and leaves out their covariance. The two groups
#' share sample FSUs, so the covariance is usually positive and the standard
#' error is conservative.
#'
#' `fay_herriot()` fits the area-level model of Fay and Herriot (1979): each
#' direct estimate is the true area value plus sampling error with the known
#' variance `se^2`, and the true values vary around `X %*% beta` with variance
#' `A`. `A` is estimated by REML. The empirical Bayes (EB) estimate moves each
#' direct estimate towards the model by the factor `1 - gamma`, where
#' `gamma = A / (A + se^2)`: areas with large sampling error move most.
#' `eb_se` is the square root of the first two terms of the Prasad-Rao MSE
#' (the third term, for the uncertainty in `A`, is left out). Cochran's `Q`
#' tests `A = 0` (no true variation between areas).
#'
#' @param design A survey design from [nhts_design()].
#' @param y Name of the numeric variable.
#' @param domain Names of the domain columns, for example
#'   `c("state_code", "district")`.
#' @param group Name of a 0/1 column.
#' @param est,se Direct estimates and their standard errors (all `se > 0`).
#' @param X Optional matrix of area covariates. The default is an intercept
#'   only.
#' @return `domain_contrast()`: a data frame with the domain columns, `n0`,
#'   `n1` (sample sizes), `est` (group 1 minus group 0) and `se`.
#'   `fay_herriot()`: a list with `estimates` (a data frame of `eb`, `eb_se`
#'   and `gamma`, in the order of `est`), `A`, `beta`, `beta_se`, `Q`, `df` and
#'   `p_value`.
#' @references Fay, R. E. and Herriot, R. A. (1979). Estimates of income for
#'   small places: an application of James-Stein procedures to census data.
#'   Journal of the American Statistical Association, 74, 269-277.
#'   \doi{10.1080/01621459.1979.10482505}
#' @export
#' @examples
#' set.seed(1)
#' truth <- rnorm(40, 5, 2)
#' se <- runif(40, 0.5, 4)
#' fh <- fay_herriot(truth + rnorm(40, 0, se), se)
#' fh$A
#' head(fh$estimates)
#'
#' \donttest{
#' if (requireNamespace("survey", quietly = TRUE)) {
#'   old <- options(survey.lonely.psu = "adjust")
#'   per <- nhts_read("persons", nhts_example())
#'   per$female <- as.integer(per$gender == "female")
#'   per$licence <- as.numeric(per$driving_licence %in% "yes")
#'   domain_contrast(nhts_design(per), "licence", "sector", "female")
#'   options(old)
#' }
#' }
domain_contrast <- function(design, y, domain, group) {
  if (!requireNamespace("survey", quietly = TRUE)) {
    stop("Package `survey` is required for domain_contrast().", call. = FALSE)
  }
  d <- design$variables
  .check_cols(d, c(y, domain, group))
  if (!all(d[[group]] %in% c(0, 1))) stop("`", group, "` must be 0 or 1.", call. = FALSE)
  by <- c(domain, group)
  b <- as.data.frame(survey::svyby(stats::reformulate(y), stats::reformulate(by), design,
                                   survey::svymean, na.rm = TRUE))
  ok <- !is.na(d[[y]])
  n <- stats::aggregate(list(n = rep(1L, sum(ok))), d[ok, by, drop = FALSE], sum)
  b <- merge(b, n, by = by)
  m <- merge(b[b[[group]] == 0, ], b[b[[group]] == 1, ], by = domain, suffixes = c("0", "1"))
  out <- data.frame(m[domain], n0 = m$n0, n1 = m$n1,
                    est = m[[paste0(y, "1")]] - m[[paste0(y, "0")]],
                    se = sqrt(m$se0^2 + m$se1^2))
  rownames(out) <- NULL
  out
}

#' @rdname domain_contrast
#' @export
fay_herriot <- function(est, se, X = NULL) {
  stopifnot(is.numeric(est), length(est) == length(se), !anyNA(est), !anyNA(se), all(se > 0))
  D <- se^2
  X <- if (is.null(X)) matrix(1, length(est), 1) else as.matrix(X)
  gls <- function(A) {
    V <- A + D
    XtVX <- crossprod(X, X / V)
    beta <- solve(XtVX, crossprod(X / V, est))
    list(V = V, XtVX = XtVX, beta = drop(beta), fit = drop(X %*% beta))
  }
  reml <- function(log_A) {
    g <- gls(exp(log_A))
    0.5 * (sum(log(g$V)) + as.numeric(determinant(g$XtVX)$modulus) + sum((est - g$fit)^2 / g$V))
  }
  scale <- max(stats::var(est), max(D))
  A <- exp(stats::optimize(reml, log(scale) + c(-20, 5))$minimum)
  if (reml(log(scale) - 20) <= reml(log(A))) A <- 0
  g <- gls(A)
  gamma <- A / g$V
  lev <- rowSums((X %*% solve(g$XtVX)) * X)
  g0 <- gls(0)
  q <- sum((est - g0$fit)^2 / D)
  df <- length(est) - ncol(X)
  list(estimates = data.frame(eb = gamma * est + (1 - gamma) * g$fit,
                              eb_se = sqrt(gamma * D + (1 - gamma)^2 * lev),
                              gamma = gamma),
       A = A, beta = g$beta, beta_se = sqrt(diag(solve(g$XtVX))), Q = q, df = df,
       p_value = stats::pchisq(q, df, lower.tail = FALSE))
}
