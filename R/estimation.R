# ============================================================
# NRMSampling -- Estimation Functions
# ============================================================

#' Sample Mean
#'
#' Computes the sample mean of a numeric vector, ignoring missing values.
#'
#' @param y Numeric vector. Sample observations.
#'
#' @return Numeric scalar. The sample mean.
#'
#' @examples
#' data(sample_nrm)
#' srs <- srs_sample(sample_nrm, n = 30)
#' estimate_mean(srs$biomass)
#'
#' @export
estimate_mean <- function(y) {
  if (!is.numeric(y)) stop("'y' must be a numeric vector.")
  mean(y, na.rm = TRUE)
}


#' Population Total Estimator
#'
#' Estimates the population total by expanding the sample mean to the
#' full population size.
#'
#' @param y Numeric vector. Sample observations.
#' @param N Integer. Known population size (number of units).
#'
#' @return Numeric scalar. Estimated population total.
#'
#' @details
#' \deqn{\hat{Y} = N \bar{y}}
#'
#' @references
#' Cochran, W.G. (1977). \emph{Sampling Techniques}, 3rd ed.
#' John Wiley & Sons, New York.
#'
#' @examples
#' data(sample_nrm)
#' srs <- srs_sample(sample_nrm, n = 30)
#' estimate_total(srs$biomass, N = nrow(sample_nrm))
#'
#' @export
estimate_total <- function(y, N) {
  if (!is.numeric(y)) stop("'y' must be a numeric vector.")
  if (!is.numeric(N) || length(N) != 1 || N < 1)
    stop("'N' must be a single positive number.")
  mean(y, na.rm = TRUE) * N
}


#' Sample Variance
#'
#' Computes the unbiased sample variance of a numeric vector.
#'
#' @param y Numeric vector. Sample observations.
#'
#' @return Numeric scalar. The unbiased sample variance \eqn{s^2}.
#'
#' @examples
#' data(sample_nrm)
#' estimate_variance(sample_nrm$biomass)
#'
#' @export
estimate_variance <- function(y) {
  if (!is.numeric(y)) stop("'y' must be a numeric vector.")
  stats::var(y, na.rm = TRUE)
}


#' Standard Error of the Sample Mean
#'
#' Computes the estimated standard error of the sample mean under
#' simple random sampling without replacement (SRSWOR).
#'
#' @param y Numeric vector. Sample observations.
#' @param N Integer. Population size. If \code{NULL} (default), the
#'   finite-population correction (fpc) is omitted.
#'
#' @return Numeric scalar. Estimated standard error.
#'
#' @details
#' With fpc:
#' \deqn{SE(\bar{y}) = \sqrt{\frac{s^2}{n}\left(1 - \frac{n}{N}\right)}}
#' Without fpc:
#' \deqn{SE(\bar{y}) = \sqrt{\frac{s^2}{n}}}
#'
#' @examples
#' data(sample_nrm)
#' srs <- srs_sample(sample_nrm, n = 30)
#' estimate_se(srs$biomass, N = nrow(sample_nrm))
#'
#' @export
estimate_se <- function(y, N = NULL) {
  if (!is.numeric(y)) stop("'y' must be a numeric vector.")
  n   <- sum(!is.na(y))
  s2  <- stats::var(y, na.rm = TRUE)
  fpc <- if (!is.null(N)) (1 - n / N) else 1
  sqrt(s2 / n * fpc)
}


#' Confidence Interval for the Population Mean
#'
#' Computes a confidence interval for the population mean based on a
#' simple random sample, using the t-distribution.
#'
#' @param y Numeric vector. Sample observations.
#' @param N Integer. Population size. Used for the finite-population
#'   correction. Set to \code{NULL} to omit.
#' @param conf_level Numeric. Confidence level in (0, 1). Default 0.95.
#'
#' @return A named numeric vector with elements \code{mean},
#'   \code{lower}, and \code{upper}.
#'
#' @examples
#' data(sample_nrm)
#' srs <- srs_sample(sample_nrm, n = 30)
#' estimate_ci(srs$biomass, N = nrow(sample_nrm))
#'
#' @export
estimate_ci <- function(y, N = NULL, conf_level = 0.95) {
  if (!is.numeric(y)) stop("'y' must be a numeric vector.")
  if (conf_level <= 0 || conf_level >= 1)
    stop("'conf_level' must be in (0, 1).")
  n     <- sum(!is.na(y))
  ybar  <- mean(y, na.rm = TRUE)
  se    <- estimate_se(y, N)
  alpha <- 1 - conf_level
  t_val <- stats::qt(1 - alpha / 2, df = n - 1)
  c(mean  = ybar,
    lower = ybar - t_val * se,
    upper = ybar + t_val * se)
}


#' Ratio Estimator
#'
#' Estimates the population total or mean of a study variable \eqn{y}
#' using a correlated auxiliary variable \eqn{x} with a known population
#' total \eqn{X}.
#'
#' @param y Numeric vector. Sample values of the study variable.
#' @param x Numeric vector. Sample values of the auxiliary variable
#'   (same length as \code{y}).
#' @param X_total Numeric. Known population total of the auxiliary variable.
#'
#' @return Numeric scalar. Ratio estimate of the population total of
#'   \eqn{y}.
#'
#' @details
#' \deqn{\hat{R} = \frac{\sum y_i}{\sum x_i}, \qquad
#'       \hat{Y}_R = \hat{R} \cdot X}
#'
#' @references
#' Cochran, W.G. (1977). \emph{Sampling Techniques}, 3rd ed.
#' John Wiley & Sons, New York.
#'
#' @examples
#' data(sample_nrm)
#' srs <- srs_sample(sample_nrm, n = 30)
#' X_total <- sum(sample_nrm$size)
#' ratio_estimator(y = srs$biomass, x = srs$size, X_total = X_total)
#'
#' @export
ratio_estimator <- function(y, x, X_total) {
  if (!is.numeric(y) || !is.numeric(x))
    stop("'y' and 'x' must be numeric vectors.")
  if (length(y) != length(x))
    stop("'y' and 'x' must have the same length.")
  if (sum(x, na.rm = TRUE) == 0)
    stop("Sum of 'x' is zero -- ratio estimator undefined.")
  R_hat <- sum(y, na.rm = TRUE) / sum(x, na.rm = TRUE)
  R_hat * X_total
}


#' Regression Estimator
#'
#' Provides a model-assisted estimate of the population mean of \eqn{y}
#' using a known population mean of the auxiliary variable \eqn{x}.
#'
#' @param y Numeric vector. Sample values of the study variable.
#' @param x Numeric vector. Sample values of the auxiliary variable.
#' @param X_mean Numeric. Known population mean of \eqn{x}.
#'
#' @return Numeric scalar. Regression estimate of the population mean.
#'
#' @details
#' \deqn{\hat{\bar{Y}}_{\text{reg}} = \bar{y} + \hat{\beta}(\bar{X} - \bar{x})}
#' where \eqn{\hat{\beta}} is the ordinary least-squares slope from
#' regressing \eqn{y} on \eqn{x}.
#'
#' @references
#' Sarndal, C.E., Swensson, B., and Wretman, J. (2003).
#' \emph{Model Assisted Survey Sampling}. Springer, New York.
#'
#' @examples
#' data(sample_nrm)
#' srs <- srs_sample(sample_nrm, n = 30)
#' X_mean <- mean(sample_nrm$size)
#' regression_estimator(y = srs$biomass, x = srs$size, X_mean = X_mean)
#'
#' @export
regression_estimator <- function(y, x, X_mean) {
  if (!is.numeric(y) || !is.numeric(x))
    stop("'y' and 'x' must be numeric vectors.")
  if (length(y) != length(x))
    stop("'y' and 'x' must have the same length.")
  keep <- !is.na(y) & !is.na(x)
  y    <- y[keep]; x <- x[keep]
  if (length(y) < 3)
    stop("At least 3 complete observations required for regression_estimator(). ",
         "Only ", length(y), " complete pair(s) found.")
  model <- stats::lm(y ~ x)
  beta  <- stats::coef(model)[2]
  mean(y) + beta * (X_mean - mean(x))
}


#' Horvitz-Thompson (HT) Estimator
#'
#' Provides a design-unbiased estimate of the population total for
#' unequal-probability sampling designs.
#'
#' @param y Numeric vector. Sample values of the study variable.
#' @param pi Numeric vector. First-order inclusion probabilities
#'   (same length as \code{y}). All values must be in (0, 1].
#'
#' @return Numeric scalar. HT estimate of the population total.
#'
#' @details
#' \deqn{\hat{Y}_{HT} = \sum_{i \in s} \frac{y_i}{\pi_i}}
#'
#' @references
#' Horvitz, D.G. and Thompson, D.J. (1952). A generalization of sampling
#' without replacement from a finite universe.
#' \emph{Journal of the American Statistical Association},
#' 47(260), 663--685.
#'
#' @examples
#' data(sample_nrm)
#' pps <- pps_sample(sample_nrm, size_var = "size", n = 20)
#' pi_i <- pps$.inclusion_prob
#' ht_estimator(pps$biomass, pi = pi_i)
#'
#' @export
ht_estimator <- function(y, pi) {
  if (!is.numeric(y) || !is.numeric(pi))
    stop("'y' and 'pi' must be numeric vectors.")
  if (length(y) != length(pi))
    stop("'y' and 'pi' must have the same length.")
  if (any(pi <= 0 | pi > 1, na.rm = TRUE))
    stop("All 'pi' values must be in (0, 1].")
  sum(y / pi, na.rm = TRUE)
}


#' Variance of the Horvitz-Thompson Estimator
#'
#' Estimates the variance of the Horvitz-Thompson total estimator using
#' the Sen-Yates-Grundy approximation for with-replacement PPS designs.
#'
#' @param y Numeric vector. Sample values of the study variable.
#' @param pi Numeric vector. First-order inclusion probabilities.
#'
#' @return Numeric scalar. Estimated variance of the HT total.
#'
#' @references
#' Yates, F. and Grundy, P.M. (1953). Selection without replacement from
#' within strata with probability proportional to size.
#' \emph{Journal of the Royal Statistical Society B}, 15, 253--261.
#'
#' @examples
#' data(sample_nrm)
#' pps <- pps_sample(sample_nrm, size_var = "size", n = 20)
#' ht_variance(pps$biomass, pps$.inclusion_prob)
#'
#' @export
ht_variance <- function(y, pi) {
  if (!is.numeric(y) || !is.numeric(pi))
    stop("'y' and 'pi' must be numeric vectors.")
  if (length(y) != length(pi))
    stop("'y' and 'pi' must have the same length.")
  n   <- length(y)
  z   <- y / pi
  # Approximation: V_hat = (n/(n-1)) * sum((z_i - z_bar)^2)
  (n / (n - 1)) * sum((z - mean(z))^2)
}


#' Stratified Mean Estimator
#'
#' Estimates the population mean from a stratified sample using
#' stratum weights (proportional to stratum size).
#'
#' @param y Numeric vector. Sample values of the study variable.
#' @param strata Character or factor vector. Stratum labels (same length
#'   as \code{y}).
#' @param N_h Named numeric vector. Population stratum sizes; names must
#'   match unique values of \code{strata}.
#'
#' @return Numeric scalar. Estimated population mean.
#'
#' @details
#' \deqn{\hat{\bar{Y}}_{st} = \sum_h W_h \bar{y}_h, \qquad W_h = N_h / N}
#'
#' @references
#' Cochran, W.G. (1977). \emph{Sampling Techniques}, 3rd ed.
#' John Wiley & Sons, New York.
#'
#' @examples
#' data(sample_nrm)
#' st <- stratified_sample(sample_nrm, "strata", n_per_stratum = 5)
#' N_h <- table(sample_nrm$strata)
#' stratified_estimator(st$biomass, st$strata, N_h)
#'
#' @export
stratified_estimator <- function(y, strata, N_h) {
  if (!is.numeric(y)) stop("'y' must be a numeric vector.")
  if (length(y) != length(strata))
    stop("'y' and 'strata' must have the same length.")
  strata_levels <- unique(strata)
  if (!all(strata_levels %in% names(N_h)))
    stop("All stratum levels must appear in 'N_h'.")

  N     <- sum(N_h)
  means <- tapply(y, strata, mean, na.rm = TRUE)
  W_h   <- N_h[names(means)] / N
  sum(W_h * means, na.rm = TRUE)
}
