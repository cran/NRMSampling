# ============================================================
# NRMSampling -- Natural Resource Management Utility Functions
# ============================================================

#' Biomass Estimation from Field Plots
#'
#' Estimates total standing biomass over a landscape or management unit
#' from plot-level measurements.
#'
#' @param df A data frame of sampled plots.
#' @param biomass_var Character. Name of the column containing plot-level
#'   biomass density (e.g., Mg/ha or kg/plot).
#' @param area Numeric. Total area of the management unit (same units as
#'   the denominator of \code{biomass_var}). E.g., if \code{biomass_var}
#'   is in Mg/ha, \code{area} should be in ha.
#'
#' @return A named list with elements:
#' \describe{
#'   \item{\code{mean_biomass}}{Mean biomass density across sampled plots.}
#'   \item{\code{total_biomass}}{Estimated total biomass over the study area.}
#'   \item{\code{se}}{Standard error of the mean biomass density.}
#'   \item{\code{n}}{Number of plots used.}
#' }
#'
#' @references
#' Avery, T.E. and Burkhart, H.E. (2002). \emph{Forest Measurements},
#' 5th ed. McGraw-Hill, New York.
#'
#' @examples
#' data(sample_nrm)
#' srs <- srs_sample(sample_nrm, n = 30)
#' biomass_estimate(srs, biomass_var = "biomass", area = 1000)
#'
#' @export
biomass_estimate <- function(df, biomass_var, area) {
  if (!is.data.frame(df)) stop("'df' must be a data frame.")
  if (!biomass_var %in% names(df))
    stop(paste0("'", biomass_var, "' not found in data."))
  if (!is.numeric(area) || area <= 0)
    stop("'area' must be a positive number.")

  y    <- df[[biomass_var]]
  n    <- sum(!is.na(y))
  ybar <- mean(y, na.rm = TRUE)
  se   <- stats::sd(y, na.rm = TRUE) / sqrt(n)

  list(
    mean_biomass  = round(ybar, 4),
    total_biomass = round(ybar * area, 4),
    se            = round(se, 4),
    n             = n
  )
}


#' Soil Loss Estimation from Sample Plots
#'
#' Estimates mean and total soil loss from a set of erosion measurement
#' plots, with a standard error.
#'
#' @param df A data frame of sampled erosion plots.
#' @param loss_var Character. Name of the column containing plot-level
#'   soil loss measurements (e.g., Mg/ha/year).
#' @param area Numeric. Total catchment or management area.
#'
#' @return A named list with elements \code{mean_loss},
#'   \code{total_loss}, \code{se}, and \code{n}.
#'
#' @references
#' Wischmeier, W.H. and Smith, D.D. (1978). \emph{Predicting Rainfall
#' Erosion Losses}. USDA Agriculture Handbook 537.
#'
#' @examples
#' data(sample_nrm)
#' srs <- srs_sample(sample_nrm, n = 25)
#' soil_loss_estimate(srs, loss_var = "soil_loss", area = 500)
#'
#' @export
soil_loss_estimate <- function(df, loss_var, area) {
  if (!is.data.frame(df)) stop("'df' must be a data frame.")
  if (!loss_var %in% names(df))
    stop(paste0("'", loss_var, "' not found in data."))
  if (!is.numeric(area) || area <= 0)
    stop("'area' must be a positive number.")

  y    <- df[[loss_var]]
  n    <- sum(!is.na(y))
  ybar <- mean(y, na.rm = TRUE)
  se   <- stats::sd(y, na.rm = TRUE) / sqrt(n)

  list(
    mean_loss  = round(ybar, 4),
    total_loss = round(ybar * area, 4),
    se         = round(se, 4),
    n          = n
  )
}


#' Carbon Stock Estimation
#'
#' Converts a biomass estimate to carbon stock using a biomass-to-carbon
#' conversion factor.
#'
#' @param df A data frame of sampled plots.
#' @param biomass_var Character. Name of the biomass density column.
#' @param area Numeric. Total study area.
#' @param carbon_fraction Numeric. Fraction of biomass that is carbon.
#'   Default 0.47 (IPCC default for tropical forests).
#'
#' @return A named list with elements \code{total_biomass},
#'   \code{total_carbon}, \code{carbon_fraction}, and \code{n}.
#'
#' @references
#' IPCC (2006). \emph{IPCC Guidelines for National Greenhouse Gas
#' Inventories, Volume 4: Agriculture, Forestry and Other Land Use}.
#' IGES, Hayama, Japan.
#'
#' @examples
#' data(sample_nrm)
#' srs <- srs_sample(sample_nrm, n = 30)
#' carbon_stock_estimate(srs, biomass_var = "biomass", area = 1000)
#'
#' @export
carbon_stock_estimate <- function(df, biomass_var, area,
                                  carbon_fraction = 0.47) {
  if (!is.data.frame(df)) stop("'df' must be a data frame.")
  if (!biomass_var %in% names(df))
    stop(paste0("'", biomass_var, "' not found in data."))
  if (carbon_fraction <= 0 || carbon_fraction >= 1)
    stop("'carbon_fraction' must be in (0, 1).")

  bio  <- biomass_estimate(df, biomass_var, area)
  list(
    total_biomass  = bio$total_biomass,
    total_carbon   = round(bio$total_biomass * carbon_fraction, 4),
    carbon_fraction = carbon_fraction,
    n              = bio$n
  )
}


#' Summary Statistics for a Sampled NRM Plot Dataset
#'
#' Returns a concise summary table of key variables from a sample,
#' including means, standard deviations, and sample sizes.
#'
#' @param df A data frame (sample or population).
#' @param vars Character vector. Names of numeric columns to summarise.
#'   If \code{NULL} (default), all numeric columns are included.
#'
#' @return A data frame with columns \code{variable}, \code{n},
#'   \code{mean}, \code{sd}, \code{min}, and \code{max}.
#'
#' @examples
#' data(sample_nrm)
#' srs <- srs_sample(sample_nrm, n = 30)
#' plot_summary(srs, vars = c("biomass", "soil_loss"))
#'
#' @export
plot_summary <- function(df, vars = NULL) {
  if (!is.data.frame(df)) stop("'df' must be a data frame.")

  if (is.null(vars)) {
    vars <- names(df)[vapply(df, is.numeric, logical(1))]
  } else {
    missing_vars <- setdiff(vars, names(df))
    if (length(missing_vars) > 0)
      stop("Column(s) not found: ", paste(missing_vars, collapse = ", "))
  }

  do.call(rbind, lapply(vars, function(v) {
    x <- df[[v]]
    x <- x[!is.na(x)]
    data.frame(
      variable = v,
      n        = length(x),
      mean     = round(mean(x), 4),
      sd       = round(stats::sd(x), 4),
      min      = round(min(x), 4),
      max      = round(max(x), 4),
      stringsAsFactors = FALSE
    )
  }))
}


#' Sampling Efficiency Comparison
#'
#' Computes the relative efficiency (RE) of two sampling designs by
#' comparing their estimated variances of the mean. RE > 1 indicates
#' Design 2 is more efficient than Design 1.
#'
#' @param y1 Numeric vector. Sample from Design 1.
#' @param y2 Numeric vector. Sample from Design 2.
#' @param N Integer. Population size (for fpc). Set \code{NULL} to omit.
#'
#' @return A named numeric vector with \code{var_design1},
#'   \code{var_design2}, and \code{relative_efficiency}
#'   (var1 / var2).
#'
#' @examples
#' data(sample_nrm)
#' srs1 <- srs_sample(sample_nrm, n = 20)
#' srs2 <- srs_sample(sample_nrm, n = 30)
#' sampling_efficiency(srs1$biomass, srs2$biomass, N = 100)
#'
#' @export
sampling_efficiency <- function(y1, y2, N = NULL) {
  if (!is.numeric(y1) || !is.numeric(y2))
    stop("'y1' and 'y2' must be numeric vectors.")
  v1 <- estimate_se(y1, N)^2
  v2 <- estimate_se(y2, N)^2
  c(var_design1          = round(v1, 6),
    var_design2          = round(v2, 6),
    relative_efficiency  = round(v1 / v2, 4))
}
