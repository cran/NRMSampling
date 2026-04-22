# ============================================================
# NRMSampling -- Package-level declarations and imports
# ============================================================

#' NRMSampling: Sampling Design and Estimation for Natural Resource Management
#'
#' Provides functions for probability and non-probability sampling design,
#' sample selection, and estimation tailored to natural resource management.
#'
#' @section Probability Sampling:
#' \code{\link{srs_sample}}, \code{\link{stratified_sample}},
#' \code{\link{systematic_sample}}, \code{\link{cluster_sample}},
#' \code{\link{pps_sample}}
#'
#' @section Non-Probability Sampling:
#' \code{\link{convenience_sample}}, \code{\link{purposive_sample}},
#' \code{\link{quota_sample}}
#'
#' @section Estimation:
#' \code{\link{estimate_mean}}, \code{\link{estimate_total}},
#' \code{\link{estimate_variance}}, \code{\link{estimate_se}},
#' \code{\link{estimate_ci}}, \code{\link{ratio_estimator}},
#' \code{\link{regression_estimator}}, \code{\link{ht_estimator}},
#' \code{\link{ht_variance}}, \code{\link{stratified_estimator}}
#'
#' @section NRM Utilities:
#' \code{\link{biomass_estimate}}, \code{\link{soil_loss_estimate}},
#' \code{\link{carbon_stock_estimate}}, \code{\link{plot_summary}},
#' \code{\link{sampling_efficiency}}
#'
#' @section Spatial Sampling:
#' \code{\link{to_sf_points}}, \code{\link{spatial_random_sample}},
#' \code{\link{spatial_systematic_sample}},
#' \code{\link{spatial_stratified_sample}},
#' \code{\link{spatial_cluster_sample}},
#' \code{\link{raster_stratified_sample}},
#' \code{\link{raster_pps_sample}},
#' \code{\link{extract_raster_values}},
#' \code{\link{spatial_biomass_estimate}},
#' \code{\link{plot_sampling}}, \code{\link{plot_sampling_gg}}
#'
#' @section Datasets:
#' \code{\link{sample_nrm}}, \code{\link{sample_spatial}}
#'
#' @references
#' Cochran, W.G. (1977). \emph{Sampling Techniques}, 3rd ed. Wiley.
#' Lohr, S.L. (2022). \emph{Sampling: Design and Analysis}, 3rd ed. CRC Press.
#'
#' @docType package
#' @name NRMSampling-package
#' @aliases NRMSampling
#'
#' @importFrom stats coef lm qt sd var
#' @importFrom utils head read.csv
#'
#' @note
#' \code{sample()}, \code{runif()}, \code{setNames()}, and \code{mean()}
#' are \code{base::} functions and must NOT be listed in
#' \code{importFrom(stats, ...)}. They are always available without
#' any import declaration.
"_PACKAGE"
