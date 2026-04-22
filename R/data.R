# ============================================================
# NRMSampling -- Dataset documentation
# ============================================================

#' Simulated NRM Plot Dataset
#'
#' A synthetic dataset of 100 field plots representing a heterogeneous
#' natural resource management landscape with three strata and ten spatial
#' clusters.
#'
#' @format A data frame with 100 rows and 7 variables:
#' \describe{
#'   \item{\code{plot_id}}{Integer. Unique plot identifier (1--100).}
#'   \item{\code{biomass}}{Numeric. Aboveground biomass density (Mg/ha),
#'     drawn from Uniform(5, 50).}
#'   \item{\code{soil_loss}}{Numeric. Annual soil loss (Mg/ha/yr),
#'     drawn from Uniform(0.1, 10).}
#'   \item{\code{strata}}{Character. Land-use stratum: one of
#'     \code{"forest"}, \code{"agriculture"}, or \code{"grassland"}.}
#'   \item{\code{cluster}}{Integer. Spatial cluster identifier (1--10).}
#'   \item{\code{size}}{Numeric. Plot size measure used for PPS sampling
#'     (e.g., stand basal area), drawn from Uniform(1, 100).}
#'   \item{\code{carbon}}{Numeric. Estimated carbon stock (Mg C/ha),
#'     derived as \code{0.47 * biomass}.}
#' }
#'
#' @source Synthetic data generated in \code{data-raw/generate_datasets.R}.
#'
#' @examples
#' data(sample_nrm)
#' head(sample_nrm)
#' table(sample_nrm$strata)
#' summary(sample_nrm[, c("biomass", "soil_loss")])
#'
#' @docType data
#' @name sample_nrm
#' @keywords datasets
NULL


#' Simulated Spatial NRM Dataset
#'
#' A synthetic dataset of 100 geo-referenced field observations within a
#' one-degree tile (77--78 degrees E, 30--31 degrees N) representing a
#' Himalayan watershed zone.
#'
#' @format A data frame with 100 rows and 8 variables:
#' \describe{
#'   \item{\code{id}}{Integer. Observation identifier.}
#'   \item{\code{lon}}{Numeric. Longitude (decimal degrees, WGS 84).}
#'   \item{\code{lat}}{Numeric. Latitude (decimal degrees, WGS 84).}
#'   \item{\code{biomass}}{Numeric. Aboveground biomass (Mg/ha).}
#'   \item{\code{soil_loss}}{Numeric. Annual soil loss (Mg/ha/yr).}
#'   \item{\code{strata}}{Character. Land-use class: \code{"forest"} or
#'     \code{"agriculture"}.}
#'   \item{\code{cluster}}{Integer. Spatial cluster (1--5).}
#'   \item{\code{ndvi}}{Numeric. Synthetic NDVI value (0--1), correlated
#'     with biomass.}
#' }
#'
#' @source Synthetic data generated in \code{data-raw/generate_datasets.R}.
#'
#' @examples
#' data(sample_spatial)
#' head(sample_spatial)
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   pts <- to_sf_points(sample_spatial, lon = "lon", lat = "lat")
#'   plot(sf::st_geometry(pts))
#' }
#' }
#'
#' @docType data
#' @name sample_spatial
#' @keywords datasets
NULL
