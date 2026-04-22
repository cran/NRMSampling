# ============================================================
# NRMSampling -- Spatial Sampling Functions (sf / terra)
# ============================================================
# All spatial functions require the 'sf' and/or 'terra' packages.
# These are listed in Suggests, so we check availability at runtime
# and give informative errors if not installed.
# ============================================================

.check_sf <- function(fn = sys.call(-1L)[[1L]]) {
  if (!requireNamespace("sf", quietly = TRUE))
    stop(fn, "() requires the 'sf' package. ",
         "Install with: install.packages('sf')", call. = FALSE)
}

.check_terra <- function(fn = sys.call(-1L)[[1L]]) {
  if (!requireNamespace("terra", quietly = TRUE))
    stop(fn, "() requires the 'terra' package. ",
         "Install with: install.packages('terra')", call. = FALSE)
}

.check_ggplot2 <- function(fn = sys.call(-1L)[[1L]]) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop(fn, "() requires the 'ggplot2' package. ",
         "Install with: install.packages('ggplot2')", call. = FALSE)
}


#' Convert a Data Frame to an sf Point Object
#'
#' Creates an \code{sf} simple-features point object from longitude and
#' latitude columns in a data frame.
#'
#' @param data A data frame containing coordinate columns.
#' @param lon Character. Name of the longitude column.
#' @param lat Character. Name of the latitude column.
#' @param crs Integer or character. Coordinate reference system as an EPSG
#'   code or PROJ string. Default \code{4326} (WGS 84 geographic).
#'
#' @return An \code{sf} object with a POINT geometry column.
#'
#' @details
#' Requires the \pkg{sf} package.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   data(sample_spatial)
#'   pts <- to_sf_points(sample_spatial, lon = "lon", lat = "lat")
#'   print(pts)
#' }
#' }
#'
#' @export
to_sf_points <- function(data, lon, lat, crs = 4326) {
  .check_sf()
  if (!is.data.frame(data)) stop("'data' must be a data frame.")
  if (!lon %in% names(data)) stop(paste0("'", lon, "' not found in data."))
  if (!lat %in% names(data)) stop(paste0("'", lat, "' not found in data."))
  sf::st_as_sf(data, coords = c(lon, lat), crs = crs)
}


#' Spatial Random Sampling within a Polygon
#'
#' Draws a random sample of points uniformly distributed within an
#' \code{sf} polygon or multipolygon geometry.
#'
#' @param polygon An \code{sf} or \code{sfc} object representing the
#'   sampling frame (polygon boundary).
#' @param n Integer. Number of random points to generate.
#'
#' @return An \code{sf} object of POINT geometries within \code{polygon}.
#'
#' @details
#' Requires the \pkg{sf} package. Points are drawn using
#' \code{sf::st_sample(..., type = "random")}.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   # Create a simple rectangular polygon for illustration
#'   bbox <- sf::st_as_sfc(sf::st_bbox(c(xmin=77, xmax=78,
#'                                        ymin=30, ymax=31),
#'                          crs = sf::st_crs(4326)))
#'   pts <- spatial_random_sample(bbox, n = 20)
#'   plot(sf::st_geometry(pts))
#' }
#' }
#'
#' @export
spatial_random_sample <- function(polygon, n) {
  .check_sf()
  n <- as.integer(n)
  if (n < 1) stop("'n' must be a positive integer.")
  pts <- sf::st_sample(polygon, size = n, type = "random")
  sf::st_sf(geometry = pts)
}


#' Systematic Grid Sampling within a Polygon
#'
#' Generates a systematic grid of points at a specified spacing within an
#' \code{sf} polygon, retaining only points that fall inside the boundary.
#'
#' @param polygon An \code{sf} or \code{sfc} polygon object.
#' @param spacing Numeric. Grid cell size in the units of the CRS
#'   (degrees for EPSG:4326, metres for projected CRS).
#'
#' @return An \code{sf} object of POINT geometries inside \code{polygon}.
#'
#' @details
#' Requires the \pkg{sf} package.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   bbox <- sf::st_as_sfc(sf::st_bbox(c(xmin=77, xmax=78,
#'                                        ymin=30, ymax=31),
#'                          crs = sf::st_crs(4326)))
#'   grid_pts <- spatial_systematic_sample(bbox, spacing = 0.1)
#'   plot(sf::st_geometry(grid_pts))
#' }
#' }
#'
#' @export
spatial_systematic_sample <- function(polygon, spacing) {
  .check_sf()
  if (!is.numeric(spacing) || spacing <= 0)
    stop("'spacing' must be a positive number.")
  grid <- sf::st_make_grid(polygon, cellsize = spacing, what = "centers")
  grid <- sf::st_sf(geometry = grid)
  suppressWarnings(sf::st_intersection(grid, polygon))
}


#' Stratified Spatial Sampling
#'
#' Selects a random sample of \code{n_per_stratum} features from each
#' stratum of an \code{sf} object.
#'
#' @param sf_data An \code{sf} object with a stratum attribute column.
#' @param strata_var Character. Name of the column defining strata.
#' @param n_per_stratum Integer or named integer vector. Sample size per
#'   stratum (see \code{\link{stratified_sample}} for details).
#'
#' @return An \code{sf} object with the selected features.
#'
#' @details
#' Requires the \pkg{sf} package.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   data(sample_spatial)
#'   pts_sf <- to_sf_points(sample_spatial, lon = "lon", lat = "lat")
#'   st_sp  <- spatial_stratified_sample(pts_sf, "strata", n_per_stratum = 5)
#'   table(st_sp$strata)
#' }
#' }
#'
#' @export
spatial_stratified_sample <- function(sf_data, strata_var, n_per_stratum) {
  .check_sf()
  if (!inherits(sf_data, "sf"))
    stop("'sf_data' must be an sf object.")
  if (!strata_var %in% names(sf_data))
    stop(paste0("'", strata_var, "' not found in sf_data."))

  strata_levels <- unique(sf_data[[strata_var]])
  if (length(n_per_stratum) == 1) {
    n_map <- stats::setNames(
      rep(as.integer(n_per_stratum), length(strata_levels)), strata_levels
    )
  } else {
    if (!all(strata_levels %in% names(n_per_stratum)))
      stop("'n_per_stratum' names must match all levels of 'strata_var'.")
    n_map <- n_per_stratum[as.character(strata_levels)]
  }

  parts <- lapply(strata_levels, function(s) {
    sub_sf <- sf_data[sf_data[[strata_var]] == s, ]
    ns     <- min(n_map[as.character(s)], nrow(sub_sf))
    idx    <- sample(seq_len(nrow(sub_sf)), ns, replace = FALSE)
    sub_sf[idx, ]
  })
  do.call(rbind, parts)
}


#' Spatial Cluster Sampling
#'
#' Randomly selects a number of spatial clusters (e.g., sub-watersheds,
#' administrative units) and returns all features within selected clusters.
#'
#' @param sf_data An \code{sf} object.
#' @param cluster_var Character. Name of the column identifying clusters.
#' @param n_clusters Integer. Number of clusters to select.
#'
#' @return An \code{sf} object containing features from the selected clusters.
#'
#' @details
#' Requires the \pkg{sf} package.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   data(sample_spatial)
#'   pts_sf <- to_sf_points(sample_spatial, lon = "lon", lat = "lat")
#'   cl_sp  <- spatial_cluster_sample(pts_sf, "cluster", n_clusters = 3)
#'   length(unique(cl_sp$cluster))
#' }
#' }
#'
#' @export
spatial_cluster_sample <- function(sf_data, cluster_var, n_clusters) {
  .check_sf()
  if (!inherits(sf_data, "sf"))
    stop("'sf_data' must be an sf object.")
  if (!cluster_var %in% names(sf_data))
    stop(paste0("'", cluster_var, "' not found in sf_data."))
  n_clusters <- as.integer(n_clusters)
  all_cl <- unique(sf_data[[cluster_var]])
  if (n_clusters > length(all_cl))
    stop("'n_clusters' exceeds the number of unique clusters.")
  chosen <- sample(all_cl, n_clusters, replace = FALSE)
  sf_data[sf_data[[cluster_var]] %in% chosen, ]
}


#' Raster-Stratified Spatial Sampling
#'
#' Samples a specified number of cells from a \code{SpatRaster} with
#' probability proportional to cell values, and returns their coordinates
#' as an \code{sf} point object.
#'
#' @param raster A \code{SpatRaster} object (from the \pkg{terra} package).
#' @param n Integer. Number of sample points.
#'
#' @return An \code{sf} POINT object with CRS taken from \code{raster}.
#'
#' @details
#' Requires both the \pkg{terra} and \pkg{sf} packages. Cells with
#' \code{NA} values are excluded from sampling.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("terra", quietly = TRUE) &&
#'     requireNamespace("sf", quietly = TRUE)) {
#'   r <- terra::rast(nrows = 20, ncols = 20, vals = runif(400, 1, 100))
#'   pts <- raster_stratified_sample(r, n = 15)
#'   plot(sf::st_geometry(pts))
#' }
#' }
#'
#' @export
raster_stratified_sample <- function(raster, n) {
  .check_terra(); .check_sf()
  if (!inherits(raster, "SpatRaster"))
    stop("'raster' must be a SpatRaster object from the terra package.")
  n <- as.integer(n)

  vals  <- as.numeric(terra::values(raster, mat = FALSE))
  valid <- which(!is.na(vals) & vals > 0)
  if (length(valid) < n)
    stop("Fewer valid cells than requested sample size 'n'.")
  probs        <- vals[valid] / sum(vals[valid])
  sampled_idx  <- valid[sample(seq_along(valid), n, prob = probs)]
  coords       <- terra::xyFromCell(raster, sampled_idx)
  sf::st_as_sf(
    as.data.frame(coords),
    coords = c("x", "y"),
    crs    = sf::st_crs(terra::crs(raster))
  )
}


#' Raster-Weighted PPS Spatial Sampling
#'
#' Selects sample points from a \code{SpatRaster} with probability
#' proportional to cell values (e.g., vegetation density, erosion risk).
#'
#' @param raster A \code{SpatRaster} object.
#' @param n Integer. Number of sample points.
#'
#' @return An \code{sf} POINT object.
#'
#' @details
#' Requires both the \pkg{terra} and \pkg{sf} packages.
#' Identical in behaviour to \code{\link{raster_stratified_sample}};
#' exposed as a separate function to match PPS nomenclature.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("terra", quietly = TRUE) &&
#'     requireNamespace("sf", quietly = TRUE)) {
#'   r <- terra::rast(nrows = 20, ncols = 20, vals = runif(400, 0, 1))
#'   pts <- raster_pps_sample(r, n = 10)
#' }
#' }
#'
#' @export
raster_pps_sample <- function(raster, n) {
  raster_stratified_sample(raster, n)
}


#' Extract Raster Values at Sample Points
#'
#' Extracts cell values from a \code{SpatRaster} at the locations of
#' \code{sf} point features, returning the results as a data frame.
#'
#' @param raster A \code{SpatRaster} object.
#' @param points_sf An \code{sf} POINT object. Must have a compatible CRS
#'   with \code{raster}.
#'
#' @return A data frame with one row per point and one column per raster
#'   layer.
#'
#' @details
#' Requires both the \pkg{terra} and \pkg{sf} packages. The CRS of
#' \code{points_sf} is reprojected to match \code{raster} if needed.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("terra", quietly = TRUE) &&
#'     requireNamespace("sf", quietly = TRUE)) {
#'   r    <- terra::rast(nrows=20, ncols=20, vals=runif(400))
#'   bbox <- sf::st_as_sfc(sf::st_bbox(terra::ext(r)))
#'   pts  <- spatial_random_sample(bbox, n = 10)
#'   sf::st_crs(pts) <- sf::st_crs(terra::crs(r))
#'   extract_raster_values(r, pts)
#' }
#' }
#'
#' @export
extract_raster_values <- function(raster, points_sf) {
  .check_terra(); .check_sf()
  if (!inherits(raster, "SpatRaster"))
    stop("'raster' must be a SpatRaster object.")
  if (!inherits(points_sf, "sf"))
    stop("'points_sf' must be an sf object.")
  terra::extract(raster, terra::vect(points_sf))
}


#' Spatial Biomass Estimation from sf Points
#'
#' Estimates total biomass over a study area from field measurements
#' stored in an \code{sf} point object.
#'
#' @param sf_data An \code{sf} object with a biomass attribute column.
#' @param biomass_var Character. Name of the biomass density column.
#' @param area Numeric. Total study area (in consistent units).
#'
#' @return A named list with \code{mean_biomass}, \code{total_biomass},
#'   \code{se}, and \code{n}.
#'
#' @details
#' Requires the \pkg{sf} package.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   data(sample_spatial)
#'   pts_sf <- to_sf_points(sample_spatial, lon = "lon", lat = "lat")
#'   spatial_biomass_estimate(pts_sf, biomass_var = "biomass", area = 1000)
#' }
#' }
#'
#' @export
spatial_biomass_estimate <- function(sf_data, biomass_var, area) {
  .check_sf()
  if (!inherits(sf_data, "sf"))
    stop("'sf_data' must be an sf object.")
  biomass_estimate(as.data.frame(sf_data), biomass_var, area)
}


#' Plot Sample Points (Base Graphics)
#'
#' Produces a simple plot of sample point locations using base graphics.
#'
#' @param sf_points An \code{sf} POINT object.
#' @param col Character. Point colour. Default \code{"steelblue"}.
#' @param pch Integer. Point character. Default \code{16}.
#' @param main Character. Plot title. Default \code{"Sample Locations"}.
#'
#' @return \code{NULL} invisibly. Called for its side effect (a plot).
#'
#' @details
#' Requires the \pkg{sf} package.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   bbox <- sf::st_as_sfc(sf::st_bbox(c(xmin=77, xmax=78,
#'                                        ymin=30, ymax=31),
#'                          crs = sf::st_crs(4326)))
#'   pts <- spatial_random_sample(bbox, n = 20)
#'   plot_sampling(pts)
#' }
#' }
#'
#' @export
plot_sampling <- function(sf_points, col = "steelblue",
                          pch = 16, main = "Sample Locations") {
  .check_sf()
  if (!inherits(sf_points, "sf"))
    stop("'sf_points' must be an sf object.")
  plot(sf::st_geometry(sf_points), col = col, pch = pch, main = main)
  invisible(NULL)
}


#' Plot Sample Points with ggplot2
#'
#' Produces a publication-quality map of sample point locations using
#' \pkg{ggplot2}.
#'
#' @param sf_points An \code{sf} POINT object.
#' @param colour Character. Point colour. Default \code{"tomato"}.
#' @param size Numeric. Point size. Default \code{2}.
#' @param title Character. Plot title.
#'
#' @return A \code{ggplot} object.
#'
#' @details
#' Requires the \pkg{sf} and \pkg{ggplot2} packages.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE) &&
#'     requireNamespace("ggplot2", quietly = TRUE)) {
#'   bbox <- sf::st_as_sfc(sf::st_bbox(c(xmin=77, xmax=78,
#'                                        ymin=30, ymax=31),
#'                          crs = sf::st_crs(4326)))
#'   pts <- spatial_random_sample(bbox, n = 25)
#'   plot_sampling_gg(pts)
#' }
#' }
#'
#' @export
plot_sampling_gg <- function(sf_points, colour = "tomato",
                             size = 2,
                             title = "Spatial Sample Locations") {
  .check_sf(); .check_ggplot2()
  if (!inherits(sf_points, "sf"))
    stop("'sf_points' must be an sf object.")
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = sf_points, colour = colour, size = size) +
    ggplot2::labs(title = title) +
    ggplot2::theme_minimal()
}
