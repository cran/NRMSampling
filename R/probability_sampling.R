# ============================================================

# NRMSampling -- Probability Sampling Functions (FINAL CRAN)

# ============================================================

#' Simple Random Sampling
#'
#' Draws a simple random sample from a data frame.
#'
#' @param data A data frame representing the population.
#' @param n Integer. Number of units to sample.
#' @param replace Logical. Sample with replacement? Default FALSE.
#'
#' @return A data frame with sampled rows and a ".sample_id" column.
#' @export
srs_sample <- function(data, n, replace = FALSE) {
  if (!is.data.frame(data)) stop("'data' must be a data frame.")
  if (!is.numeric(n) || length(n) != 1 || n < 1)
    stop("'n' must be a positive integer.")

  n <- as.integer(n)

  if (!replace && n > nrow(data))
    stop("'n' exceeds population size.")

  idx <- sample(seq_len(nrow(data)), n, replace = replace)

  out <- data[idx, , drop = FALSE]
  out[[".sample_id"]] <- idx
  rownames(out) <- NULL

  out
}

#' Stratified Sampling
#'
#' Performs stratified random sampling.
#'
#' @param data A data frame.
#' @param strata_var Character. Column defining strata.
#' @param n_per_stratum Integer or named vector.
#' @param replace Logical. Sample with replacement?
#'
#' @return A data frame with sampled rows.
#' @importFrom stats setNames
#' @export
stratified_sample <- function(data, strata_var, n_per_stratum, replace = FALSE) {

  if (!is.data.frame(data)) stop("'data' must be a data frame.")

  if (!is.character(strata_var) || length(strata_var) != 1)
    stop("'strata_var' must be a single character.")

  if (!strata_var %in% names(data))
    stop(paste0("Column '", strata_var, "' not found."))

  strata_levels <- unique(data[[strata_var]])

  if (length(n_per_stratum) == 1) {
    n_map <- setNames(rep(as.integer(n_per_stratum), length(strata_levels)), strata_levels)
  } else {
    if (!all(strata_levels %in% names(n_per_stratum)))
      stop("Names of 'n_per_stratum' must match strata levels.")
    n_map <- n_per_stratum
  }

  parts <- lapply(strata_levels, function(s) {
    sub_data <- data[data[[strata_var]] == s, , drop = FALSE]
    ns <- as.integer(n_map[[as.character(s)]])

    if (!replace && ns > nrow(sub_data))
      stop(sprintf("Stratum '%s': requested %d but only %d available.",
                   s, ns, nrow(sub_data)))

    idx <- sample(seq_len(nrow(sub_data)), ns, replace = replace)

    out <- sub_data[idx, , drop = FALSE]
    out[[".stratum"]] <- s
    out[[".sample_id"]] <- idx

    out

  })

  result <- do.call(rbind, parts)
  rownames(result) <- NULL

  result
}

#' Systematic Sampling
#'
#' Performs systematic sampling using interval k.
#'
#' @param data A data frame.
#' @param k Integer. Sampling interval.
#'
#' @return A data frame of sampled rows.
#' @export
systematic_sample <- function(data, k) {

  if (!is.data.frame(data)) stop("'data' must be a data frame.")

  k <- as.integer(k)
  if (k < 1) stop("'k' must be >= 1.")
  if (k > nrow(data))
    stop("'k' exceeds number of rows.")

  start <- sample(seq_len(k), 1)
  idx <- seq(start, nrow(data), by = k)

  out <- data[idx, , drop = FALSE]
  out[[".sample_id"]] <- idx
  rownames(out) <- NULL

  out
}

#' Cluster Sampling
#'
#' Performs single-stage cluster sampling.
#'
#' @param data A data frame.
#' @param cluster_var Character. Cluster column.
#' @param n_clusters Integer. Number of clusters.
#'
#' @return A data frame of sampled clusters.
#' @export
cluster_sample <- function(data, cluster_var, n_clusters) {

  if (!is.data.frame(data)) stop("'data' must be a data frame.")

  if (!cluster_var %in% names(data))
    stop(paste0("Column '", cluster_var, "' not found."))

  clusters <- unique(data[[cluster_var]])
  n_clusters <- as.integer(n_clusters)

  if (n_clusters > length(clusters))
    stop("'n_clusters' exceeds available clusters.")

  selected <- sample(clusters, n_clusters)

  out <- data[data[[cluster_var]] %in% selected, , drop = FALSE]
  out[[".selected_cluster"]] <- out[[cluster_var]]
  rownames(out) <- NULL

  out
}

#' PPS Sampling
#'
#' Performs probability proportional to size sampling.
#'
#' @param data A data frame.
#' @param size_var Character. Size variable.
#' @param n Integer. Sample size.
#'
#' @return A data frame with inclusion probabilities.
#' @export
pps_sample <- function(data, size_var, n) {

  if (!is.data.frame(data)) stop("'data' must be a data frame.")

  if (!size_var %in% names(data))
    stop(paste0("Column '", size_var, "' not found."))

  if (any(data[[size_var]] <= 0, na.rm = TRUE))
    stop("'size_var' must contain strictly positive values.")

  n <- as.integer(n)

  prob <- data[[size_var]] / sum(data[[size_var]], na.rm = TRUE)
  idx <- sample(seq_len(nrow(data)), n, replace = TRUE, prob = prob)

  out <- data[idx, , drop = FALSE]
  out[[".sample_id"]] <- idx
  out[[".inclusion_prob"]] <- prob[idx] * n
  rownames(out) <- NULL

  out
}
