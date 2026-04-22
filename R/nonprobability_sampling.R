# ============================================================
# NRMSampling -- Non-Probability Sampling Functions
# ============================================================

#' Convenience Sampling
#'
#' Returns the first \code{n} rows of a data frame as a convenience sample.
#' This is the simplest non-probability method; results are generally not
#' representative of the population.
#'
#' @param data A data frame.
#' @param n Integer. Number of units to select.
#'
#' @return A data frame containing the first \code{n} rows.
#'
#' @details
#' Convenience sampling is fast but prone to selection bias. It may be
#' appropriate for pilot studies or logistical constraints, but population
#' inference requires strong assumptions. See Lohr (2022) for discussion.
#'
#' @references
#' Lohr, S.L. (2022). \emph{Sampling: Design and Analysis}, 3rd ed.
#' CRC Press, Boca Raton, FL.
#'
#' @examples
#' data(sample_nrm)
#' cs <- convenience_sample(sample_nrm, n = 10)
#' nrow(cs)
#'
#' @export
convenience_sample <- function(data, n) {
  if (!is.data.frame(data)) stop("'data' must be a data frame.")
  n <- as.integer(n)
  if (n < 1) stop("'n' must be a positive integer.")
  if (n > nrow(data)) stop("'n' exceeds the number of rows in 'data'.")
  data[seq_len(n), , drop = FALSE]
}


#' Purposive (Judgement) Sampling
#'
#' Selects units from a data frame that satisfy a logical condition
#' supplied as a character string. This is a non-probability method in
#' which units are selected based on expert judgement or predetermined
#' criteria.
#'
#' @param data A data frame.
#' @param condition Character string. A valid R logical expression
#'   referring to column names in \code{data}.
#'   Example: \code{"biomass > 30 & strata == 'forest'"}.
#'
#' @return A data frame of rows satisfying \code{condition}.
#'
#' @details
#' The \code{condition} is parsed and evaluated in the context of
#' \code{data} using \code{with()}. Only columns present in \code{data}
#' may be referenced.
#'
#' @examples
#' data(sample_nrm)
#' # Select high-biomass forest plots
#' ps <- purposive_sample(sample_nrm,
#'                        condition = "biomass > 30 & strata == 'forest'")
#' nrow(ps)
#'
#' @export
purposive_sample <- function(data, condition) {
  if (!is.data.frame(data)) stop("'data' must be a data frame.")
  if (!is.character(condition) || length(condition) != 1)
    stop("'condition' must be a single character string.")

  mask <- tryCatch(
    with(data, eval(parse(text = condition), envir = data)),
    error = function(e) stop("Invalid condition: ", conditionMessage(e))
  )

  if (!is.logical(mask))
    stop("'condition' did not evaluate to a logical vector.")

  out <- data[mask & !is.na(mask), , drop = FALSE]
  rownames(out) <- NULL
  out
}


#' Quota Sampling
#'
#' Selects a fixed number of units from the top of each stratum.
#' This non-probability method resembles stratified sampling but does
#' not use random selection within strata.
#'
#' @param data A data frame.
#' @param strata_var Character. Name of the column defining quota groups.
#' @param quota Integer or named integer vector.
#'   \itemize{
#'     \item A single integer: the same quota applied to every stratum.
#'     \item A named integer vector: stratum-specific quotas; names must
#'       match unique values of \code{strata_var}.
#'   }
#'
#' @return A data frame containing the selected rows from each stratum.
#'
#' @references
#' Lohr, S.L. (2022). \emph{Sampling: Design and Analysis}, 3rd ed.
#' CRC Press, Boca Raton, FL.
#'
#' @examples
#' data(sample_nrm)
#' qs <- quota_sample(sample_nrm, strata_var = "strata", quota = 5)
#' table(qs$strata)
#'
#' # Variable quotas
#' q <- c(forest = 6, agriculture = 3, grassland = 4)
#' qs2 <- quota_sample(sample_nrm, "strata", quota = q)
#'
#' @export
quota_sample <- function(data, strata_var, quota) {
  if (!is.data.frame(data)) stop("'data' must be a data frame.")
  if (!strata_var %in% names(data))
    stop(paste0("'", strata_var, "' not found in data."))

  strata_levels <- unique(data[[strata_var]])

  if (length(quota) == 1) {
    q_map <- stats::setNames(
      rep(as.integer(quota), length(strata_levels)), strata_levels
    )
  } else {
    if (!all(strata_levels %in% names(quota)))
      stop("'quota' names must match all levels of 'strata_var'.")
    q_map <- quota[as.character(strata_levels)]
  }

  parts <- lapply(strata_levels, function(s) {
    sub_data <- data[data[[strata_var]] == s, , drop = FALSE]
    q        <- min(q_map[as.character(s)], nrow(sub_data))
    utils::head(sub_data, q)
  })

  result <- do.call(rbind, parts)
  rownames(result) <- NULL
  result
}
