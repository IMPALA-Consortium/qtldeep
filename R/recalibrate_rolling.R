#' Rolling-window threshold recalibration
#'
#' Recalculates the alert threshold from the most recent adjudicated-clean
#' site scores while progressively down-weighting historical scores, keeping
#' calibration aligned with the study's evolving characteristics.
#'
#' @param history Numeric vector of historical (prior-window) site scores.
#' @param new Numeric vector of new adjudicated-clean site scores.
#' @param q Target upper-tail probability.
#' @param prior_weight Weight applied to each historical observation relative
#'   to 1 for each new observation; values below 1 down-weight history.
#'
#' @return An object of class `hsps_threshold` with the recalibrated
#'   `alpha`.
#' @export
recalibrate_rolling <- function(history, new, q, prior_weight = 0.5) {
  history <- as.numeric(history)
  new <- as.numeric(new)
  x <- c(history, new)
  w <- c(rep(prior_weight, length(history)), rep(1, length(new)))
  alpha <- weighted_quantile(x, w, q)
  validate_hsps_threshold(new_hsps_threshold(
    list(alpha = alpha, q = q, metric = NA_character_, cv = NULL,
         n_sites = length(x))
  ))
}
