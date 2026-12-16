#' Funnel-plot z-scores for group means
#'
#' Standardizes group (e.g. site) means of a unit-level value (visit- or
#' patient-level) against the pooled mean, accounting for group size the way
#' a funnel plot does: the standard error of a group mean shrinks with
#' `sqrt(n)`, so small groups need a larger deviation to be flagged. The raw
#' z-scores are then corrected for overdispersion with
#' `phi = mean(z0^2)`, following the funnel-plot convention used in
#' `{gsm}` and `{simaerep}`.
#'
#' @param value Numeric vector of unit-level values. Non-finite values are
#'   dropped.
#' @param group Vector of group identifiers, same length as `value`.
#'
#' @return A data frame with one row per group: `group`, `exposure` (number of
#'   units), `metric` (group mean), `z0` (unadjusted z-score) and `z`
#'   (overdispersion-adjusted z-score). The pooled mean `mu`, pooled standard
#'   deviation `sigma` and overdispersion `phi` are attached as attribute
#'   `"params"`.
#' @keywords internal
funnel_score <- function(value, group) {
  stopifnot(length(value) == length(group))
  value <- as.numeric(value)
  keep <- is.finite(value)
  value <- value[keep]
  group <- as.character(group)[keep]
  if (length(value) < 2L) stop("`funnel_score()` needs at least two values.")

  exposure <- tapply(value, group, length)
  metric <- tapply(value, group, mean)
  mu <- mean(value)
  sigma <- stats::sd(value)

  if (!is.finite(sigma) || sigma <= 0) {
    z0 <- rep(0, length(metric))
  } else {
    z0 <- (metric - mu) / (sigma / sqrt(exposure))
  }
  phi <- mean(z0^2)
  z <- if (phi > 0) z0 / sqrt(phi) else z0

  out <- data.frame(
    group = names(metric),
    exposure = as.integer(exposure),
    metric = as.numeric(metric),
    z0 = as.numeric(z0),
    z = as.numeric(z),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
  attr(out, "params") <- list(mu = mu, sigma = sigma, phi = phi)
  out
}

#' Flag z-scores against fixed thresholds
#'
#' @param z Numeric vector of z-scores.
#' @param thresholds Increasing numeric vector of length 4: lower red, lower
#'   amber, upper amber and upper red cut-offs.
#' @param side Which deviations can be flagged: `"two-sided"`, `"under"`
#'   (negative only) or `"over"` (positive only).
#'
#' @return Integer vector of flags: `-2`/`2` beyond the outer thresholds,
#'   `-1`/`1` beyond the inner thresholds, `0` otherwise.
#' @keywords internal
flag_z <- function(z,
                   thresholds = c(-3, -2, 2, 3),
                   side = c("two-sided", "under", "over")) {
  side <- match.arg(side)
  check_thresholds(thresholds)
  flag <- integer(length(z))
  flag[z <= thresholds[2L]] <- -1L
  flag[z <= thresholds[1L]] <- -2L
  flag[z >= thresholds[3L]] <- 1L
  flag[z >= thresholds[4L]] <- 2L
  flag[is.na(z)] <- 0L
  if (side == "under") flag[flag > 0L] <- 0L
  if (side == "over") flag[flag < 0L] <- 0L
  flag
}

#' Validate funnel thresholds
#'
#' @param thresholds Numeric vector, see [flag_z()].
#' @return `thresholds`, invisibly; errors if invalid.
#' @keywords internal
check_thresholds <- function(thresholds) {
  if (length(thresholds) != 4L || is.unsorted(thresholds) ||
      thresholds[2L] >= 0 || thresholds[3L] <= 0) {
    stop("`thresholds` must be 4 increasing values: two negative, two ",
         "positive (e.g. c(-3, -2, 2, 3)).", call. = FALSE)
  }
  invisible(thresholds)
}

#' Funnel control limits
#'
#' Limits on the metric scale, `mu + k * sqrt(phi) * sigma / sqrt(n)`, on a
#' log-spaced exposure grid so curves stay smooth on a log10 axis near small
#' `n`. As in `{gsm}`, the grid extends one step beyond the observed
#' exposures (range / 250, or 1 when all exposures are equal), so limits stay
#' visible when all units have the same exposure.
#'
#' @param params Funnel parameters `mu`, `sigma`, `phi` from [funnel_score()].
#' @param exposure Observed exposures; the grid spans their range plus one
#'   step on each side, but not below 1.
#' @param thresholds z-score cut-offs to draw.
#' @return A data frame with `exposure`, `limit` and `threshold`.
#' @keywords internal
funnel_limits <- function(params, exposure, thresholds) {
  exposure_range <- max(exposure) - min(exposure)
  step <- if (exposure_range > 0) exposure_range / 250 else 1
  n <- exp(seq(log(max(1, min(exposure) - step)), log(max(exposure) + step),
               length.out = 200L))
  se <- sqrt(params$phi) * params$sigma / sqrt(n)
  do.call(rbind, lapply(thresholds, function(k) {
    data.frame(exposure = n, limit = params$mu + k * se, threshold = k)
  }))
}
