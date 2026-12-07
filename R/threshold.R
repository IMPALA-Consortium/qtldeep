#' Threshold calibration and flagging (Equations 6-7)
#'
#' Calibrates the site-level alert threshold from validation site scores using
#' the empirical cumulative distribution function (ECDF). When `q` is `NULL`
#' and true site labels are available, the upper-tail probability `q*` is
#' tuned by k-fold cross-validation to optimize the chosen performance
#' criterion; otherwise `q` defaults to 0.95.
#'
#' @param site_scores Numeric vector of site-level deviation scores, named by
#'   site identifier where possible.
#' @param q Target upper-tail probability in (0, 1). If `NULL`, tuned by
#'   cross-validation when `labels` are supplied, else set to 0.95.
#' @param labels Optional named logical or 0/1 vector of true site anomaly
#'   labels aligned with `site_scores`, used to tune `q*`.
#' @param metric Performance criterion for tuning: `"f1"`, `"precision"` or
#'   `"recall"`.
#' @param folds Number of cross-validation folds (default 5).
#' @param q_grid Candidate values of `q` searched during tuning.
#'
#' @return An object of class `hsps_threshold`: a list with `alpha` (the
#'   empirical quantile threshold), `q`, and (when tuned) the
#'   cross-validation curve `cv`.
#' @keywords internal
calibrate_threshold <- function(site_scores,
                                q = NULL,
                                labels = NULL,
                                metric = c("f1", "precision", "recall"),
                                folds = 5L,
                                q_grid = seq(0.50, 0.995, by = 0.005)) {
  metric <- match.arg(metric)
  site_scores <- as.numeric(site_scores)
  site_scores <- site_scores[is.finite(site_scores)]
  if (length(site_scores) == 0L) stop("`site_scores` is empty.")

  cv <- NULL
  if (is.null(q)) {
    if (!is.null(labels)) {
      tuned <- tune_q(site_scores, labels, metric, folds, q_grid)
      q <- tuned$q_star
      cv <- tuned$curve
    } else {
      q <- 0.95
      message("No `q` or `labels` supplied; using default q = 0.95.")
    }
  }
  # type = 1 gives the inverse-ECDF definition of Eq. (7): inf{x : F(x) >= q}.
  alpha <- as.numeric(stats::quantile(site_scores, probs = q, type = 1))
  validate_hsps_threshold(new_hsps_threshold(
    list(alpha = alpha, q = q, metric = metric, cv = cv,
         n_sites = length(site_scores))
  ))
}

#' Tune the upper-tail probability by cross-validation
#'
#' @param scores Site scores.
#' @param labels True site labels.
#' @param metric Criterion to maximize.
#' @param folds Number of folds.
#' @param q_grid Candidate `q` values.
#' @return A list with `q_star` and the CV `curve`.
#' @keywords internal
tune_q <- function(scores, labels, metric, folds, q_grid) {
  labels <- as.integer(labels)
  n <- length(scores)
  folds <- min(folds, n)
  fold_id <- sample(rep(seq_len(folds), length.out = n))
  # One value per (q, fold): threshold on the training folds, evaluate on the
  # held-out fold, then average so q* optimizes out-of-fold performance.
  curve <- data.frame(q = q_grid, value = NA_real_)
  for (i in seq_along(q_grid)) {
    vals <- vapply(seq_len(folds), function(f) {
      train <- fold_id != f
      test <- fold_id == f
      alpha <- stats::quantile(scores[train], probs = q_grid[i], type = 1)
      pred <- scores[test] > alpha
      classification_metrics(pred, labels[test])[[metric]]
    }, numeric(1L))
    curve$value[i] <- mean(vals, na.rm = TRUE)
  }
  # Folds with no positives yield NaN metrics; treat as worst-case so those
  # q values are not accidentally selected by which.max().
  curve$value[!is.finite(curve$value)] <- 0
  q_star <- curve$q[which.max(curve$value)]
  list(q_star = q_star, curve = curve)
}

#' Flag anomalous sites (Equation 8)
#'
#' Compares each site-level deviation score against the calibrated threshold
#' and flags sites whose score exceeds it.
#'
#' @param site_scores Numeric vector of site-level scores, or a data frame
#'   with columns `site_id` and `E_site` as returned by [aggregate_site()].
#' @param alpha Numeric threshold, or a `hsps_threshold` object returned by
#'   [calibrate_threshold()].
#'
#' @return A data frame of class `hsps_flags` with columns `site_id`,
#'   `score`, `threshold` and `flagged`.
#' @keywords internal
flag_sites <- function(site_scores, alpha) {
  if (is.data.frame(site_scores)) {
    site_id <- site_scores[["site_id"]]
    score <- site_scores[["E_site"]]
  } else {
    score <- as.numeric(site_scores)
    site_id <- names(site_scores) %||% paste0("site_", seq_along(score))
  }
  if (inherits(alpha, "hsps_threshold")) alpha <- alpha$alpha
  validate_hsps_flags(new_hsps_flags(data.frame(
    site_id = site_id,
    score = score,
    threshold = alpha,
    flagged = score > alpha,
    row.names = NULL,
    stringsAsFactors = FALSE
  )))
}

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

#' @export
print.hsps_threshold <- function(x, ...) {
  cat("Calibrated site alert threshold (qtldeep)\n")
  cat("  alpha:", signif(x$alpha, 4), "\n")
  cat("  q:", x$q, if (!is.null(x$cv)) "(CV-tuned)" else "", "\n")
  cat("  calibration sites:", x$n_sites, "\n")
  invisible(x)
}

#' @export
print.hsps_flags <- function(x, ...) {
  n_flag <- sum(x$flagged)
  cat("Site flags (qtldeep):", n_flag, "of", nrow(x), "sites flagged\n")
  if (n_flag > 0) {
    print.data.frame(x[x$flagged, , drop = FALSE], row.names = FALSE)
  }
  invisible(x)
}
