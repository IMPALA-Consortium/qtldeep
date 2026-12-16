#' Weighted ECDF inverse
#'
#' `inf{x : F_w(x) >= q}` in the sense of Eq. (7); rolling recalibration uses
#' the weights to down-weight historical windows.
#'
#' @param x Numeric values.
#' @param w Non-negative weights, same length as `x`.
#' @param q Probability in (0, 1).
#' @return A single value of `x`.
#' @keywords internal
weighted_quantile <- function(x, w, q) {
  o <- order(x)
  x <- x[o]
  w <- w[o]
  cw <- cumsum(w) / sum(w)
  x[which(cw >= q)[1L]]
}

#' Area under the ROC curve (Mann-Whitney form)
#'
#' @param scores Numeric scores.
#' @param labels 0/1 or logical true labels.
#' @return AUC, or `NA` without both classes.
#' @keywords internal
# nocov start
# Only used by benchmark(), which is excluded from coverage.
compute_auc <- function(scores, labels) {
  labels <- as.integer(labels)
  pos <- scores[labels == 1L]
  neg <- scores[labels == 0L]
  if (length(pos) == 0L || length(neg) == 0L) return(NA_real_)
  r <- rank(c(pos, neg), ties.method = "average")
  (sum(r[seq_along(pos)]) - length(pos) * (length(pos) + 1) / 2) /
    (length(pos) * length(neg))
}
# nocov end

#' Precision, recall and F1
#'
#' Degenerate cells (e.g. no predicted positives in a CV fold) score 0 rather
#' than `NA`, so one bad fold cannot sink the q* tuning curve.
#'
#' @param pred,truth 0/1 or logical predictions and true labels.
#' @return Named numeric vector: `precision`, `recall`, `f1`.
#' @keywords internal
classification_metrics <- function(pred, truth) {
  pred <- as.integer(pred)
  truth <- as.integer(truth)
  tp <- sum(pred == 1L & truth == 1L)
  fp <- sum(pred == 1L & truth == 0L)
  fn <- sum(pred == 0L & truth == 1L)
  precision <- if (tp + fp > 0) tp / (tp + fp) else 0
  recall <- if (tp + fn > 0) tp / (tp + fn) else 0
  f1 <- if (precision + recall > 0) {
    2 * precision * recall / (precision + recall)
  } else {
    0
  }
  c(precision = precision, recall = recall, f1 = f1)
}
