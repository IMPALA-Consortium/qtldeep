#' @rdname hsps
#' @param top_k Optional mean-of-top-k visit scoring; the visit deviation
#'   score is the mean of the `top_k` largest attribute contributions, so one
#'   strongly deviating attribute is not diluted by many others. Needs
#'   `weight = "identity"`.
#' @param g1 Participant-level aggregation (Equation 4): `"mean"`,
#'   `"median"`, `"sum"` or `"max"`.
#' @param g2 Site-level aggregation (Equation 5): `"mean"`, `"trimmed"` or
#'   `"median"`; if `NULL`, chosen from site sizes via [recommend_g2()].
#' @param trim Trim fraction when `g2 = "trimmed"`.
#' @param q Target upper-tail probability for the threshold; tuned by
#'   cross-validation when `labels` are supplied and `q = NULL`.
#' @param labels Optional logical or 0/1 vector of true site labels, named by
#'   site; unnamed labels must follow the sorted site identifiers.
#' @param metric Criterion for tuning `q`: `"f1"`, `"precision"` or
#'   `"recall"`.
#' @param folds Cross-validation folds.
#' @export
quantile_threshold <- function(top_k = NULL,
                               g1 = c("mean", "median", "sum", "max"),
                               g2 = NULL,
                               trim = 0.10,
                               q = NULL,
                               labels = NULL,
                               metric = c("f1", "precision", "recall"),
                               folds = 5L) {
  if (!is.null(g2)) g2 <- match.arg(g2, c("mean", "trimmed", "median"))
  structure(
    list(top_k = top_k, g1 = match.arg(g1), g2 = g2, trim = trim, q = q,
         labels = labels, metric = match.arg(metric), folds = folds),
    class = c("settings_quantile_threshold", "settings_scoring", "settings")
  )
}
