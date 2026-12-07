#' Visit-level deviation scores (Equations 1-3)
#'
#' Computes the direction-masked, weighted deviation score for each visit from
#' the residuals between observed attribute vectors and their model-predicted
#' (or autoencoder-reconstructed) counterparts.
#'
#' @param obs Numeric matrix of observed attribute values, one row per visit.
#' @param pred Numeric matrix of predicted/reconstructed values with the same
#'   dimensions as `obs`.
#' @param directions Character vector of per-attribute risk directions; each
#'   element is `"two-sided"`, `"under"` (keep negative residuals only) or
#'   `"over"` (keep positive residuals only). Recycled to `ncol(obs)`.
#' @param weight Weighting scheme for the quadratic form `r' W r`:
#'   `"identity"` (unweighted, `W = I`) or `"mahalanobis"`
#'   (`W = Sigma^-1`). Mahalanobis weighting up-weights deviations that break
#'   correlations left in the residuals; its per-attribute contributions
#'   include cross terms and can be negative. The paper's marginal-variance
#'   weighting is not offered: on standardized data it equals `"identity"`.
#' @param top_k Optional integer. If given, the score is the arithmetic mean of
#'   the `top_k` largest per-attribute weighted squared residuals within each
#'   visit, focusing on the most prominent deviations. Only available for
#'   `weight = "identity"`.
#' @param Sigma Residual covariance matrix used when `weight = "mahalanobis"`;
#'   estimated from the masked residuals if `NULL`.
#'
#' @return An object of class `hsps_visit_deviation_scores`: a list with
#'   elements
#'   `score` (numeric vector of visit-level deviation scores),
#'   `residuals` (matrix of signed, unmasked residuals `obs - pred`),
#'   `masked_residuals` (matrix of direction-masked residuals),
#'   `contributions` (matrix of per-attribute contributions to each score,
#'   used for drill-down diagnostics), `directions` and `weight`.
#' @keywords internal
deviation_scores_visit <- function(obs,
                                   pred,
                                   directions = "two-sided",
                                   weight = c("identity", "mahalanobis"),
                                   top_k = NULL,
                                   Sigma = NULL) {
  weight <- match.arg(weight)
  obs <- as.matrix(obs)
  pred <- as.matrix(pred)
  if (!all(dim(obs) == dim(pred))) {
    stop("`obs` and `pred` must have the same dimensions.")
  }
  p <- ncol(obs)
  if (is.null(colnames(obs))) colnames(obs) <- paste0("x", seq_len(p))
  directions <- check_directions(directions, p)

  r <- obs - pred                            # Eq. (1)
  r_masked <- direction_mask(r, directions)  # Eq. (2), r_hat

  # W is stored either as a diagonal vector w_diag (identity) or as a full
  # matrix (Mahalanobis); the diagonal path also drives top-k scoring.
  if (weight == "identity") {
    w_diag <- rep(1, p)
    W <- NULL
  } else {
    # Small ridge keeps W symmetric positive-definite even when the masked
    # residual covariance is (nearly) singular, e.g. p close to n or
    # zeroed-out columns from one-sided masks.
    S <- Sigma %||% stats::cov(r_masked, use = "pairwise.complete.obs")
    S <- S + diag(1e-8, p)
    W <- solve(S)
    w_diag <- NULL
  }

  if (!is.null(top_k)) {
    # "Mean-of-top-k" requires per-attribute contributions to be separable,
    # which fails for a non-diagonal W (cross-terms have no unique owner).
    if (weight == "mahalanobis") {
      stop("`top_k` scoring is only available for `weight = \"identity\"`.")
    }
    top_k <- min(max(1L, as.integer(top_k)), p)
  }

  # Per-attribute decomposition of the quadratic form r' W r (Eq. 3), kept
  # for drill-down attribution. For full W, rowSums still gives the exact
  # form because r' W r = sum_j r_j (W r)_j.
  if (is.null(W)) {
    contrib <- sweep(r_masked^2, 2L, w_diag, `*`)
  } else {
    contrib <- r_masked * (r_masked %*% W)
  }

  if (is.null(top_k)) {
    score <- rowSums(contrib)
  } else {
    score <- apply(contrib, 1L, function(z) {
      mean(sort(z, decreasing = TRUE)[seq_len(top_k)])
    })
  }

  colnames(contrib) <- colnames(r_masked) <- colnames(r) <- colnames(obs)
  validate_hsps_visit_deviation_scores(new_hsps_visit_deviation_scores(
    list(
      score = unname(score),
      residuals = r,
      masked_residuals = r_masked,
      contributions = contrib,
      directions = directions,
      weight = weight,
      top_k = top_k
    )
  ))
}

#' Direction mask for residuals (Eq. 2)
#'
#' Keeps only residuals aligned with the declared risk direction and sets the
#' opposite sign to zero.
#'
#' @param r Residual matrix, one column per attribute.
#' @param directions Risk direction per column.
#' @return The masked residual matrix.
#' @keywords internal
direction_mask <- function(r, directions) {
  for (j in seq_along(directions)) {
    if (directions[j] == "under") {
      r[, j] <- pmin(0, r[, j])
    } else if (directions[j] == "over") {
      r[, j] <- pmax(0, r[, j])
    }
  }
  r
}

#' @export
print.hsps_visit_deviation_scores <- function(x, ...) {
  cat("Visit-level deviation scores (qtldeep)\n")
  cat("  visits:", length(x$score), "\n")
  cat("  attributes:", ncol(x$masked_residuals), "\n")
  cat("  weight:", x$weight, if (!is.null(x$top_k)) {
    paste0(" | top_k: ", x$top_k)
  } else {
    ""
  }, "\n")
  cat("  score range: [", signif(min(x$score), 3), ", ",
      signif(max(x$score), 3), "]\n", sep = "")
  invisible(x)
}

#' @rdname qtldeep-classes
new_hsps_visit_deviation_scores <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "hsps_visit_deviation_scores")
}

#' @rdname qtldeep-classes
validate_hsps_visit_deviation_scores <- function(x) {
  check_fields(x, c("score", "residuals", "masked_residuals",
                    "contributions", "directions", "weight"),
               "hsps_visit_deviation_scores")
  if (length(x$score) != nrow(x$contributions)) {
    stop("Invalid `hsps_visit_deviation_scores`: scores and contributions ",
         "differ in length.", call. = FALSE)
  }
  x
}
