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
#'   `"identity"` (unweighted), `"variance"` (variance stabilization,
#'   `W = diag(1 / sigma_j^2)`) or `"mahalanobis"` (`W = Sigma^-1`).
#' @param top_k Optional integer. If given, the score is the arithmetic mean of
#'   the `top_k` largest per-attribute weighted squared residuals within each
#'   visit, focusing on the most prominent deviations. Only available for the
#'   diagonal weightings `"identity"` and `"variance"`.
#' @param Sigma Residual covariance matrix used when `weight = "mahalanobis"`;
#'   estimated from the masked residuals if `NULL`.
#' @param variances Attribute marginal variances used when
#'   `weight = "variance"`; estimated from `obs` if `NULL`.
#'
#' @return An object of class `hsps_visitscores`: a list with elements
#'   `score` (numeric vector of visit-level deviation scores),
#'   `residuals` (matrix of signed, unmasked residuals `obs - pred`),
#'   `masked_residuals` (matrix of direction-masked residuals),
#'   `contributions` (matrix of per-attribute contributions to each score,
#'   used for drill-down diagnostics), `directions` and `weight`.
#' @export
deviation_scores_visit <- function(obs,
                                   pred,
                                   directions = "two-sided",
                                   weight = c("identity", "variance", "mahalanobis"),
                                   top_k = NULL,
                                   Sigma = NULL,
                                   variances = NULL) {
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

  # W is stored either as a diagonal vector w_diag (identity / variance) or as
  # a full matrix (Mahalanobis); the diagonal path also drives top-k scoring.
  if (weight == "identity") {
    w_diag <- rep(1, p)
    W <- NULL
  } else if (weight == "variance") {
    # sigma_j^2 are the marginal attribute variances, per the paper; constant
    # or single-visit columns would otherwise produce infinite weights.
    v <- variances %||% apply(obs, 2, stats::var, na.rm = TRUE)
    v[!is.finite(v) | v <= 0] <- 1
    w_diag <- 1 / v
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
      stop("`top_k` scoring is only available for diagonal weightings ",
           "('identity' or 'variance').")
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
  validate_hsps_visitscores(new_hsps_visitscores(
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

#' @export
print.hsps_visitscores <- function(x, ...) {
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
