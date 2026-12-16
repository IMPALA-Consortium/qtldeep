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
#' @param groups Optional attribute of every column. Attributes with
#'   several columns are nominal attributes with one residual per level;
#'   they are scored two-sided and contribute half the sum of their squared
#'   level residuals (half Brier score), also with Mahalanobis weighting.
#'   By default every column is an attribute.
#'
#' @details Missing observations give missing residuals and contributions. The score
#' uses the observed attributes and is rescaled to all attributes by
#' `p / n_observed`; Mahalanobis weighting uses the block of `Sigma` of the
#' observed attributes, and `top_k` picks among them. Visits without any
#' observed attribute get a missing score.
#'
#' @return An object of class `hsps_visit_deviation_scores`: a list with
#'   elements
#'   `score` (numeric vector of visit-level deviation scores),
#'   `n_observed` (number of observed attributes per visit),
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
                                   Sigma = NULL,
                                   groups = NULL) {
  weight <- match.arg(weight)
  obs <- as.matrix(obs)
  pred <- as.matrix(pred)
  if (is.null(colnames(obs))) colnames(obs) <- paste0("x", seq_len(ncol(obs)))
  groups <- groups %||% colnames(obs)
  attributes <- unique(groups)
  p <- length(attributes)
  directions <- check_directions(directions, p)
  names(directions) <- attributes
  # See ADR-0016: level residuals of a nominal attribute are pooled.
  single <- !groups %in% groups[duplicated(groups)]
  if (any(directions[groups[!single]] != "two-sided")) {
    stop("Nominal attributes are scored two-sided only.", call. = FALSE)
  }

  r <- obs - pred                                          # Eq. (1)
  r_masked <- direction_mask(r, directions[groups])        # Eq. (2), r_hat

  if (!is.null(top_k)) {
    # "Mean-of-top-k" requires per-attribute contributions to be separable,
    # which fails for a non-diagonal W (cross-terms have no unique owner).
    if (weight == "mahalanobis") {
      stop("`top_k` scoring is only available for `weight = \"identity\"`.")
    }
    top_k <- min(max(1L, as.integer(top_k)), p)
  }

  # Per-column decomposition of the quadratic form r' W r (Eq. 3), kept
  # for drill-down attribution. For full W, rowSums still gives the exact
  # form because r' W r = sum_j r_j (W r)_j.
  contrib_columns <- r_masked^2
  if (weight == "mahalanobis" && any(single)) {
    r_single <- r_masked[, single, drop = FALSE]
    observed_single <- !is.na(r_single)
    # Small ridge keeps Sigma positive-definite even when the masked
    # residual covariance is (nearly) singular, e.g. p close to n or
    # zeroed-out columns from one-sided masks.
    S <- Sigma %||% stats::cov(r_single, use = "pairwise.complete.obs")
    S <- S + diag(1e-8, sum(single))
    # Each pattern of observed attributes uses its block of Sigma.
    contrib_single <- matrix(NA_real_, nrow(r_single), sum(single))
    patterns <- apply(observed_single, 1L, paste, collapse = "")
    for (pattern in unique(patterns)) {
      rows <- patterns == pattern
      cols <- observed_single[which(rows)[1L], ]
      if (!any(cols)) next
      r_sub <- r_single[rows, cols, drop = FALSE]
      contrib_single[rows, cols] <- r_sub *
        (r_sub %*% solve(S[cols, cols, drop = FALSE]))
    }
    contrib_columns[, single] <- contrib_single
  }
  contrib <- vapply(attributes, function(a) {
    in_group <- groups == a
    if (sum(in_group) == 1L) {
      contrib_columns[, in_group]
    } else {
      rowSums(contrib_columns[, in_group, drop = FALSE]) / 2
    }
  }, numeric(nrow(r)))
  contrib <- matrix(contrib, nrow(r), p, dimnames = list(NULL, attributes))
  observed <- !is.na(contrib)
  n_observed <- as.integer(rowSums(observed))

  # See ADR-0010: missing attributes are scored like the observed ones.
  if (is.null(top_k)) {
    score <- rowSums(contrib, na.rm = TRUE) * p / n_observed
  } else {
    score <- apply(contrib, 1L, function(z) {
      mean(sort(z, decreasing = TRUE)[seq_len(min(top_k, sum(!is.na(z))))])
    })
  }
  score[n_observed == 0L] <- NA_real_

  colnames(r_masked) <- colnames(r) <- colnames(obs)
  validate_hsps_visit_deviation_scores(new_hsps_visit_deviation_scores(
    list(
      score = unname(score),
      n_observed = unname(n_observed),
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
