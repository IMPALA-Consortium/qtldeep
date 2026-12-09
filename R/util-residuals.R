#' Match observations and predictions by identifier columns
#'
#' @param data,predictions Data frames with the `keys` and `attributes`
#'   columns.
#' @param keys Named identifier columns: `site_id`, `subject_id`, `visit`.
#' @param attributes Attribute columns.
#' @return A list with `ids` (site, patient and visit per row, ordered by
#'   patient and visit) and the numeric matrices `obs` and `pred`.
#' @keywords internal
merge_predictions <- function(data, predictions, keys, attributes) {
  key_cols <- unname(keys)
  for (nm in c("data", "predictions")) {
    df <- get(nm)
    stopifnot(is.data.frame(df))
    missing_cols <- setdiff(c(key_cols, attributes), names(df))
    if (length(missing_cols) > 0L) {
      stop("`", nm, "` is missing columns: ",
           paste(missing_cols, collapse = ", "), call. = FALSE)
    }
    if (anyDuplicated(df[, key_cols, drop = FALSE])) {
      stop("`", nm, "` has duplicated ", paste(key_cols, collapse = "/"),
           " rows.", call. = FALSE)
    }
  }
  merged <- merge(data[, c(key_cols, attributes), drop = FALSE],
                  predictions[, c(key_cols, attributes), drop = FALSE],
                  by = key_cols, suffixes = c(".obs", ".pred"), sort = FALSE)
  if (nrow(merged) != nrow(data)) {
    stop(nrow(data) - nrow(merged), " rows of `data` have no matching ",
         "prediction.", call. = FALSE)
  }
  merged <- merged[order(merged[[keys[["subject_id"]]]],
                         merged[[keys[["visit"]]]]), , drop = FALSE]
  obs <- as.matrix(merged[, paste0(attributes, ".obs"), drop = FALSE])
  pred <- as.matrix(merged[, paste0(attributes, ".pred"), drop = FALSE])
  storage.mode(obs) <- storage.mode(pred) <- "numeric"
  colnames(obs) <- colnames(pred) <- attributes
  # See ADR-0010.
  n_missing_pred <- sum(is.na(pred) & !is.na(obs))
  if (n_missing_pred > 0L) {
    stop(n_missing_pred, " observed values have no prediction.",
         call. = FALSE)
  }
  ids <- data.frame(
    site_id = as.character(merged[[keys[["site_id"]]]]),
    patient_id = as.character(merged[[keys[["subject_id"]]]]),
    visit = merged[[keys[["visit"]]]],
    stringsAsFactors = FALSE
  )
  list(ids = ids, obs = obs, pred = pred)
}

#' Log scale for positive skewed attributes
#'
#' Transforms observations and predictions of `"skewed"` attributes with
#' `log(x + offset)`, so their residuals are log ratios.
#'
#' @param obs,pred Observed and predicted matrices on the data scale.
#' @param types Named data types, `"continuous"` or `"skewed"`; attributes
#'   not named are continuous.
#' @param offsets Named offsets of skewed attributes; skewed attributes not
#'   named get half their smallest positive observed value.
#' @return A list with the transformed `obs` and `pred`, the data `types` of
#'   all attributes and the `offset` of each skewed attribute.
#' @keywords internal
log_skewed <- function(obs, pred, types = NULL, offsets = NULL) {
  # See ADR-0013.
  attributes <- colnames(obs)
  types <- check_prep_types(types, attributes)
  skewed <- attributes[types == "skewed"]
  unknown <- setdiff(names(offsets), skewed)
  if (length(unknown) > 0L) {
    stop("`offsets` names attributes that are not skewed: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  if (any(!(offsets > 0))) {
    stop("`offsets` must be positive.", call. = FALSE)
  }
  offset <- stats::setNames(numeric(length(skewed)), skewed)
  for (a in skewed) {
    if (any(obs[, a] < 0, na.rm = TRUE)) {
      stop("Skewed attribute `", a, "` has negative observed values.",
           call. = FALSE)
    }
    positive <- obs[!is.na(obs[, a]) & obs[, a] > 0, a]
    if (a %in% names(offsets)) {
      offset[[a]] <- offsets[[a]]
    } else if (length(positive) > 0L) {
      offset[[a]] <- min(positive) / 2
    } else {
      stop("Skewed attribute `", a, "` has no positive values; give its ",
           "offset in `offsets`.", call. = FALSE)
    }
    n_negative <- sum(pred[, a] < 0, na.rm = TRUE)
    if (n_negative > 0L) {
      warning(n_negative, " predictions of `", a, "` below 0 were set ",
              "to 0.", call. = FALSE)
      pred[, a] <- pmax(pred[, a], 0)
    }
    obs[, a] <- log(obs[, a] + offset[[a]])
    pred[, a] <- log(pred[, a] + offset[[a]])
  }
  list(obs = obs, pred = pred, types = types, offset = offset)
}

#' Learn the scoring parameters
#'
#' @param obs,pred Observed and predicted matrices, skewed attributes on the
#'   log scale.
#' @param directions Risk direction per attribute.
#' @param weight Deviation-score weighting.
#' @param standardize Divide by the pooled standard deviation of `obs`.
#' @return A list with `scale` (per-attribute divisor) and `Sigma` (for
#'   `weight = "mahalanobis"`).
#' @keywords internal
learn_scoring_params <- function(obs, pred, directions, weight,
                                 standardize) {
  scale <- stats::setNames(rep(1, ncol(obs)), colnames(obs))
  if (standardize) {
    scale <- apply(obs, 2L, stats::sd, na.rm = TRUE)
    scale[!is.finite(scale) | scale <= 0] <- 1
  }
  obs <- sweep(obs, 2L, scale, `/`)
  pred <- sweep(pred, 2L, scale, `/`)
  list(
    scale = scale,
    Sigma = if (weight == "mahalanobis") {
      stats::cov(direction_mask(obs - pred, directions),
                 use = "pairwise.complete.obs")
    }
  )
}

#' Visit-level deviation scores from stored residuals
#'
#' @param residuals Data frame with `site_id`, `patient_id`, `visit` and the
#'   standardized signed residuals `resid_*`.
#' @param params Learned parameters, see [learn_scoring_params()], plus
#'   `weight` and optionally `top_k`.
#' @param directions Risk direction per attribute.
#' @return `residuals` with `score`, `n_observed` and per attribute
#'   `contrib_*` added.
#' @keywords internal
score_residuals <- function(residuals, params, directions) {
  attributes <- names(directions)
  r <- as.matrix(residuals[paste0("resid_", attributes)])
  colnames(r) <- attributes
  # Only obs - pred enters the score, so residuals against zero suffice.
  vs <- deviation_scores_visit(
    r, matrix(0, nrow(r), ncol(r), dimnames = dimnames(r)),
    directions = directions, weight = params$weight, top_k = params$top_k,
    Sigma = params$Sigma
  )
  contrib <- as.data.frame(vs$contributions)
  names(contrib) <- paste0("contrib_", attributes)
  out <- cbind(residuals[c("site_id", "patient_id", "visit")],
               score = vs$score, n_observed = vs$n_observed, contrib,
               residuals[paste0("resid_", attributes)])
  rownames(out) <- NULL
  out
}
