#' Match observations and predictions by identifier columns
#'
#' Observations are encoded with [encode_attributes()]. Predictions are
#' read from the attribute column, or for nominal attributes from the level
#' columns `<attribute>_<level>`; predictions of binary and nominal
#' attributes are probabilities, and the level probabilities of a nominal
#' attribute sum to 1.
#'
#' @param data,predictions Data frames with the `keys` and attribute
#'   columns.
#' @param keys Named identifier columns: `site_id`, `subject_id`, `visit`.
#' @param types,levels Data types and levels, see [attribute_kinds()].
#' @return A list with `ids` (site, patient and visit per row, ordered by
#'   patient and visit) and the numeric matrices `obs` and `pred` with the
#'   columns of [attribute_columns()].
#' @keywords internal
merge_predictions <- function(data, predictions, keys, types, levels) {
  key_cols <- unname(keys)
  attributes <- names(types)
  columns <- attribute_columns(types, levels)
  required <- list(data = attributes, predictions = names(columns))
  for (nm in c("data", "predictions")) {
    df <- get(nm)
    stopifnot(is.data.frame(df))
    missing_cols <- setdiff(c(key_cols, required[[nm]]), names(df))
    if (length(missing_cols) > 0L) {
      stop("`", nm, "` is missing columns: ",
           paste(missing_cols, collapse = ", "), call. = FALSE)
    }
    if (anyDuplicated(df[, key_cols, drop = FALSE])) {
      stop("`", nm, "` has duplicated ", paste(key_cols, collapse = "/"),
           " rows.", call. = FALSE)
    }
  }
  not_numeric <- names(columns)[!vapply(
    predictions[names(columns)],
    function(x) is.numeric(x) || is.logical(x), logical(1L)
  )]
  if (length(not_numeric) > 0L) {
    stop("Predictions must be numeric: ",
         paste(not_numeric, collapse = ", "), call. = FALSE)
  }
  pred_df <- predictions[, c(key_cols, names(columns)), drop = FALSE]
  names(pred_df) <- c(key_cols, paste0(".pred.", names(columns)))
  merged <- merge(data[, c(key_cols, attributes), drop = FALSE], pred_df,
                  by = key_cols, sort = FALSE)
  if (nrow(merged) != nrow(data)) {
    stop(nrow(data) - nrow(merged), " rows of `data` have no matching ",
         "prediction.", call. = FALSE)
  }
  merged <- merged[order(merged[[keys[["subject_id"]]]],
                         merged[[keys[["visit"]]]]), , drop = FALSE]
  obs <- encode_attributes(merged, types, levels)
  pred <- as.matrix(merged[, paste0(".pred.", names(columns)), drop = FALSE])
  storage.mode(pred) <- "numeric"
  colnames(pred) <- names(columns)
  # See ADR-0010.
  n_missing_pred <- sum(is.na(pred) & !is.na(obs))
  if (n_missing_pred > 0L) {
    stop(n_missing_pred, " observed values have no prediction.",
         call. = FALSE)
  }
  # See ADR-0016.
  categorical <- names(columns)[types[columns] %in% c("binary", "nominal")]
  outside <- pred[, categorical, drop = FALSE]
  if (any(outside < 0 | outside > 1, na.rm = TRUE)) {
    stop("Predictions of binary and nominal attributes must be ",
         "probabilities between 0 and 1.", call. = FALSE)
  }
  for (a in attributes[types == "nominal"]) {
    total <- rowSums(pred[, columns == a, drop = FALSE])
    if (any(abs(total - 1) > 1e-6, na.rm = TRUE)) {
      stop("Level probabilities of `", a, "` must sum to 1.", call. = FALSE)
    }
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
#' @param types Data types named by attribute, see [attribute_kinds()].
#' @param offsets Named offsets of skewed attributes; skewed attributes not
#'   named get half their smallest positive observed value.
#' @return A list with the transformed `obs` and `pred` and the `offset` of
#'   each skewed attribute.
#' @keywords internal
log_skewed <- function(obs, pred, types, offsets = NULL) {
  # See ADR-0013.
  skewed <- names(types)[types == "skewed"]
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
  list(obs = obs, pred = pred, offset = offset)
}

#' Learn the scoring parameters
#'
#' @param obs,pred Observed and predicted matrices, skewed attributes on the
#'   log scale, one column per encoded column.
#' @param directions Risk direction named by attribute.
#' @param weight Deviation-score weighting.
#' @param standardize Divide by the pooled standard deviation of `obs`.
#' @param groups Attribute of every column; by default one column per
#'   attribute.
#' @return A list with `scale` (per-column divisor) and `Sigma` (for
#'   `weight = "mahalanobis"`, over the columns of attributes with a single
#'   column).
#' @keywords internal
learn_scoring_params <- function(obs, pred, directions, weight,
                                 standardize, groups = colnames(obs)) {
  scale <- stats::setNames(rep(1, ncol(obs)), colnames(obs))
  if (standardize) {
    scale <- apply(obs, 2L, stats::sd, na.rm = TRUE)
    scale[!is.finite(scale) | scale <= 0] <- 1
  }
  obs <- sweep(obs, 2L, scale, `/`)
  pred <- sweep(pred, 2L, scale, `/`)
  single <- !groups %in% groups[duplicated(groups)]
  list(
    scale = scale,
    Sigma = if (weight == "mahalanobis") {
      stats::cov(direction_mask(obs[, single, drop = FALSE] -
                                  pred[, single, drop = FALSE],
                                directions[groups[single]]),
                 use = "pairwise.complete.obs")
    }
  )
}

#' Visit-level deviation scores from stored residuals
#'
#' @param residuals Data frame with `site_id`, `patient_id`, `visit` and the
#'   standardized signed residuals `resid_*`, one per encoded column.
#' @param params Learned parameters, see [learn_scoring_params()], plus
#'   `weight`, `columns` and optionally `top_k`.
#' @param directions Risk direction per attribute.
#' @return `residuals` with `score`, `n_observed` and per attribute
#'   `contrib_*` added.
#' @keywords internal
score_residuals <- function(residuals, params, directions) {
  attributes <- names(directions)
  columns <- params$columns
  r <- as.matrix(residuals[paste0("resid_", names(columns))])
  colnames(r) <- names(columns)
  # Only obs - pred enters the score, so residuals against zero suffice.
  vs <- deviation_scores_visit(
    r, matrix(0, nrow(r), ncol(r), dimnames = dimnames(r)),
    directions = directions, weight = params$weight, top_k = params$top_k,
    Sigma = params$Sigma, groups = unname(columns)
  )
  contrib <- as.data.frame(vs$contributions)
  names(contrib) <- paste0("contrib_", attributes)
  out <- cbind(residuals[c("site_id", "patient_id", "visit")],
               score = vs$score, n_observed = vs$n_observed, contrib,
               residuals[paste0("resid_", names(columns))])
  rownames(out) <- NULL
  out
}
