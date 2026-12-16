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

#' Scoring scale of observations and predictions
#'
#' Transforms observations and predictions of `"log"` attributes with
#' `log(x + offset)`, so their residuals are log ratios, and of `"sqrt"`
#' attributes with `sqrt(x)`. Attributes that must be non-negative are
#' checked; their predictions below 0 are set to 0 with a warning.
#'
#' @param obs,pred Observed and predicted matrices on the data scale, one
#'   column per encoded column.
#' @param settings Settings of every attribute, see [resolve_settings()].
#' @param offsets Named offsets of log-transformed attributes; those not
#'   named get half their smallest positive observed value.
#' @return A list with the transformed `obs` and `pred` and the `offset` of
#'   each log-transformed attribute.
#' @keywords internal
scoring_scale <- function(obs, pred, settings, offsets = NULL) {
  # See ADR-0013 and ADR-0017.
  logged <- settings$attribute[settings$transform == "log"]
  unknown <- setdiff(names(offsets), logged)
  if (length(unknown) > 0L) {
    stop("`offsets` names attributes that are not log-transformed: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  if (any(!(offsets > 0))) {
    stop("`offsets` must be positive.", call. = FALSE)
  }
  for (a in settings$attribute[non_negative_settings(settings)]) {
    if (any(obs[, a] < 0, na.rm = TRUE)) {
      stop("Attribute `", a, "` has negative observed values.",
           call. = FALSE)
    }
    n_negative <- sum(pred[, a] < 0, na.rm = TRUE)
    if (n_negative > 0L) {
      warning(n_negative, " predictions of `", a, "` below 0 were set ",
              "to 0.", call. = FALSE)
      pred[, a] <- pmax(pred[, a], 0)
    }
  }
  offset <- stats::setNames(numeric(length(logged)), logged)
  for (a in logged) {
    positive <- obs[!is.na(obs[, a]) & obs[, a] > 0, a]
    if (a %in% names(offsets)) {
      offset[[a]] <- offsets[[a]]
    } else if (length(positive) > 0L) {
      offset[[a]] <- min(positive) / 2
    } else {
      stop("Log-transformed attribute `", a, "` has no positive values; ",
           "give its offset in `offsets`.", call. = FALSE)
    }
    obs[, a] <- log(obs[, a] + offset[[a]])
    pred[, a] <- log(pred[, a] + offset[[a]])
  }
  rooted <- settings$attribute[settings$transform == "sqrt"]
  obs[, rooted] <- sqrt(obs[, rooted])
  pred[, rooted] <- sqrt(pred[, rooted])
  list(obs = obs, pred = pred, offset = offset)
}

#' Standardized signed residuals
#'
#' * `"sd"`, `"brier"`: `(obs - pred) / s`, with `s` the standard deviation
#'   of the observed column if `standardize`, else 1;
#' * `"poisson"`: `(obs - pred) / sqrt(pred)`;
#' * `"deviance"`: `sign(obs - pred) * sqrt(2 * (obs * log(obs / pred) -
#'   (obs - pred)))`;
#' * `"pearson"`: `(obs - pred) / sqrt(pred * (1 - pred))`.
#'
#' Predicted counts below `1e-6` count as `1e-6`; predicted probabilities
#' are kept between `1e-6` and `1 - 1e-6`.
#'
#' @param obs,pred Observed and predicted matrices on the scoring scale, one
#'   column per encoded column.
#' @param settings Settings of every attribute, see [resolve_settings()].
#' @param columns Attribute of every column, see [attribute_columns()].
#' @param standardize Divide `"sd"` and `"brier"` residuals by the standard
#'   deviation of the observed column.
#' @return A list with `residuals`, a matrix like `obs`, and `scale`, the
#'   divisor of every column (1 for the other methods).
#' @keywords internal
scoring_residuals <- function(obs, pred, settings, columns, standardize) {
  # See ADR-0017.
  method <- settings$residuals[match(columns, settings$attribute)]
  scale <- stats::setNames(rep(1, ncol(obs)), colnames(obs))
  by_sd <- method %in% c("sd", "brier")
  if (standardize && any(by_sd)) {
    s <- apply(obs[, by_sd, drop = FALSE], 2L, stats::sd, na.rm = TRUE)
    s[!is.finite(s) | s <= 0] <- 1
    scale[by_sd] <- s
  }
  residuals <- sweep(obs - pred, 2L, scale, `/`)
  floor <- 1e-6
  for (j in which(method %in% c("poisson", "deviance"))) {
    y <- obs[, j]
    mu <- pmax(pred[, j], floor)
    residuals[, j] <- if (method[j] == "poisson") {
      (y - mu) / sqrt(mu)
    } else {
      y_log_ratio <- ifelse(y > 0, y * log(y / mu), 0)
      sign(y - mu) * sqrt(pmax(2 * (y_log_ratio - (y - mu)), 0))
    }
  }
  for (j in which(method == "pearson")) {
    p <- pmin(pmax(pred[, j], floor), 1 - floor)
    residuals[, j] <- (obs[, j] - p) / sqrt(p * (1 - p))
  }
  list(residuals = residuals, scale = scale)
}

#' Visit-level deviation scores from stored residuals
#'
#' @param residuals Data frame with `site_id`, `patient_id`, `visit` and the
#'   standardized signed residuals `resid_*`, one per encoded column.
#' @param params Learned parameters (`Sigma`, `weight`, `columns` and
#'   optionally `top_k`), see [hsps_base()].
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
