#' Score a fitted model
#'
#' Predicts with the model and scores the predictions with [hsps()]. The
#' result holds scores only; the model is not attached. Pass
#' `predict(x, data)` to plots that show expected values.
#'
#' @param x A fitted model, e.g. from [autoencoder()].
#' @param data Data to score; if `NULL`, the model's training
#'   data, looked up by name in `env` (see [hsps_dataref]).
#' @param env Environment to look up the training data in.
#' @param transform,residuals Optional transformations and scoring methods
#'   named by attribute, see [attribute_settings()]; by default those stored
#'   with the model, so attributes are scored on the scale the model was
#'   trained on.
#' @param offsets Optional log offsets, see [hsps()]; by default those of
#'   the model for attributes it log-transformed.
#' @param ... Passed to [hsps()]: `directions`, `weight`, `standardize` and
#'   `method`, e.g. `method = quantile_threshold(q = 0.95)`.
#'
#' @return An `hsps_funnel` or `hsps_ecdf` object, see [hsps()].
#' @export
score <- function(x, ...) {
  UseMethod("score")
}

#' @rdname score
#' @export
score.qtldeep_autoencoder <- function(x, data = NULL, env = parent.frame(),
                                      transform = NULL, residuals = NULL,
                                      offsets = NULL, ...) {
  # See ADR-0017.
  cols <- c(unname(x$keys), x$time, x$attributes, x$covariates)
  if (is.null(data)) {
    ref <- x$data_ref
    data <- as.data.frame(ref, env = env)
  } else {
    ref <- data_ref(data, substitute(data), cols)
  }
  prep <- x$prep
  settings <- prep$settings
  numeric <- settings$type %in% numeric_types
  model_transform <- stats::setNames(settings$transform, x$attributes)
  scoring_transform <- model_transform[numeric]
  scoring_transform[names(transform)] <- transform
  scoring_residuals <- stats::setNames(settings$residuals, x$attributes)
  scoring_residuals[names(residuals)] <- residuals
  if (is.null(offsets)) {
    logged <- names(scoring_transform)[
      scoring_transform == "log" &
        model_transform[names(scoring_transform)] == "log"]
    offsets <- prep$offset[logged]
  }
  predictions <- stats::predict(x, newdata = data)
  # Categorical attributes are scored with the levels of the model.
  for (a in names(prep$levels)) {
    data[[a]] <- factor(as.character(data[[a]]), levels = prep$levels[[a]],
                        ordered = prep$types[[a]] == "ordinal")
  }
  hsps_build(data, predictions, x$attributes, x$keys, ref,
             types = prep$types, transform = scoring_transform,
             residuals = scoring_residuals, offsets = offsets, ...)
}
