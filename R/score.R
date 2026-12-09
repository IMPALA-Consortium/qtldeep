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
#' @param skewed,offsets Optional skewed attributes and log offsets, see
#'   [hsps()]; by default those of the model, so skewed attributes are
#'   scored on the log scale the model was trained on. `character(0)`
#'   scores all numeric attributes on the data scale.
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
                                      skewed = NULL, offsets = NULL, ...) {
  cols <- c(unname(x$keys), x$time, x$attributes)
  if (is.null(data)) {
    ref <- x$data_ref
    data <- as.data.frame(ref, env = env)
  } else {
    ref <- data_ref(data, substitute(data), cols)
  }
  prep <- x$prep
  model_skewed <- names(prep$types)[prep$types == "skewed"]
  skewed <- skewed %||% model_skewed
  if (is.null(offsets)) {
    offsets <- prep$offset[intersect(skewed, model_skewed)]
  }
  predictions <- stats::predict(x, newdata = data)
  # Categorical attributes are scored with the levels of the model.
  for (a in names(prep$levels)) {
    data[[a]] <- factor(as.character(data[[a]]), levels = prep$levels[[a]],
                        ordered = prep$types[[a]] == "ordinal")
  }
  hsps_build(data, predictions, x$attributes, x$keys, ref, skewed = skewed,
             offsets = offsets, ...)
}
