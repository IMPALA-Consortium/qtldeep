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
#' @param types,offsets Optional data types and log offsets, see [hsps()];
#'   by default those of the model, so skewed attributes are scored on the
#'   log scale the model was trained on.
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
                                      types = NULL, offsets = NULL, ...) {
  cols <- c(unname(x$keys), x$time, x$attributes)
  if (is.null(data)) {
    ref <- x$data_ref
    data <- as.data.frame(ref, env = env)
  } else {
    ref <- data_ref(data, substitute(data), cols)
  }
  prep <- x$prep
  types <- types %||% prep$types
  if (is.null(offsets)) {
    skewed <- check_prep_types(types, x$attributes) == "skewed" &
      prep$types == "skewed"
    offsets <- prep$offset[skewed]
  }
  hsps_build(data, stats::predict(x, newdata = data), x$attributes, x$keys,
             ref, types = types, offsets = offsets, ...)
}
