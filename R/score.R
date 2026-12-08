#' Score a fitted model
#'
#' Predicts with the model and scores the predictions with [hsps()]. The
#' result holds scores only; the model is not attached. Pass
#' `predict(x, data)` to plots that show expected values.
#'
#' @param x A fitted model, e.g. from [autoencoder()].
#' @param data Long-format data to score; if `NULL`, the model's training
#'   data, looked up by name in `env` (see [hsps_dataref]).
#' @param env Environment to look up the training data in.
#' @param ... Passed to [hsps()]: `directions`, `weight`, `standardize`,
#'   `method` and the options of the selected method.
#'
#' @return An `hsps_funnel` or `hsps_ecdf` object, see [hsps()].
#' @export
score <- function(x, ...) {
  UseMethod("score")
}

#' @rdname score
#' @export
score.qtldeep_autoencoder <- function(x, data = NULL, env = parent.frame(),
                                      ...) {
  cols <- c(unname(x$keys), x$attributes)
  if (is.null(data)) {
    ref <- x$data_ref
    data <- as.data.frame(ref, env = env)
  } else {
    ref <- data_ref(data, substitute(data), cols)
  }
  hsps_build(data, stats::predict(x, newdata = data), x$attributes, x$keys,
             ref, ...)
}
