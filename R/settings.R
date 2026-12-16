#' Settings objects
#'
#' Settings of a model ([lstm()], [feedforward()]) or a scoring method
#' ([funnel()], [quantile_threshold()]). They are passed to [autoencoder()]
#' and [hsps()] or [score()], and kept in the results as `model` and
#' `method`. Settings derived from the data are marked `(derived)`.
#'
#' @param x A settings object.
#' @param ... Unused.
#' @return `x`, invisibly.
#' @export
print.settings <- function(x, ...) {
  cat(sub("^settings_", "", class(x)[1L]), "settings\n")
  settings <- vapply(unclass(x), function(v) {
    if (is.null(v)) "NULL" else paste(format(v), collapse = ", ")
  }, character(1L))
  is_derived <- names(settings) %in% attr(x, "derived")
  settings[is_derived] <- paste(settings[is_derived], "(derived)")
  cat(paste0("  ", names(settings), ": ", settings, "\n"), sep = "")
  invisible(x)
}
