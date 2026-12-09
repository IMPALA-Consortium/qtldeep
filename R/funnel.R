#' @rdname hsps
#' @param thresholds Funnel z-score cut-offs: lower red, lower amber, upper
#'   amber and upper red, see [flag_z()].
#' @param exposure Funnel unit: `"visits"` (each visit is a unit) or
#'   `"patients"` (participant means are the units).
#' @param transform Transformation of visit deviation scores before the
#'   funnel: `"log1p"`, `"log"` or `"none"`. Deviation scores are
#'   right-skewed; `log1p` tolerates the zero scores of direction masks.
#' @export
funnel <- function(thresholds = c(-3, -2, 2, 3),
                   exposure = c("visits", "patients"),
                   transform = c("log1p", "log", "none")) {
  check_thresholds(thresholds)
  structure(
    list(thresholds = thresholds, exposure = match.arg(exposure),
         transform = match.arg(transform)),
    class = c("qtldeep_funnel", "qtldeep_method")
  )
}

#' @export
print.qtldeep_method <- function(x, ...) {
  print.qtldeep_model(x, ...)
}
