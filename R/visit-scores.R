#' Visit-level scores
#'
#' Recomputes the visit deviation scores and per-attribute contributions from
#' the residuals and parameters stored in an `hsps` object; neither data nor
#' predictions are needed and nothing is re-learned.
#'
#' @param x An `hsps` object from [hsps()] or [monitor()].
#' @param ... Passed to methods.
#' @param site_id,patient_id Optional site or patient identifier(s) to
#'   restrict the result to.
#'
#' @return A data frame with one row per visit: `site_id`, `patient_id`,
#'   `visit`, `score` and per attribute `contrib_*` and `resid_*`
#'   (standardized signed residual).
#' @export
visit_scores <- function(x, ...) {
  UseMethod("visit_scores")
}

#' @rdname visit_scores
#' @export
visit_scores.hsps <- function(x, site_id = NULL, patient_id = NULL, ...) {
  res <- x$residuals
  if (!is.null(site_id)) {
    check_site_id(site_id, unique(res$site_id))
    res <- res[res$site_id %in% site_id, , drop = FALSE]
  }
  if (!is.null(patient_id)) {
    unknown <- setdiff(patient_id, res$patient_id)
    if (length(unknown) > 0L) {
      stop("Unknown patients: ", paste(unknown, collapse = ", "),
           call. = FALSE)
    }
    res <- res[res$patient_id %in% patient_id, , drop = FALSE]
  }
  score_residuals(res, x$params, x$directions)
}
