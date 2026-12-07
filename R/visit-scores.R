#' Visit-level scores as a data frame
#'
#' Recomputes the visit deviation scores and per-attribute contributions from
#' the residuals and parameters stored in an `hsps` object; neither data nor
#' predictions are needed and nothing is re-learned. With Mahalanobis
#' weighting, contributions include cross terms and can be negative; with
#' ECDF `top_k` scoring, `score` is the mean of the largest contributions,
#' not their sum.
#'
#' @param x An `hsps` object from [hsps()] or [score()].
#' @param row.names,optional Unused; part of the [as.data.frame()] generic.
#' @param ... Unused.
#' @param site_id,patient_id Optional site or patient identifier(s) to
#'   restrict the result to.
#'
#' @return A data frame with one row per visit: `site_id`, `patient_id`,
#'   `visit`, `score` and per attribute `contrib_*` and `resid_*`
#'   (standardized signed residual).
#' @export
as.data.frame.hsps <- function(x, row.names = NULL, optional = FALSE, ...,
                               site_id = NULL, patient_id = NULL) {
  visit_scores(x, site_id = site_id, patient_id = patient_id)
}

#' Visit-level scores of selected sites or patients
#'
#' @inheritParams as.data.frame.hsps
#' @return See [as.data.frame.hsps()].
#' @keywords internal
visit_scores <- function(x, site_id = NULL, patient_id = NULL) {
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
