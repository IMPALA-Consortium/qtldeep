#' Hierarchical study prediction scores (hsps)
#'
#' Model-agnostic scoring layer: takes observed values and predictions from
#' any model (LSTM autoencoder, GLM, PCA reconstruction, ...), computes
#' standardized signed residuals and visit-level deviation scores, and scores
#' sites and patients with the selected `method`. [score()] does the same for
#' a fitted [autoencoder()].
#'
#' * `"funnel"` (class `hsps_funnel`): visit deviation scores are transformed
#'   (default `log1p`) and averaged per site; the site mean is standardized
#'   against its exposure with [funnel_score()], so small sites are not
#'   over-flagged. Both sides are flagged: high means the model fits the site
#'   worse than expected, low means unusually well, e.g. too little
#'   variability, copied or imputed values. `attribute_scores` and
#'   `patient_attribute_scores` hold signed funnel z-scores per site or
#'   patient and attribute, flagged on the side(s) given by `directions`.
#'   See ADR-0003.
#' * `"ecdf"` (class `hsps_ecdf`): the paper's empirical quantile scoring.
#'   Visit deviation scores are aggregated to patients with `g1` and to sites
#'   with `g2`, and sites above the empirical quantile threshold from
#'   [calibrate_threshold()] are flagged. See ADR-0007.
#'
#' Both classes inherit from `hsps` and keep summaries, the parameters
#' learned while scoring (attribute standard deviations, residual covariance
#' for Mahalanobis weighting) and the signed standardized residuals per
#' visit, so [as.data.frame.hsps()] and [inspect()] need neither data nor
#' predictions. The observed data is referenced by name, see [hsps_dataref];
#' pass predictions to [plot.hsps_funnel()] where a plot shows them.
#'
#' Flags are per site and per attribute without multiplicity adjustment.
#'
#' Observations may be missing; predictions may not be missing where a value
#' is observed. A missing observation gives a missing residual. Visit
#' deviation scores use the observed attributes, rescaled to all attributes;
#' visits without any observed attribute are not scored. Funnel exposure
#' counts observed values only. See ADR-0010.
#'
#' Attributes declared `"skewed"` in `types` are scored on the log scale:
#' observations and predictions are transformed with `log(x + offset)`, so a
#' residual is a log ratio and a doubling counts the same at low and high
#' values. Predictions below 0 are set to 0 with a warning. See ADR-0013.
#'
#' @param data Long-format data frame of observed values, one row per visit.
#' @param predictions Data frame with the same identifier columns and one
#'   column per attribute holding predictions on the observation scale.
#'   Rows are matched to `data` by the identifier columns.
#' @param attributes Character vector of attribute columns to score.
#' @inheritParams shared-params
#' @param weight Deviation-score weighting: `"identity"` (default) sums the
#'   squared standardized residuals; `"mahalanobis"` weights them by the
#'   inverse residual covariance, so deviations that break correlations left
#'   in the residuals count more. Mahalanobis helps most for per-attribute
#'   models such as regressions; reconstruction models leave residuals nearly
#'   uncorrelated. Its per-attribute contributions include cross terms and
#'   can be negative, so [inspect()] ratios and shares are approximate. See
#'   [deviation_scores_visit()] and ADR-0003.
#' @param standardize Divide observations and predictions by the pooled
#'   standard deviation of each observed attribute so attributes measured in
#'   different units are comparable.
#' @param types Optional named character vector of data types,
#'   `"continuous"` or `"skewed"` (positive and skewed, e.g. most laboratory
#'   values); attributes not named are continuous.
#' @param offsets Optional named offsets of skewed attributes for
#'   `log(x + offset)`; skewed attributes not named get half their smallest
#'   positive observed value.
#' @param method Scoring method: `"funnel"` or `"ecdf"`.
#' @param ... Options of the selected method.
#'
#'   `"funnel"`:
#'   * `thresholds`: funnel z-score cut-offs, see [flag_z()]; default
#'     `c(-3, -2, 2, 3)`.
#'   * `exposure`: funnel unit, `"visits"` (default; each visit is a unit) or
#'     `"patients"` (patient means are the units).
#'   * `transform`: transformation of visit deviation scores before the
#'     funnel, `"log1p"` (default), `"log"` or `"none"`. Deviation scores are
#'     right-skewed; `log1p` tolerates the zero scores of direction masks.
#'
#'   `"ecdf"`:
#'   * `top_k`: optional mean-of-top-k visit scoring; the visit deviation
#'     score is the mean of the `top_k` largest attribute contributions, so
#'     one strongly deviating attribute is not diluted by many others. Needs
#'     `weight = "identity"`; [inspect()] shares still describe all
#'     attributes.
#'   * `g1`: patient-level aggregation (Equation 4), `"mean"` (default),
#'     `"median"`, `"sum"` or `"max"`, see [aggregate_patient()].
#'   * `g2`: site-level aggregation (Equation 5), `"mean"`, `"trimmed"` or
#'     `"median"`; if `NULL` (default), chosen from site sizes via
#'     [recommend_g2()].
#'   * `trim`: trim fraction when `g2 = "trimmed"`; default 0.10.
#'   * `q`: target upper-tail probability for the threshold; tuned by
#'     cross-validation when `labels` are supplied and `q = NULL`.
#'   * `labels`: optional logical/0-1 vector of true site labels, named by
#'     site; unnamed labels must follow the sorted site identifiers.
#'   * `metric`: criterion for tuning `q`, `"f1"` (default), `"precision"`
#'     or `"recall"`.
#'   * `folds`: cross-validation folds; default 5.
#'
#'   The threshold `alpha` is in deviation-score units and can be applied to
#'   new data scored with the same model, see [recalibrate_rolling()].
#'
#' @return An object of class `c("hsps_funnel", "hsps")` with `site_funnel`,
#'   `patient_funnel`, `attribute_scores`, `patient_attribute_scores` and
#'   `flags`, or `c("hsps_ecdf", "hsps")` with `patient_scores`,
#'   `site_scores`, `threshold` and `flags`; both with the learned `params`,
#'   `residuals` (one row per visit), the data reference `data_ref`,
#'   `counts`, `method` and the scoring settings.
#' @export
hsps <- function(data,
                 predictions,
                 attributes,
                 site_id = "site_id",
                 subject_id = "subject_id",
                 visit = "visit",
                 directions = "two-sided",
                 weight = c("identity", "mahalanobis"),
                 standardize = TRUE,
                 types = NULL,
                 offsets = NULL,
                 method = c("funnel", "ecdf"),
                 ...) {
  keys <- c(site_id = site_id, subject_id = subject_id, visit = visit)
  ref <- data_ref(data, substitute(data), c(unname(keys), attributes))
  hsps_build(data, predictions, attributes, keys, ref,
             directions = directions, weight = weight,
             standardize = standardize, types = types, offsets = offsets,
             method = method, ...)
}

#' Score data and predictions with a given data reference
#'
#' Shared by [hsps()] and [score()], which record the data reference
#' differently.
#'
#' @inheritParams hsps
#' @param keys Named identifier columns: `site_id`, `subject_id`, `visit`.
#' @param ref An `hsps_dataref` for `data`.
#' @return An `hsps_funnel` or `hsps_ecdf` object.
#' @keywords internal
hsps_build <- function(data, predictions, attributes, keys, ref,
                       directions = "two-sided",
                       weight = c("identity", "mahalanobis"),
                       standardize = TRUE,
                       types = NULL,
                       offsets = NULL,
                       method = c("funnel", "ecdf"),
                       ...) {
  weight <- match.arg(weight)
  method <- match.arg(method)
  base <- hsps_base(data, predictions, attributes, keys, ref, directions,
                    weight, standardize, types, offsets)
  switch(method,
    funnel = hsps_funnel(base, ...),
    ecdf = hsps_ecdf(base, ...)
  )
}

#' Residuals and parameters shared by all scoring methods
#'
#' @inheritParams hsps_build
#' @return A list with `residuals`, `params`, `directions`, `attributes`,
#'   `data_ref` and `counts`.
#' @keywords internal
hsps_base <- function(data, predictions, attributes, keys, ref, directions,
                      weight, standardize, types = NULL, offsets = NULL) {
  directions <- check_directions(directions, length(attributes))
  names(directions) <- attributes
  m <- merge_predictions(data, predictions, keys, attributes)
  logged <- log_skewed(m$obs, m$pred, types, offsets)
  params <- learn_scoring_params(logged$obs, logged$pred, directions, weight,
                                 standardize)
  params$keys <- keys
  params$weight <- weight
  params$types <- logged$types
  params$offset <- logged$offset
  resid <- sweep(logged$obs - logged$pred, 2L, params$scale, `/`)
  colnames(resid) <- paste0("resid_", attributes)
  residuals <- cbind(m$ids, as.data.frame(resid))
  rownames(residuals) <- NULL
  visit_df <- score_residuals(residuals, params, directions)
  params$contrib_mean <- stats::setNames(
    colMeans(visit_df[paste0("contrib_", attributes)], na.rm = TRUE),
    attributes
  )
  list(
    residuals = residuals,
    params = params,
    directions = directions,
    attributes = attributes,
    data_ref = ref,
    counts = c(sites = length(unique(residuals$site_id)),
               patients = length(unique(residuals$patient_id)),
               visits = nrow(residuals))
  )
}

#' Visit-level deviation scores as a data frame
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
#'   `visit`, `score`, `n_observed` (number of observed attributes) and per
#'   attribute `contrib_*` and `resid_*` (standardized signed residual).
#' @export
as.data.frame.hsps <- function(x, row.names = NULL, optional = FALSE, ...,
                               site_id = NULL, patient_id = NULL) {
  visit_deviation_scores(x, site_id = site_id, patient_id = patient_id)
}

#' Visit-level deviation scores of selected sites or patients
#'
#' @inheritParams as.data.frame.hsps
#' @return See [as.data.frame.hsps()].
#' @keywords internal
visit_deviation_scores <- function(x, site_id = NULL, patient_id = NULL) {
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

#' Print the shared header of hsps objects
#'
#' @param x An `hsps` object.
#' @param settings One line describing the scoring method.
#' @return `x`, invisibly.
#' @keywords internal
print_hsps_header <- function(x, settings) {
  cat("hsps: hierarchical study prediction scores\n")
  cat("  ", settings, "\n", sep = "")
  cat("  sites:", x$counts[["sites"]], "| patients:",
      x$counts[["patients"]], "| visits:", x$counts[["visits"]], "\n")
  offset <- x$params$offset
  if (length(offset) > 0L) {
    cat("  log scale:", paste0(names(offset), " (offset ",
                               signif(offset, 3), ")", collapse = ", "),
        "\n")
  }
  invisible(x)
}

#' @rdname qtldeep-classes
new_hsps <- function(x, class = character()) {
  stopifnot(is.list(x))
  structure(x, class = c(class, "hsps"))
}

#' @rdname qtldeep-classes
validate_hsps <- function(x) {
  check_fields(x, c("method", "flags", "directions", "attributes", "params",
                    "residuals", "data_ref", "counts"), "hsps")
  if (!inherits(x$data_ref, "hsps_dataref")) {
    stop("Invalid `hsps`: `data_ref` must be an hsps_dataref.",
         call. = FALSE)
  }
  x
}
