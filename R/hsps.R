#' Hierarchical study prediction scores (hsps)
#'
#' Model-agnostic scoring layer: takes observed values and predictions from
#' any model (LSTM autoencoder, GLM, PCA reconstruction, ...), computes
#' standardized signed residuals and visit-level deviation scores, and scores
#' sites and patients with the selected `method`. [score()] does the same for
#' a fitted [autoencoder()].
#'
#' Both result classes inherit from `hsps` and keep summaries, the parameters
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
#' counts observed values only.
#'
#' @section Attribute settings:
#' The data type of every attribute follows from its column and `types`; it
#' sets how observations and predictions are transformed (`transform`) and
#' how they become a standardized signed residual (`residuals`). Both can be
#' overridden per attribute; see [attribute_settings()] for the types,
#' defaults and choices.
#'
#' * Skewed attributes are scored on the log scale by default:
#'   observations and predictions are transformed with `log(x + offset)`,
#'   so a residual is a log ratio and a doubling counts the same at low and
#'   high values. `"sqrt"` scores on the square-root scale.
#' * `residuals = "sd"` divides the difference by the standard deviation of
#'   the observed values (with `standardize`); `"poisson"` divides it by the
#'   square root of the predicted count, the default for counts;
#'   `"deviance"` gives the signed square root of the Poisson deviance.
#' * Predictions below 0 of attributes that must be non-negative are set to
#'   0 with a warning; predicted counts below `1e-6` count as `1e-6`.
#'
#' @section Categorical attributes:
#' Factors, logical and character columns are categorical. Ordered factors
#' are ordinal and scored by rank; predictions are rank scores. Other
#' categorical attributes with two levels are binary: the observation is 1
#' for the second level (or `TRUE`) and 0 otherwise, and the prediction is
#' the probability of the second level. With more levels they are nominal:
#' `predictions` hold one probability column per level,
#' `<attribute>_<level>`, summing to 1.
#'
#' A nominal attribute has one signed residual per level, the indicator of
#' the observed level minus its predicted probability, so funnels show
#' which level is over- or under-reported. It contributes half the sum of
#' its squared level residuals (half Brier score) to the visit deviation
#' score and counts as one attribute; with two levels this equals the
#' binary score. Nominal attributes are scored two-sided only.
#'
#' @section Scoring methods:
#' `funnel()` and `quantile_threshold()` hold the settings passed as
#' `method`:
#' * `funnel()` (default; class `hsps_funnel`): visit deviation scores are
#'   transformed and averaged per site; the site mean is standardized against
#'   its exposure with a funnel z-score, so small sites are not over-flagged.
#'   Both sides are flagged: high means the model fits the site worse than
#'   expected, low means unusually well, e.g. too little variability, copied
#'   or imputed values. Signed residuals give z-scores per site or
#'   participant and attribute, flagged on the side(s) given by
#'   `directions`.
#' * `quantile_threshold()` (class `hsps_ecdf`): the paper's empirical
#'   quantile scoring. Visit deviation scores are aggregated to participants
#'   with `g1` and to sites with `g2`, and sites above the empirical quantile
#'   threshold are flagged. The threshold `alpha` is in deviation-score units
#'   and can be applied to new data scored with the same model, see
#'   [recalibrate_rolling()].
#'
#' @param data Data frame of observed values, one row per visit.
#' @param predictions Data frame with the same identifier columns and one
#'   column per attribute holding predictions on the observation scale, or
#'   level probabilities for nominal attributes, see section Categorical
#'   attributes. Rows are matched to `data` by the identifier columns.
#' @param attributes Character vector of attribute columns to score.
#' @inheritParams shared-params
#' @param weight Deviation-score weighting: `"identity"` (default) sums the
#'   squared standardized residuals; `"mahalanobis"` weights them by the
#'   inverse residual covariance, so deviations that break correlations left
#'   in the residuals count more. Mahalanobis helps most for per-attribute
#'   models such as regressions; reconstruction models leave residuals nearly
#'   uncorrelated. Its per-attribute contributions include cross terms and
#'   can be negative, so [inspect()] ratios and shares are approximate. See
#'   [deviation_scores_visit()].
#' @param standardize Divide the residuals of the scoring methods `"sd"`
#'   and `"brier"` by the pooled standard deviation of each observed
#'   attribute, or of each level indicator, so attributes measured in
#'   different units are comparable.
#' @param types Optional data types named by attribute, e.g.
#'   `c(alt = "skewed", n_ae = "count")`, see [attribute_settings()].
#' @param transform In `hsps()`: optional transformations named by
#'   attribute, overriding the defaults of the data types, see section
#'   Attribute settings. In `funnel()`: transformation of visit deviation
#'   scores before the funnel, `"log1p"`, `"log"` or `"none"`; deviation
#'   scores are right-skewed, and `log1p` tolerates the zero scores of
#'   direction masks.
#' @param residuals Optional scoring methods named by attribute, overriding
#'   the defaults of the data types, see section Attribute settings.
#' @param offsets Optional named offsets of log-transformed attributes for
#'   `log(x + offset)`; those not named get half their smallest positive
#'   observed value.
#' @param method Scoring method settings from `funnel()` (default) or
#'   `quantile_threshold()`, see section Scoring methods.
#'
#' @return An object of class `c("hsps_funnel", "hsps")` with `site_funnel`,
#'   `patient_funnel`, `attribute_scores`, `patient_attribute_scores` and
#'   `flags`, or `c("hsps_ecdf", "hsps")` with `patient_scores`,
#'   `site_scores`, `threshold` and `flags`; both with the learned `params`,
#'   `residuals` (one row per visit), the data reference `data_ref`,
#'   `counts` and the scoring settings `method`, the object from `funnel()`
#'   or `quantile_threshold()`; for the latter with `g2` as used. Attribute
#'   scores have one row per level of nominal attributes, identified by
#'   `level`.
#'
#'   `funnel()` and `quantile_threshold()` return the settings as objects of
#'   class `settings_funnel` or `settings_quantile_threshold`, both
#'   inheriting from `settings_scoring`.
#'
#' @seealso [score()] to score a fitted [autoencoder()], [inspect()] and
#'   [plot.hsps_funnel()] to explore the scores.
#'
#' @examples
#' sim <- simulate_trial(n_sites = 10, subjects_per_site = 5, n_visits = 4,
#'                       seed = 1)
#' trial <- sim$data
#' attrs <- sim$attributes$name
#'
#' # a naive model: every value is predicted by the study mean
#' pred <- trial
#' pred[attrs] <- lapply(trial[attrs], function(x) rep(mean(x), length(x)))
#'
#' # funnel scoring (default)
#' scr <- hsps(trial, pred, attrs)
#' scr
#'
#' # participant means as funnel exposure
#' scr_patients <- hsps(trial, pred, attrs,
#'                      method = funnel(exposure = "patients"))
#'
#' # the paper's empirical quantile scoring
#' scr_ecdf <- hsps(trial, pred, attrs, method = quantile_threshold(q = 0.9))
#' scr_ecdf
#'
#' # cumulative counts scored by Poisson residuals
#' scr_poisson <- hsps(trial, pred, attrs,
#'                     types = c(count1 = "cumulative_count"),
#'                     residuals = c(count1 = "poisson"))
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
                 transform = NULL,
                 residuals = NULL,
                 offsets = NULL,
                 method = funnel()) {
  keys <- c(site_id = site_id, subject_id = subject_id, visit = visit)
  ref <- data_ref(data, substitute(data), c(unname(keys), attributes))
  hsps_build(data, predictions, attributes, keys, ref,
             directions = directions, weight = weight,
             standardize = standardize, types = types,
             transform = transform, residuals = residuals,
             offsets = offsets, method = method)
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
                       transform = NULL,
                       residuals = NULL,
                       offsets = NULL,
                       method = funnel()) {
  weight <- match.arg(weight)
  # See ADR-0002, ADR-0003, ADR-0007, ADR-0010, ADR-0013, ADR-0016 and
  # ADR-0017.
  if (!inherits(method, "settings_scoring")) {
    stop("`method` must be funnel() or quantile_threshold().",
         call. = FALSE)
  }
  base <- hsps_base(data, predictions, attributes, keys, ref, directions,
                    weight, standardize, types, transform, residuals,
                    offsets)
  if (inherits(method, "settings_funnel")) {
    hsps_funnel(base, method)
  } else {
    hsps_ecdf(base, method)
  }
}

#' Residuals and parameters shared by all scoring methods
#'
#' @inheritParams hsps_build
#' @return A list with `residuals`, `params`, `directions`, `attributes`,
#'   `data_ref` and `counts`.
#' @keywords internal
hsps_base <- function(data, predictions, attributes, keys, ref, directions,
                      weight, standardize, types = NULL, transform = NULL,
                      residuals = NULL, offsets = NULL) {
  directions <- check_directions(directions, length(attributes))
  names(directions) <- attributes
  kinds <- attribute_kinds(data, attributes, types)
  settings <- resolve_settings(kinds$types, transform, residuals,
                               with_loss = FALSE)
  columns <- attribute_columns(kinds$types, kinds$levels)
  if (any(directions[kinds$types == "nominal"] != "two-sided")) {
    stop("Nominal attributes are scored two-sided only.", call. = FALSE)
  }
  m <- merge_predictions(data, predictions, keys, kinds$types, kinds$levels)
  scaled <- scoring_scale(m$obs, m$pred, settings, offsets)
  resid <- scoring_residuals(scaled$obs, scaled$pred, settings, columns,
                             standardize)
  single <- !columns %in% columns[duplicated(columns)]
  params <- list(
    scale = resid$scale,
    Sigma = if (weight == "mahalanobis") {
      stats::cov(direction_mask(resid$residuals[, single, drop = FALSE],
                                directions[columns[single]]),
                 use = "pairwise.complete.obs")
    },
    keys = keys,
    weight = weight,
    types = kinds$types,
    levels = kinds$levels,
    columns = columns,
    settings = settings,
    offset = scaled$offset
  )
  resid <- resid$residuals
  colnames(resid) <- paste0("resid_", names(columns))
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
#'   attribute `contrib_*` and `resid_*` (standardized signed residual; one
#'   per level of a nominal attribute, `resid_<attribute>_<level>`).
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
  print_settings(x$params$settings)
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
  if (!inherits(x$method, "settings_scoring")) {
    stop("Invalid `hsps`: `method` must be scoring settings from funnel() ",
         "or quantile_threshold().", call. = FALSE)
  }
  x
}
