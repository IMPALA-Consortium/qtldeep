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
#'   Visit scores are aggregated to patients with `g1` and to sites with
#'   `g2`, and sites above the empirical quantile threshold from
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
#' @param data Long-format data frame of observed values, one row per visit.
#' @param predictions Data frame with the same identifier columns and one
#'   column per attribute holding predictions on the observation scale.
#'   Rows are matched to `data` by the identifier columns.
#' @param attributes Character vector of attribute columns to score.
#' @param site_id,subject_id,visit Names of the identifier columns.
#' @param directions Per-attribute risk directions (`"two-sided"`, `"under"`
#'   or `"over"`); recycled.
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
#'   * `top_k`: optional mean-of-top-k visit scoring; the visit score is the
#'     mean of the `top_k` largest attribute contributions, so one strongly
#'     deviating attribute is not diluted by many others. Needs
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
#'   * `labels`: optional named logical/0-1 vector of true site labels.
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
                 method = c("funnel", "ecdf"),
                 ...) {
  keys <- c(site_id = site_id, subject_id = subject_id, visit = visit)
  ref <- data_ref(data, substitute(data), c(unname(keys), attributes))
  hsps_build(data, predictions, attributes, keys, ref,
             directions = directions, weight = weight,
             standardize = standardize, method = method, ...)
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
                       method = c("funnel", "ecdf"),
                       ...) {
  weight <- match.arg(weight)
  method <- match.arg(method)
  base <- hsps_base(data, predictions, attributes, keys, ref, directions,
                    weight, standardize)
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
                      weight, standardize) {
  directions <- check_directions(directions, length(attributes))
  names(directions) <- attributes
  m <- merge_predictions(data, predictions, keys, attributes)
  params <- learn_scoring_params(m$obs, m$pred, directions, weight,
                                 standardize)
  params$keys <- keys
  params$weight <- weight
  resid <- sweep(m$obs - m$pred, 2L, params$scale, `/`)
  colnames(resid) <- paste0("resid_", attributes)
  residuals <- cbind(m$ids, as.data.frame(resid))
  rownames(residuals) <- NULL
  visit_df <- score_residuals(residuals, params, directions)
  params$contrib_mean <- stats::setNames(
    colMeans(visit_df[paste0("contrib_", attributes)]), attributes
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

#' Funnel scoring of hsps residuals
#'
#' @param base Output of [hsps_base()].
#' @param thresholds,exposure,transform See `...` in [hsps()].
#' @return An `hsps_funnel` object.
#' @keywords internal
hsps_funnel <- function(base,
                        thresholds = c(-3, -2, 2, 3),
                        exposure = c("visits", "patients"),
                        transform = c("log1p", "log", "none")) {
  exposure <- match.arg(exposure)
  transform <- match.arg(transform)
  check_thresholds(thresholds)
  attributes <- base$attributes
  directions <- base$directions
  visit_df <- score_residuals(base$residuals, base$params, directions)

  unit_value <- transform_scores(visit_df$score, transform)
  site_funnel <- funnel_by_unit(unit_value, visit_df, exposure)
  site_funnel$flag <- flag_z(site_funnel$z, thresholds)

  patient_funnel <- funnel_score(unit_value, visit_df$patient_id)
  pf_params <- attr(patient_funnel, "params")
  patient_funnel <- data.frame(
    patient_id = patient_funnel$group,
    site_id = visit_df$site_id[match(patient_funnel$group,
                                     visit_df$patient_id)],
    patient_funnel[c("exposure", "metric", "z0", "z")],
    flag = flag_z(patient_funnel$z, thresholds),
    stringsAsFactors = FALSE
  )
  attr(patient_funnel, "params") <- pf_params

  attr_list <- lapply(attributes, function(a) {
    out <- funnel_by_unit(visit_df[[paste0("resid_", a)]], visit_df,
                          exposure)
    out$attribute <- a
    out$direction <- directions[[a]]
    out$flag <- flag_z(out$z, thresholds, side = directions[[a]])
    out
  })
  attribute_scores <- do.call(rbind, attr_list)
  attribute_scores <- attribute_scores[, c("site_id", "attribute",
                                           "direction", "exposure", "metric",
                                           "z", "flag")]
  rownames(attribute_scores) <- NULL
  attr(attribute_scores, "params") <- stats::setNames(
    lapply(attr_list, attr, "params"), attributes
  )

  pat_attr_list <- lapply(attributes, function(a) {
    funnel_score(visit_df[[paste0("resid_", a)]], visit_df$patient_id)
  })
  patient_attribute_scores <- do.call(rbind, Map(function(out, a) {
    data.frame(
      patient_id = out$group,
      site_id = visit_df$site_id[match(out$group, visit_df$patient_id)],
      attribute = a,
      direction = directions[[a]],
      out[c("exposure", "metric", "z")],
      flag = flag_z(out$z, thresholds, side = directions[[a]]),
      stringsAsFactors = FALSE
    )
  }, pat_attr_list, attributes))
  rownames(patient_attribute_scores) <- NULL
  attr(patient_attribute_scores, "params") <- stats::setNames(
    lapply(pat_attr_list, attr, "params"), attributes
  )

  flags <- validate_hsps_flags(new_hsps_flags(data.frame(
    site_id = site_funnel$site_id,
    score = site_funnel$z,
    threshold = ifelse(site_funnel$z < 0, thresholds[2L], thresholds[3L]),
    flag = site_funnel$flag,
    flagged = site_funnel$flag != 0L,
    row.names = NULL,
    stringsAsFactors = FALSE
  )))

  validate_hsps_funnel(new_hsps(c(base, list(
    method = "funnel",
    site_funnel = site_funnel,
    patient_funnel = patient_funnel,
    attribute_scores = attribute_scores,
    patient_attribute_scores = patient_attribute_scores,
    flags = flags,
    thresholds = thresholds,
    exposure = exposure,
    transform = transform
  )), class = "hsps_funnel"))
}

#' Match observations and predictions by identifier columns
#'
#' @param data,predictions Data frames with the `keys` and `attributes`
#'   columns.
#' @param keys Named identifier columns: `site_id`, `subject_id`, `visit`.
#' @param attributes Attribute columns.
#' @return A list with `ids` (site, patient and visit per row, ordered by
#'   patient and visit) and the numeric matrices `obs` and `pred`.
#' @keywords internal
merge_predictions <- function(data, predictions, keys, attributes) {
  key_cols <- unname(keys)
  for (nm in c("data", "predictions")) {
    df <- get(nm)
    stopifnot(is.data.frame(df))
    missing_cols <- setdiff(c(key_cols, attributes), names(df))
    if (length(missing_cols) > 0L) {
      stop("`", nm, "` is missing columns: ",
           paste(missing_cols, collapse = ", "), call. = FALSE)
    }
    if (anyDuplicated(df[, key_cols, drop = FALSE])) {
      stop("`", nm, "` has duplicated ", paste(key_cols, collapse = "/"),
           " rows.", call. = FALSE)
    }
  }
  merged <- merge(data[, c(key_cols, attributes), drop = FALSE],
                  predictions[, c(key_cols, attributes), drop = FALSE],
                  by = key_cols, suffixes = c(".obs", ".pred"), sort = FALSE)
  if (nrow(merged) != nrow(data)) {
    stop(nrow(data) - nrow(merged), " rows of `data` have no matching ",
         "prediction.", call. = FALSE)
  }
  merged <- merged[order(merged[[keys[["subject_id"]]]],
                         merged[[keys[["visit"]]]]), , drop = FALSE]
  obs <- as.matrix(merged[, paste0(attributes, ".obs"), drop = FALSE])
  pred <- as.matrix(merged[, paste0(attributes, ".pred"), drop = FALSE])
  storage.mode(obs) <- storage.mode(pred) <- "numeric"
  colnames(obs) <- colnames(pred) <- attributes
  if (anyNA(obs) || anyNA(pred)) {
    stop("Scoring requires complete observations and predictions; ",
         "missing-value handling is not implemented yet.", call. = FALSE)
  }
  ids <- data.frame(
    site_id = as.character(merged[[keys[["site_id"]]]]),
    patient_id = as.character(merged[[keys[["subject_id"]]]]),
    visit = merged[[keys[["visit"]]]],
    stringsAsFactors = FALSE
  )
  list(ids = ids, obs = obs, pred = pred)
}

#' Learn the scoring parameters
#'
#' @param obs,pred Observed and predicted matrices on the data scale.
#' @param directions Risk direction per attribute.
#' @param weight Deviation-score weighting.
#' @param standardize Divide by the pooled standard deviation of `obs`.
#' @return A list with `scale` (per-attribute divisor) and `Sigma` (for
#'   `weight = "mahalanobis"`).
#' @keywords internal
learn_scoring_params <- function(obs, pred, directions, weight,
                                 standardize) {
  scale <- stats::setNames(rep(1, ncol(obs)), colnames(obs))
  if (standardize) {
    scale <- apply(obs, 2L, stats::sd)
    scale[!is.finite(scale) | scale <= 0] <- 1
  }
  obs <- sweep(obs, 2L, scale, `/`)
  pred <- sweep(pred, 2L, scale, `/`)
  list(
    scale = scale,
    Sigma = if (weight == "mahalanobis") {
      stats::cov(direction_mask(obs - pred, directions),
                 use = "pairwise.complete.obs")
    }
  )
}

#' Visit-level scores from stored residuals
#'
#' @param residuals Data frame with `site_id`, `patient_id`, `visit` and the
#'   standardized signed residuals `resid_*`.
#' @param params Learned parameters, see [learn_scoring_params()], plus
#'   `weight` and optionally `top_k`.
#' @param directions Risk direction per attribute.
#' @return `residuals` with `score` and per attribute `contrib_*` added.
#' @keywords internal
score_residuals <- function(residuals, params, directions) {
  attributes <- names(directions)
  r <- as.matrix(residuals[paste0("resid_", attributes)])
  colnames(r) <- attributes
  # Only obs - pred enters the score, so residuals against zero suffice.
  vs <- deviation_scores_visit(
    r, matrix(0, nrow(r), ncol(r), dimnames = dimnames(r)),
    directions = directions, weight = params$weight, top_k = params$top_k,
    Sigma = params$Sigma
  )
  contrib <- as.data.frame(vs$contributions)
  names(contrib) <- paste0("contrib_", attributes)
  out <- cbind(residuals[c("site_id", "patient_id", "visit")],
               score = vs$score, contrib,
               residuals[paste0("resid_", attributes)])
  rownames(out) <- NULL
  out
}

#' Transform visit deviation scores before the funnel
#'
#' @param x Visit deviation scores.
#' @param transform `"log1p"`, `"log"` or `"none"`.
#' @return Transformed scores.
#' @keywords internal
transform_scores <- function(x, transform) {
  switch(transform,
    log1p = log1p(x),
    log = {
      if (any(x <= 0)) {
        stop("`transform = \"log\"` needs strictly positive deviation ",
             "scores; use \"log1p\".", call. = FALSE)
      }
      log(x)
    },
    none = x
  )
}

#' Funnel scores per site
#'
#' @param value Visit-level values.
#' @param visit_df Visit-level data with `site_id` and `patient_id`.
#' @param exposure `"visits"` (visits are units) or `"patients"` (patient
#'   means are units).
#' @return Output of [funnel_score()] with `group` renamed to `site_id`.
#' @keywords internal
funnel_by_unit <- function(value, visit_df, exposure) {
  if (exposure == "patients") {
    pat_mean <- tapply(value, visit_df$patient_id, mean)
    site <- visit_df$site_id[match(names(pat_mean), visit_df$patient_id)]
    value <- as.numeric(pat_mean)
  } else {
    site <- visit_df$site_id
  }
  out <- funnel_score(value, site)
  names(out)[names(out) == "group"] <- "site_id"
  out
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
  invisible(x)
}

#' @export
print.hsps_funnel <- function(x, ...) {
  print_hsps_header(x, paste0(
    "funnel (exposure: ", x$exposure, ", transform: ", x$transform,
    ", thresholds: ", paste(x$thresholds, collapse = "/"), ")"
  ))
  n_flag <- sum(x$flags$flagged)
  cat("  flagged sites:", n_flag, "\n")
  if (n_flag > 0) {
    flagged <- x$flags[x$flags$flagged, , drop = FALSE]
    flagged <- flagged[order(-abs(flagged$score)), , drop = FALSE]
    groups <- split(flagged, ifelse(flagged$score < 0, "lower than expected",
                                    "higher than expected"))
    for (g in rev(names(groups))) {
      cat("   ", g, ":\n", sep = "")
      gr <- groups[[g]]
      for (i in seq_len(nrow(gr))) {
        cat("   - ", gr$site_id[i], " (score ", signif(gr$score[i], 4),
            ")\n", sep = "")
      }
    }
  }
  n_attr <- sum(x$attribute_scores$flag != 0L)
  cat("  flagged site x attribute combinations:", n_attr, "\n")
  if (!is.null(x$patient_funnel)) {
    pf <- x$patient_funnel$flag
    cat("  flagged patients:", sum(pf != 0L), paste0("(", sum(pf > 0L),
        " higher, ", sum(pf < 0L), " lower than expected)"), "\n")
  }
  if (!is.null(x$patient_attribute_scores)) {
    cat("  flagged patient x attribute combinations:",
        sum(x$patient_attribute_scores$flag != 0L), "\n")
  }
  invisible(x)
}
