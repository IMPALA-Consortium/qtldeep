#' Hierarchical study prediction scores (hsps)
#'
#' Model-agnostic scoring layer: takes observed values and predictions from
#' any model (LSTM autoencoder, GLM, PCA reconstruction, ...) and computes
#' visit-level deviation scores, site-level scores and flags, plus signed
#' per-attribute site z-scores for [inspect()]. [monitor()] calls this after
#' fitting the LSTM autoencoder.
#'
#' Two site-level scoring methods are always computed; `score` selects which
#' one drives `flags`:
#'
#' * `"funnel"`: visit deviation scores are transformed (default `log1p`) and
#'   averaged per site; the site mean is standardized against its exposure
#'   with [funnel_score()], so small sites are not over-flagged. Both sides
#'   are flagged: high means the model fits the site worse than expected,
#'   low means unusually well, e.g. too little variability, copied or imputed
#'   values. Low flags need mid-size or large sites, because transformed
#'   deviation scores are bounded at 0.
#' * `"ecdf"`: visit scores are aggregated with `g1`/`g2` and flagged above
#'   the empirical quantile threshold from [calibrate_threshold()]. The
#'   threshold `alpha` is kept in deviation-score units, so it can be applied
#'   to new data scored with the same model.
#'
#' `attribute_scores` always holds signed funnel z-scores per site and
#' attribute; the attribute's `directions` entry decides which side is
#' flagged. `patient_funnel` holds the same deviation-score funnel at patient
#' level, with each patient's visits as units, so patients with few visits
#' need a larger mean deviation to be flagged. `patient_attribute_scores`
#' holds signed funnel z-scores per patient and attribute.
#'
#' The result keeps summaries, the parameters learned while scoring
#' (attribute standard deviations, weighting variances or covariance) and the
#' signed standardized residuals per visit, so [visit_scores()] and
#' [inspect()] need neither data nor predictions. The observed data is
#' referenced by name, see [hsps_dataref], for plots of raw values; pass the
#' predictions to [plot.hsps()] where a plot shows them.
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
#' @param weight Deviation-score weighting, see [deviation_scores_visit()].
#' @param top_k Optional mean-of-top-k scoring, see [deviation_scores_visit()].
#' @param score Site-level scoring method that drives `flags`: `"funnel"` or
#'   `"ecdf"`.
#' @param thresholds Funnel z-score cut-offs, see [flag_z()].
#' @param exposure Funnel unit: `"visits"` (each visit is a unit) or
#'   `"patients"` (patient means are the units).
#' @param transform Transformation of visit deviation scores before the
#'   funnel: `"log1p"`, `"log"` or `"none"`. Deviation scores are right-skewed;
#'   `log1p` tolerates the zero scores produced by direction masks.
#' @param standardize Divide observations and predictions by the pooled
#'   standard deviation of each observed attribute so attributes measured in
#'   different units are comparable.
#' @param g1,g2,trim,q,labels,metric,folds ECDF scoring options, see
#'   [monitor()].
#'
#' @return An object of class `hsps` with `patient_scores`,
#'   `site_scores` (ECDF aggregation), `threshold`, `site_funnel`,
#'   `patient_funnel`, `attribute_scores`, `patient_attribute_scores`,
#'   `flags`, the learned `params`, `residuals` (one row per visit), the data
#'   reference `data_ref`, `counts` and the scoring settings.
#' @export
hsps <- function(data,
                 predictions,
                 attributes,
                 site_id = "site_id",
                 subject_id = "subject_id",
                 visit = "visit",
                 directions = "two-sided",
                 weight = c("identity", "variance", "mahalanobis"),
                 top_k = NULL,
                 score = c("funnel", "ecdf"),
                 thresholds = c(-3, -2, 2, 3),
                 exposure = c("visits", "patients"),
                 transform = c("log1p", "log", "none"),
                 standardize = TRUE,
                 g1 = c("mean", "median", "sum", "max"),
                 g2 = NULL,
                 trim = 0.10,
                 q = NULL,
                 labels = NULL,
                 metric = c("f1", "precision", "recall"),
                 folds = 5L) {
  weight <- match.arg(weight)
  score <- match.arg(score)
  exposure <- match.arg(exposure)
  transform <- match.arg(transform)
  g1 <- match.arg(g1)
  metric <- match.arg(metric)
  check_thresholds(thresholds)
  directions <- check_directions(directions, length(attributes))
  names(directions) <- attributes

  keys <- c(site_id = site_id, subject_id = subject_id, visit = visit)
  ref_data <- data_ref(data, substitute(data), c(unname(keys), attributes))
  m <- merge_predictions(data, predictions, keys, attributes)
  params <- learn_scoring_params(m$obs, m$pred, directions, weight,
                                 standardize)
  params$keys <- keys
  params$weight <- weight
  params$top_k <- top_k
  resid <- sweep(m$obs - m$pred, 2L, params$scale, `/`)
  colnames(resid) <- paste0("resid_", attributes)
  residuals <- cbind(m$ids, as.data.frame(resid))
  rownames(residuals) <- NULL
  visit_df <- score_residuals(residuals, params, directions)
  params$contrib_mean <- stats::setNames(
    colMeans(visit_df[paste0("contrib_", attributes)]), attributes
  )

  # ECDF path (paper's hierarchical aggregation).
  pat <- aggregate_patient(visit_df, g1 = g1)
  pat$site_id <- visit_df$site_id[match(pat$patient_id, visit_df$patient_id)]
  if (is.null(g2)) {
    # A single g2 keeps E_site comparable across sites for the shared ECDF.
    g2_site <- recommend_g2(as.integer(table(pat$site_id)))
    g2 <- names(which.max(table(g2_site)))
  } else {
    g2 <- match.arg(g2, c("mean", "trimmed", "median"))
  }
  site <- aggregate_site(pat, g2 = g2, trim = trim)
  score_vec <- stats::setNames(site$E_site, site$site_id)
  calibrate <- function() {
    calibrate_threshold(score_vec, q = q, labels = labels, metric = metric,
                        folds = folds)
  }
  thr <- if (score == "ecdf") calibrate() else suppressMessages(calibrate())

  # Funnel paths.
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

  if (score == "funnel") {
    flags <- validate_hsps_flags(new_hsps_flags(data.frame(
      site_id = site_funnel$site_id,
      score = site_funnel$z,
      threshold = ifelse(site_funnel$z < 0, thresholds[2L], thresholds[3L]),
      flag = site_funnel$flag,
      flagged = site_funnel$flag != 0L,
      row.names = NULL,
      stringsAsFactors = FALSE
    )))
  } else {
    flags <- flag_sites(site, thr)
  }

  validate_hsps(new_hsps(list(
    patient_scores = pat,
    site_scores = site,
    threshold = thr,
    site_funnel = site_funnel,
    patient_funnel = patient_funnel,
    attribute_scores = attribute_scores,
    patient_attribute_scores = patient_attribute_scores,
    flags = flags,
    directions = directions,
    attributes = attributes,
    score = score,
    thresholds = thresholds,
    exposure = exposure,
    transform = transform,
    g1 = g1,
    g2 = g2,
    params = params,
    residuals = residuals,
    data_ref = ref_data,
    counts = c(sites = length(unique(visit_df$site_id)),
               patients = length(unique(visit_df$patient_id)),
               visits = nrow(visit_df))
  )))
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
#' @return A list with `scale` (per-attribute divisor), `variances` (for
#'   `weight = "variance"`) and `Sigma` (for `weight = "mahalanobis"`).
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
    variances = if (weight == "variance") {
      apply(obs, 2L, stats::var)
    },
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
#'   `weight` and `top_k`.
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
    Sigma = params$Sigma, variances = params$variances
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

#' @export
print.hsps <- function(x, ...) {
  cat("hsps: hierarchical study prediction scores\n")
  cat("  scoring:", x$score, if (x$score == "funnel") {
    paste0("(exposure: ", x$exposure, ", transform: ", x$transform,
           ", thresholds: ", paste(x$thresholds, collapse = "/"), ")")
  } else {
    paste0("(alpha: ", signif(x$threshold$alpha, 4), ", q = ",
           x$threshold$q, ")")
  }, "\n")
  cat("  sites:", x$counts[["sites"]], "| patients:",
      x$counts[["patients"]], "| visits:", x$counts[["visits"]], "\n")
  n_flag <- sum(x$flags$flagged)
  cat("  flagged sites:", n_flag, "\n")
  if (n_flag > 0) {
    flagged <- x$flags[x$flags$flagged, , drop = FALSE]
    flagged <- flagged[order(-abs(flagged$score)), , drop = FALSE]
    groups <- if (x$score == "funnel") {
      split(flagged, ifelse(flagged$score < 0, "lower than expected",
                            "higher than expected"))
    } else {
      list(`above threshold` = flagged)
    }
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
