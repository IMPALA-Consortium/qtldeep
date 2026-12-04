#' Empirical quantile scoring of hsps results (Equations 4-8)
#'
#' The paper's site scoring: visit deviation scores are aggregated to
#' patients with `g1` and to sites with `g2`, and sites above the empirical
#' quantile threshold from [calibrate_threshold()] are flagged. The visit
#' scores are recomputed from the residuals stored in `x`, so neither data nor
#' predictions are needed. The threshold `alpha` is in deviation-score units
#' and can be applied to new data scored with the same model, see
#' [recalibrate_rolling()]. See ADR-0007.
#'
#' @param x An `hsps` object from [hsps()] or [monitor()].
#' @param top_k Optional mean-of-top-k visit scoring: the visit score is the
#'   mean of the `top_k` largest attribute contributions, so one strongly
#'   deviating attribute is not diluted by many others. Needs
#'   `weight = "identity"` in `x`. With `top_k`, [inspect()] shares describe
#'   all attributes, not only those that entered the score.
#' @param g1 Patient-level aggregation operator (Equation 4), see
#'   [aggregate_patient()].
#' @param g2 Site-level aggregation operator (Equation 5); if `NULL`, chosen
#'   from site sizes via [recommend_g2()].
#' @param trim Trim fraction when `g2 = "trimmed"`.
#' @param q Target upper-tail probability for the threshold; tuned by
#'   cross-validation when `labels` are supplied and `q = NULL`.
#' @param labels Optional named logical/0-1 vector of true site labels for
#'   tuning `q`.
#' @param metric Criterion used to tune `q`.
#' @param folds Cross-validation folds for tuning.
#' @param ... Passed to methods.
#'
#' @return An object of class `hsps_ecdf` with `patient_scores`,
#'   `site_scores`, `threshold`, `flags`, `g1`, `g2`, `trim`, `top_k` and,
#'   for [inspect()], the `residuals`, `params`, `directions` and `attributes`
#'   of `x`.
#' @export
ecdfcal <- function(x, ...) {
  UseMethod("ecdfcal")
}

#' @rdname ecdfcal
#' @export
ecdfcal.hsps <- function(x,
                         top_k = NULL,
                         g1 = c("mean", "median", "sum", "max"),
                         g2 = NULL,
                         trim = 0.10,
                         q = NULL,
                         labels = NULL,
                         metric = c("f1", "precision", "recall"),
                         folds = 5L,
                         ...) {
  g1 <- match.arg(g1)
  metric <- match.arg(metric)
  params <- x$params
  params$top_k <- top_k
  visit_df <- score_residuals(x$residuals, params, x$directions)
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
  thr <- calibrate_threshold(stats::setNames(site$E_site, site$site_id),
                             q = q, labels = labels, metric = metric,
                             folds = folds)
  validate_hsps_ecdf(new_hsps_ecdf(list(
    patient_scores = pat,
    site_scores = site,
    threshold = thr,
    flags = flag_sites(site, thr),
    g1 = g1,
    g2 = g2,
    trim = trim,
    top_k = top_k,
    residuals = x$residuals,
    params = params,
    directions = x$directions,
    attributes = x$attributes
  )))
}

#' @rdname qtldeep-classes
new_hsps_ecdf <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "hsps_ecdf")
}

#' @rdname qtldeep-classes
validate_hsps_ecdf <- function(x) {
  check_fields(x, c("patient_scores", "site_scores", "threshold", "flags",
                    "g1", "g2", "trim", "residuals", "params",
                    "directions", "attributes"), "hsps_ecdf")
  if (!inherits(x$threshold, "hsps_threshold") ||
      !inherits(x$flags, "hsps_flags")) {
    stop("Invalid `hsps_ecdf`: `threshold` and `flags` must be ",
         "hsps_threshold and hsps_flags objects.", call. = FALSE)
  }
  x
}

#' @export
print.hsps_ecdf <- function(x, ...) {
  cat("hsps empirical quantile scoring\n")
  cat("  g1: ", x$g1, " | g2: ", x$g2,
      if (!is.null(x$top_k)) paste0(" | top_k: ", x$top_k), " | alpha: ",
      signif(x$threshold$alpha, 4), " | q: ", x$threshold$q, "\n", sep = "")
  flagged <- x$flags[x$flags$flagged, , drop = FALSE]
  cat("  flagged sites:", nrow(flagged), "of", nrow(x$flags), "\n")
  flagged <- flagged[order(-flagged$score), , drop = FALSE]
  for (i in seq_len(nrow(flagged))) {
    cat("   - ", flagged$site_id[i], " (score ", signif(flagged$score[i], 4),
        ")\n", sep = "")
  }
  invisible(x)
}

#' Plot empirical quantile site scores
#'
#' Dot chart of the site deviation scores, sorted, with flagged sites
#' highlighted and the threshold `alpha` as a dashed line.
#'
#' @param x An `hsps_ecdf` object from [ecdfcal()].
#' @param ... Unused.
#' @return A `ggplot` object.
#' @export
plot.hsps_ecdf <- function(x, ...) {
  ss <- x$site_scores
  ss$site_id <- factor(ss$site_id, levels = ss$site_id[order(ss$E_site)])
  ss$status <- ifelse(x$flags$flagged[match(ss$site_id, x$flags$site_id)],
                      "flagged", "not flagged")
  ggplot2::ggplot(ss, ggplot2::aes(.data$E_site, .data$site_id)) +
    ggplot2::geom_vline(
      ggplot2::aes(xintercept = x$threshold$alpha, linetype = "threshold"),
      colour = "firebrick"
    ) +
    ggplot2::geom_point(ggplot2::aes(colour = .data$status)) +
    ggplot2::scale_colour_manual(
      values = c(flagged = "firebrick", `not flagged` = "steelblue"),
      name = NULL
    ) +
    ggplot2::scale_linetype_manual(values = c(threshold = "dashed"),
                                   name = NULL) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 6),
                   legend.position = "bottom") +
    ggplot2::labs(x = "Site-level deviation score", y = NULL,
                  title = "qtldeep site monitoring")
}

#' Inspect a site or patient of the empirical quantile scoring
#'
#' For a site: its ECDF score against the threshold, its patients ranked by
#' their `g1` score, and its attributes. For a patient: its `g1` score, its
#' visits ranked by deviation score, and its attributes. Attributes are ranked
#' by `share`, the mean contribution relative to the study mean, as a
#' percentage of all attributes; ECDF scoring has no per-attribute z-scores.
#'
#' @param x An `hsps_ecdf` object from [ecdfcal()].
#' @param site_id Site to inspect.
#' @param patient_id Patient to inspect; give either `site_id` or
#'   `patient_id`.
#' @param ... Unused.
#' @return An object of class `hsps_ecdf_inspection` with `level`, `id`,
#'   `summary`, `attributes` and either `patients` or `visits`.
#' @export
inspect.hsps_ecdf <- function(x, site_id = NULL, patient_id = NULL, ...) {
  if (is.null(site_id) == is.null(patient_id) ||
      length(c(site_id, patient_id)) != 1L) {
    stop("Give exactly one `site_id` or `patient_id`.", call. = FALSE)
  }
  if (!is.null(site_id)) {
    sub <- visit_scores.hsps(x, site_id = site_id)
    fl <- x$flags[x$flags$site_id == site_id, ]
    pat <- x$patient_scores[x$patient_scores$site_id == site_id, ,
                            drop = FALSE]
    pat <- pat[order(-pat$E_patient), , drop = FALSE]
    rownames(pat) <- NULL
    out <- list(
      level = "site", id = site_id,
      summary = data.frame(site_id = site_id, score = fl$score,
                           threshold = fl$threshold, flagged = fl$flagged,
                           g2 = x$g2, stringsAsFactors = FALSE),
      patients = pat
    )
  } else {
    sub <- visit_scores.hsps(x, patient_id = patient_id)
    ps <- x$patient_scores[x$patient_scores$patient_id == patient_id, ]
    out <- list(
      level = "patient", id = patient_id,
      summary = data.frame(patient_id = patient_id, site_id = ps$site_id,
                           score = ps$E_patient, n_visits = ps$n_visits,
                           g1 = x$g1, stringsAsFactors = FALSE),
      visits = visit_table(x, sub)
    )
  }
  out$attributes <- attribute_table(x, sub)
  validate_hsps_ecdf_inspection(new_hsps_ecdf_inspection(out))
}

#' @rdname qtldeep-classes
new_hsps_ecdf_inspection <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "hsps_ecdf_inspection")
}

#' @rdname qtldeep-classes
validate_hsps_ecdf_inspection <- function(x) {
  check_fields(x, c("level", "id", "summary", "attributes",
                    if (identical(x$level, "site")) "patients" else "visits"),
               "hsps_ecdf_inspection")
  x
}

#' @rdname inspect.hsps_ecdf
#' @param top_patients,top_visits,top_attributes Number of rows to show.
#' @export
print.hsps_ecdf_inspection <- function(x, top_patients = 5L, top_visits = 5L,
                                       top_attributes = 10L, ...) {
  s <- x$summary
  if (x$level == "site") {
    cat("Inspection of site '", x$id, "' (hsps_ecdf)\n", sep = "")
    cat(sprintf("  Site score (g2 = %s): %.3g, threshold %.3g", s$g2,
                s$score, s$threshold),
        if (isTRUE(s$flagged)) "(flagged)" else "(not flagged)", "\n")
    cat("\nTop patients:\n")
    print.data.frame(utils::head(x$patients, top_patients),
                     row.names = FALSE, digits = 3)
  } else {
    cat("Inspection of patient '", x$id, "' at site '", s$site_id,
        "' (hsps_ecdf)\n", sep = "")
    cat(sprintf("  Patient score (g1 = %s): %.3g over %d visits\n", s$g1,
                s$score, s$n_visits))
    cat("\nTop visits:\n")
    print.data.frame(utils::head(x$visits, top_visits), row.names = FALSE,
                     digits = 3)
  }
  cat("\nTop attributes (ratio to study mean contribution; share, %):\n")
  print.data.frame(utils::head(x$attributes, top_attributes),
                   row.names = FALSE, digits = 3)
  invisible(x)
}

#' @rdname inspect.hsps_ecdf
#' @export
plot.hsps_ecdf_inspection <- function(x, top_attributes = 10L, ...) {
  attr <- utils::head(x$attributes, top_attributes)
  attr$attribute <- factor(attr$attribute,
                           levels = attr$attribute[order(attr$share)])
  ggplot2::ggplot(attr, ggplot2::aes(.data$share, .data$attribute)) +
    ggplot2::geom_col(fill = "steelblue") +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      x = "Share of deviation relative to study (%)", y = NULL,
      title = sprintf("%s %s (score %.3g)",
                      if (x$level == "site") "Site" else "Patient", x$id,
                      x$summary$score)
    )
}
