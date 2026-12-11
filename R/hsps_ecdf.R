#' Empirical quantile scoring of hsps residuals (Equations 4-8)
#'
#' @param base Output of [hsps_base()].
#' @param method Scoring settings from [quantile_threshold()].
#' @return An `hsps_ecdf` object.
#' @keywords internal
hsps_ecdf <- function(base, method) {
  top_k <- method$top_k
  g2 <- method$g2
  base$params$top_k <- top_k
  visit_df <- score_residuals(base$residuals, base$params, base$directions)
  pat <- aggregate_patient(visit_df, g1 = method$g1)
  pat$site_id <- visit_df$site_id[match(pat$patient_id, visit_df$patient_id)]
  if (is.null(g2)) {
    # A single g2 keeps E_site comparable across sites for the shared ECDF.
    g2_site <- recommend_g2(as.integer(table(pat$site_id)))
    method$g2 <- names(which.max(table(g2_site)))
  }
  site <- aggregate_site(pat, g2 = method$g2, trim = method$trim)
  thr <- calibrate_threshold(stats::setNames(site$E_site, site$site_id),
                             q = method$q, labels = method$labels,
                             metric = method$metric, folds = method$folds)
  validate_hsps_ecdf(new_hsps(c(base, list(
    method = method,
    patient_scores = pat,
    site_scores = site,
    threshold = thr,
    flags = flag_sites(site, thr)
  )), class = "hsps_ecdf"))
}

#' @rdname qtldeep-classes
validate_hsps_ecdf <- function(x) {
  validate_hsps(x)
  check_fields(x, c("patient_scores", "site_scores", "threshold"),
               "hsps_ecdf")
  if (!inherits(x$method, "settings_quantile_threshold")) {
    stop("Invalid `hsps_ecdf`: `method` must be settings from ",
         "quantile_threshold().", call. = FALSE)
  }
  if (!inherits(x$threshold, "hsps_threshold") ||
      !inherits(x$flags, "hsps_flags")) {
    stop("Invalid `hsps_ecdf`: `threshold` and `flags` must be ",
         "hsps_threshold and hsps_flags objects.", call. = FALSE)
  }
  x
}

#' @export
print.hsps_ecdf <- function(x, ...) {
  method <- x$method
  print_hsps_header(x, paste0(
    "ecdf (g1: ", method$g1, ", g2: ", method$g2,
    if (!is.null(method$top_k)) paste0(", top_k: ", method$top_k),
    ", alpha: ", signif(x$threshold$alpha, 4), ", q: ", x$threshold$q, ")"
  ))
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
#' @param x An `hsps_ecdf` object from [hsps()] or [score()] with
#'   `method = quantile_threshold()`.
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
#' @param x An `hsps_ecdf` object.
#' @param site_id Site to inspect.
#' @param patient_id Patient to inspect; give either `site_id` or
#'   `patient_id`.
#' @param ... Unused.
#' @return An object of class `c("hsps_ecdf_inspection", "hsps_inspection")`
#'   with `level`, `id`, `summary`, `attributes` and either `patients` or
#'   `visits`.
#' @export
inspect.hsps_ecdf <- function(x, site_id = NULL, patient_id = NULL, ...) {
  check_inspect_ids(site_id, patient_id)
  if (!is.null(site_id)) {
    sub <- visit_deviation_scores(x, site_id = site_id)
    fl <- x$flags[x$flags$site_id == site_id, ]
    pat <- x$patient_scores[x$patient_scores$site_id == site_id, ,
                            drop = FALSE]
    pat <- pat[order(-pat$E_patient), , drop = FALSE]
    rownames(pat) <- NULL
    out <- list(
      level = "site", id = site_id,
      summary = data.frame(site_id = site_id, score = fl$score,
                           threshold = fl$threshold, flagged = fl$flagged,
                           g2 = x$method$g2, stringsAsFactors = FALSE),
      patients = pat
    )
  } else {
    sub <- visit_deviation_scores(x, patient_id = patient_id)
    ps <- x$patient_scores[x$patient_scores$patient_id == patient_id, ]
    out <- list(
      level = "patient", id = patient_id,
      summary = data.frame(patient_id = patient_id, site_id = ps$site_id,
                           score = ps$E_patient, n_visits = ps$n_visits,
                           g1 = x$method$g1, stringsAsFactors = FALSE),
      visits = visit_table(x, sub)
    )
  }
  out$attributes <- attribute_table(x, sub)
  validate_hsps_inspection(new_hsps_inspection(out, "hsps_ecdf_inspection"))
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
