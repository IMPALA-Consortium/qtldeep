#' Inspect a site or patient (Section 2.1.5)
#'
#' Traces an alert back to where it comes from. For a site: its patients,
#' ranked by patient funnel z-score, and its attributes. For a patient: its
#' visits, ranked by visit deviation score, and its attributes. Attributes are
#' ranked by the absolute signed funnel z-score, so under- and over-reporting
#' can be told apart.
#'
#' Each attribute's mean contribution to the deviation score is divided by its
#' study-wide mean (`ratio`), so an attribute the model fits poorly everywhere
#' is not mistaken for a local deviation; `share` gives each ratio as a
#' percentage of their sum. The `summary` row (deviation-score z-score and
#' flag) shows whether there is an outlier to explain at all.
#'
#' The result keeps all patients, visits and attributes; `print()` and
#' `plot()` show the top rows. It is computed from the residuals stored in
#' `x`, so neither data nor predictions are needed. `inspect()` may be masked
#' by `arules::inspect()`; use `qtldeep::inspect()` then.
#'
#' @param x A scoring result from [hsps()] or [score()].
#' @param site_id Site to inspect.
#' @param patient_id Patient to inspect; give either `site_id` or
#'   `patient_id`.
#' @param ... Passed to methods.
#'
#' @return For funnel scores, an object of class
#'   `c("hsps_funnel_inspection", "hsps_inspection")`: a list with `level`
#'   (`"site"` or `"patient"`), `id`, `summary`, `attributes` and either
#'   `patients` (site level) or `visits` (patient level, with the attribute
#'   of largest study-normalized contribution per visit). For ECDF scores, see
#'   [inspect.hsps_ecdf()].
#' @export
inspect <- function(x, ...) {
  UseMethod("inspect")
}

#' @rdname inspect
#' @export
inspect.hsps_funnel <- function(x, site_id = NULL, patient_id = NULL, ...) {
  check_inspect_ids(site_id, patient_id)
  if (!is.null(site_id)) {
    return(inspect_site(x, site_id, visit_scores(x, site_id = site_id)))
  }
  if (!patient_id %in% x$patient_funnel$patient_id) {
    stop("Unknown patient: ", patient_id, call. = FALSE)
  }
  inspect_patient(x, patient_id, visit_scores(x, patient_id = patient_id))
}

#' Check that exactly one site or patient is inspected
#'
#' @param site_id,patient_id Requested identifiers.
#' @return `NULL`, invisibly; errors otherwise.
#' @keywords internal
check_inspect_ids <- function(site_id, patient_id) {
  if (is.null(site_id) == is.null(patient_id) ||
      length(c(site_id, patient_id)) != 1L) {
    stop("Give exactly one `site_id` or `patient_id`.", call. = FALSE)
  }
  invisible(NULL)
}

#' Site-level inspection
#'
#' @param object An `hsps` object.
#' @param site_id Site identifier.
#' @param sub Visit-level scores of the site, from [visit_scores()].
#' @return An `hsps_inspection` object.
#' @keywords internal
inspect_site <- function(object, site_id, sub) {
  sf <- object$site_funnel
  summary <- sf[sf$site_id == site_id,
                c("site_id", "exposure", "metric", "z", "flag")]
  summary$flagged <- object$flags$flagged[match(site_id,
                                                object$flags$site_id)]
  pat <- aggregate_patient(sub, g1 = "mean")
  pat <- merge(pat, object$patient_funnel[, c("patient_id", "z", "flag")],
               by = "patient_id", all.x = TRUE, sort = FALSE)
  pat <- pat[order(-pat$z), , drop = FALSE]
  rownames(pat) <- NULL
  az <- object$attribute_scores
  validate_hsps_inspection(new_hsps_inspection(list(
    level = "site", id = site_id, summary = summary, patients = pat,
    attributes = attribute_table(object, sub, az[az$site_id == site_id, ])
  ), "hsps_funnel_inspection"))
}

#' Patient-level inspection
#'
#' @param object An `hsps` object.
#' @param patient_id Patient identifier.
#' @param sub Visit-level scores of the patient, from [visit_scores()].
#' @return An `hsps_inspection` object.
#' @keywords internal
inspect_patient <- function(object, patient_id, sub) {
  pf <- object$patient_funnel
  summary <- pf[pf$patient_id == patient_id,
                c("patient_id", "site_id", "exposure", "metric", "z",
                  "flag")]
  summary$flagged <- summary$flag != 0L
  pa <- object$patient_attribute_scores
  validate_hsps_inspection(new_hsps_inspection(list(
    level = "patient", id = patient_id, summary = summary,
    visits = visit_table(object, sub),
    attributes = attribute_table(object, sub,
                                 pa[pa$patient_id == patient_id, ])
  ), "hsps_funnel_inspection"))
}

#' Visits ranked by deviation score
#'
#' @param object An `hsps_funnel` or `hsps_ecdf` object.
#' @param sub Visit-level scores of one patient.
#' @return A data frame with `visit`, `score` and `top_attribute`, the
#'   attribute with the largest study-normalized contribution.
#' @keywords internal
visit_table <- function(object, sub) {
  attrs <- object$attributes
  cm <- object$params$contrib_mean[attrs]
  normalized <- sweep(as.matrix(sub[paste0("contrib_", attrs)]), 2L,
                      ifelse(cm > 0, cm, Inf), `/`)
  visits <- data.frame(
    visit = sub$visit,
    score = sub$score,
    top_attribute = attrs[max.col(normalized, ties.method = "first")],
    stringsAsFactors = FALSE
  )
  visits <- visits[order(-visits$score), , drop = FALSE]
  rownames(visits) <- NULL
  visits
}

#' Attribute table with study-normalized contributions
#'
#' @param object An `hsps_funnel` or `hsps_ecdf` object.
#' @param sub Visit-level scores of the site or patient.
#' @param scores Attribute funnel scores of the site or patient, or `NULL`.
#' @return A data frame with `attribute`, `direction`, `ratio` (mean
#'   contribution relative to the study mean), `share` (% of summed ratios)
#'   and, with `scores`, `metric`, `z` and `flag`; ordered by absolute
#'   z-score, or by share without `scores`.
#' @keywords internal
attribute_table <- function(object, sub, scores = NULL) {
  attrs <- object$attributes
  cm <- object$params$contrib_mean[attrs]
  local <- pmax(colMeans(sub[paste0("contrib_", attrs)]), 0)
  ratio <- ifelse(cm > 0, local / cm, 0)
  total <- sum(ratio)
  out <- data.frame(
    attribute = attrs,
    direction = unname(object$directions[attrs]),
    ratio = unname(ratio),
    share = if (total > 0) unname(100 * ratio / total) else 0,
    stringsAsFactors = FALSE
  )
  if (is.null(scores)) {
    out <- out[order(-out$share), , drop = FALSE]
    rownames(out) <- NULL
    return(out)
  }
  out <- merge(out, scores[, c("attribute", "metric", "z", "flag")],
               by = "attribute", all.x = TRUE, sort = FALSE)
  out <- out[order(-abs(out$z)), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Print and plot a funnel inspection
#'
#' @param x An `hsps_funnel_inspection` object from [inspect()].
#' @param top_patients,top_visits,top_attributes Number of rows to show.
#' @param ... Unused.
#' @return `print()` returns `x` invisibly; `plot()` returns a `ggplot` of
#'   the attribute shares, coloured by attribute flag.
#' @name hsps_funnel_inspection
NULL

#' @rdname hsps_funnel_inspection
#' @export
print.hsps_funnel_inspection <- function(x, top_patients = 5L,
                                         top_visits = 5L,
                                         top_attributes = 10L, ...) {
  s <- x$summary
  unit <- if (x$level == "site") "Site" else "Patient"
  cat("Inspection of ", tolower(unit), " '", x$id, "'",
      if (x$level == "patient") paste0(" at site '", s$site_id, "'"),
      " (hsps)\n", sep = "")
  cat(sprintf("  %s deviation: mean %.3g, exposure %d, z = %.2f, flag %+d",
              unit, s$metric, s$exposure, s$z, s$flag),
      if (isTRUE(s$flagged)) "(flagged)" else "(not flagged)", "\n")
  if (!isTRUE(s$flagged)) {
    cat("  ", unit, " is not flagged; attribute shares describe its own ",
        "deviation, not an outlier.\n", sep = "")
  } else if (s$flag < 0L) {
    cat("  Deviation is lower than expected: the model fits this ",
        tolower(unit), " unusually well. Check for too little variability, ",
        "copied or imputed values.\n", sep = "")
  }
  if (x$level == "site") {
    cat("\nTop patients:\n")
    print.data.frame(utils::head(x$patients, top_patients),
                     row.names = FALSE, digits = 3)
  } else {
    cat("\nTop visits:\n")
    print.data.frame(utils::head(x$visits, top_visits), row.names = FALSE,
                     digits = 3)
  }
  cat("\nTop attributes (signed funnel z-score; ratio to study mean",
      "contribution; share, %):\n")
  print.data.frame(utils::head(x$attributes, top_attributes),
                   row.names = FALSE, digits = 3)
  invisible(x)
}

#' @rdname hsps_funnel_inspection
#' @export
plot.hsps_funnel_inspection <- function(x, top_attributes = 10L, ...) {
  attr <- utils::head(x$attributes, top_attributes)
  attr$attribute <- factor(attr$attribute,
                           levels = attr$attribute[order(attr$share)])
  attr$flag <- factor(attr$flag, levels = -2:2)
  ggplot2::ggplot(attr, ggplot2::aes(.data$share, .data$attribute,
                                     fill = .data$flag)) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_manual(values = flag_colours, drop = TRUE,
                               name = "Flag") +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      x = "Share of deviation relative to study (%)", y = NULL,
      title = sprintf("%s %s (z = %.1f, flag %+d)",
                      if (x$level == "site") "Site" else "Patient", x$id,
                      x$summary$z, x$summary$flag)
    )
}
