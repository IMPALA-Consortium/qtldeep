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

#' Visits ranked by deviation score
#'
#' @param object An `hsps_funnel` or `hsps_ecdf` object.
#' @param sub Visit-level deviation scores of one patient.
#' @return A data frame with `visit`, `score` and `top_attribute`, the
#'   attribute with the largest study-normalized contribution.
#' @keywords internal
visit_table <- function(object, sub) {
  attrs <- object$attributes
  cm <- object$params$contrib_mean[attrs]
  normalized <- sweep(as.matrix(sub[paste0("contrib_", attrs)]), 2L,
                      ifelse(cm > 0, cm, Inf), `/`)
  normalized[is.na(normalized)] <- -Inf
  top_attribute <- attrs[max.col(normalized, ties.method = "first")]
  top_attribute[sub$n_observed == 0L] <- NA_character_
  visits <- data.frame(
    visit = sub$visit,
    score = sub$score,
    top_attribute = top_attribute,
    stringsAsFactors = FALSE
  )
  visits <- visits[order(-visits$score), , drop = FALSE]
  rownames(visits) <- NULL
  visits
}

#' Attribute table with study-normalized contributions
#'
#' @param object An `hsps_funnel` or `hsps_ecdf` object.
#' @param sub Visit-level deviation scores of the site or patient.
#' @param scores Attribute funnel scores of the site or patient, or `NULL`.
#' @return A data frame with `attribute`, `direction`, `ratio` (mean
#'   contribution relative to the study mean), `share` (% of summed ratios)
#'   and, with `scores`, `level` (only with nominal attributes), `metric`,
#'   `z` and `flag`, for nominal attributes of the level with the largest
#'   absolute z-score; ordered by absolute z-score, or by share without
#'   `scores`.
#' @keywords internal
attribute_table <- function(object, sub, scores = NULL) {
  attrs <- object$attributes
  cm <- object$params$contrib_mean[attrs]
  local <- colMeans(sub[paste0("contrib_", attrs)], na.rm = TRUE)
  local[is.nan(local)] <- NA_real_
  local <- pmax(local, 0)
  ratio <- ifelse(cm > 0, local / cm, 0)
  total <- sum(ratio, na.rm = TRUE)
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
  scores <- scores[order(-abs(scores$z)), , drop = FALSE]
  scores <- scores[!duplicated(scores$attribute), , drop = FALSE]
  out <- merge(out, scores[, c("attribute", "level", "metric", "z", "flag")],
               by = "attribute", all.x = TRUE, sort = FALSE)
  out <- out[order(-abs(out$z)), , drop = FALSE]
  if (all(is.na(out$level))) out$level <- NULL
  rownames(out) <- NULL
  out
}

#' @rdname qtldeep-classes
new_hsps_inspection <- function(x, class = character()) {
  stopifnot(is.list(x))
  structure(x, class = c(class, "hsps_inspection"))
}

#' @rdname qtldeep-classes
validate_hsps_inspection <- function(x) {
  check_fields(x, c("level", "id", "summary", "attributes",
                    if (identical(x$level, "site")) "patients" else "visits"),
               "hsps_inspection")
  x
}
