#' Patient-level aggregation of visit deviation scores (Equation 4)
#'
#' Aggregates visit-level deviation scores within each patient using the
#' operator `g1`. The arithmetic mean weights all visits equally; the sum
#' measures total deviation burden; the maximum reacts to a single extreme
#' deviation; the median is robust to occasional large scores.
#'
#' @param visit_deviation_scores A data frame with one row per visit
#'   containing at least a patient identifier column and a score column.
#' @param g1 Aggregation operator: `"mean"`, `"median"`, `"sum"` or `"max"`.
#' @param id_col Name of the patient identifier column.
#' @param score_col Name of the visit-level deviation score column.
#'
#' @return A data frame with one row per patient: `patient_id`, `E_patient`
#'   and `n_visits`. Visits with a missing score are left out, and patients
#'   without any scored visit are not listed.
#' @keywords internal
aggregate_patient <- function(visit_deviation_scores,
                              g1 = c("mean", "median", "sum", "max"),
                              id_col = "patient_id",
                              score_col = "score") {
  g1 <- match.arg(g1)
  stopifnot(is.data.frame(visit_deviation_scores),
            all(c(id_col, score_col) %in% names(visit_deviation_scores)))
  fun <- switch(g1,
    mean = mean,
    median = stats::median,
    sum = sum,
    max = max
  )
  scored <- !is.na(visit_deviation_scores[[score_col]])
  ids <- visit_deviation_scores[[id_col]][scored]
  scores <- visit_deviation_scores[[score_col]][scored]
  agg <- tapply(scores, ids, fun, simplify = TRUE)
  # table() and tapply() both sort by the coerced factor levels of `ids`, but
  # indexing by name keeps the counts aligned even if that ever changes.
  n_visits <- as.integer(table(ids)[names(agg)])
  data.frame(
    patient_id = names(agg),
    E_patient = as.numeric(agg),
    n_visits = n_visits,
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

#' Site-level aggregation of patient deviation scores (Equation 5)
#'
#' Aggregates patient-level deviation scores within each site using the
#' operator `g2`. The arithmetic mean is efficient for larger sites (10 or
#' more patients), the trimmed mean balances robustness and efficiency for
#' intermediate enrollment (5 to 9 patients at `trim = 0.10`), and the median
#' offers maximum robustness for very small sites.
#'
#' @param patient_scores A data frame with one row per patient containing at
#'   least a site identifier column and a score column.
#' @param g2 Aggregation operator: `"mean"`, `"trimmed"` or `"median"`.
#' @param trim Fraction to trim from each tail when `g2 = "trimmed"`.
#' @param id_col Name of the site identifier column.
#' @param score_col Name of the patient-level score column.
#'
#' @return A data frame with one row per site: `site_id`, `E_site` and
#'   `n_patients`.
#' @keywords internal
aggregate_site <- function(patient_scores,
                           g2 = c("mean", "trimmed", "median"),
                           trim = 0.10,
                           id_col = "site_id",
                           score_col = "E_patient") {
  g2 <- match.arg(g2)
  stopifnot(is.data.frame(patient_scores),
            all(c(id_col, score_col) %in% names(patient_scores)))
  fun <- switch(g2,
    mean = function(x) mean(x),
    trimmed = function(x) mean(x, trim = trim),
    median = stats::median
  )
  ids <- patient_scores[[id_col]]
  scores <- patient_scores[[score_col]]
  agg <- tapply(scores, ids, fun, simplify = TRUE)
  n_patients <- as.integer(table(ids)[names(agg)])
  data.frame(
    site_id = names(agg),
    E_site = as.numeric(agg),
    n_patients = n_patients,
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

#' Recommended site-level aggregation operator
#'
#' Implements the paper's guideline for choosing `g2`: `"mean"` for sites with
#' at least 10 patients, `"trimmed"` for 5 to 9 patients, and `"median"` for
#' sites with fewer than 5 patients.
#'
#' @param n_patients Integer vector of enrollment counts.
#' @return Character vector of recommended operators, one per element.
#' @keywords internal
recommend_g2 <- function(n_patients) {
  ifelse(n_patients >= 10L, "mean",
         ifelse(n_patients >= 5L, "trimmed", "median"))
}
