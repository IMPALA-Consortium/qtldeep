#' Diagnostic drill-down for a flagged site (Section 2.1.5)
#'
#' Traces a site-level alert back to its contributing patients, visits and
#' attributes: patients are ranked by their deviation scores, visits within
#' those patients by their visit-level scores, and attributes by their masked
#' residual contributions, together with the direction flag (under-reporting,
#' over-reporting or two-sided) driving each contribution.
#'
#' @param object A `qtldeep_monitor` object returned by [monitor()].
#' @param site_id Identifier of the site to investigate.
#' @param top_n Number of top patients and top visits (per patient) to report.
#'
#' @return An object of class `qtldeep_drilldown`: a list with elements
#'   `site_id`, `patients` (ranked patient-level scores), `visits` (top
#'   visit-level scores within the top patients) and `attributes` (ranked
#'   mean attribute contributions with their direction flags).
#' @export
drill_down <- function(object, site_id, top_n = 5L) {
  if (!inherits(object, "qtldeep_monitor")) {
    stop("`object` must be a qtldeep_monitor returned by monitor().")
  }
  visit_df <- object$visit_data
  sub <- visit_df[visit_df$site_id == site_id, , drop = FALSE]
  if (nrow(sub) == 0L) stop("No visits found for site '", site_id, "'.")

  # Contribution columns are written by monitor() with this prefix; the
  # attribute name is recovered by stripping it (see deviation_scores_visit).
  contrib_cols <- grep("^contrib_", names(visit_df), value = TRUE)

  pat <- aggregate_patient(sub, g1 = object$g1)
  pat <- pat[order(-pat$E_patient), , drop = FALSE]
  top_pat <- utils::head(pat, top_n)

  visits <- sub[sub$patient_id %in% top_pat$patient_id, , drop = FALSE]
  visits <- visits[order(-visits$score), , drop = FALSE]
  keep_cols <- c("patient_id", "visit", "score")
  top_visits <- utils::head(visits[, keep_cols, drop = FALSE],
                            top_n * length(unique(top_pat$patient_id)))

  mean_contrib <- colMeans(sub[, contrib_cols, drop = FALSE], na.rm = TRUE)
  attr_names <- sub("^contrib_", "", names(mean_contrib))
  directions <- object$directions[attr_names]
  attributes <- data.frame(
    attribute = attr_names,
    contribution = as.numeric(mean_contrib),
    direction = directions,
    row.names = NULL,
    stringsAsFactors = FALSE
  )
  attributes <- attributes[order(-attributes$contribution), , drop = FALSE]

  structure(
    list(site_id = site_id, patients = top_pat, visits = top_visits,
         attributes = attributes, g1 = object$g1),
    class = "qtldeep_drilldown"
  )
}

#' @export
print.qtldeep_drilldown <- function(x, ...) {
  cat("Drill-down for site '", x$site_id, "' (qtldeep)\n", sep = "")
  cat("\nTop patients (g1 = ", x$g1, "):\n", sep = "")
  print.data.frame(x$patients, row.names = FALSE)
  cat("\nTop visits:\n")
  print.data.frame(x$visits, row.names = FALSE)
  cat("\nAttribute contributions (mean over site visits):\n")
  print.data.frame(x$attributes, row.names = FALSE)
  invisible(x)
}

#' @export
plot.qtldeep_drilldown <- function(x, ...) {
  attr <- utils::head(x$attributes, 10L)
  attr <- attr[order(attr$contribution), , drop = FALSE]
  graphics::barplot(
    attr$contribution,
    names.arg = attr$attribute,
    horiz = TRUE,
    las = 1,
    xlab = "Mean masked contribution",
    main = paste("Site", x$site_id, "- top attribute contributions")
  )
  invisible(x)
}
