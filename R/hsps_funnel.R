#' Funnel scoring of hsps residuals
#'
#' @param base Output of [hsps_base()].
#' @param thresholds,exposure,transform See [funnel()].
#' @return An `hsps_funnel` object.
#' @keywords internal
hsps_funnel <- function(base,
                        thresholds = c(-3, -2, 2, 3),
                        exposure = c("visits", "patients"),
                        transform = c("log1p", "log", "none")) {
  exposure <- match.arg(exposure)
  transform <- match.arg(transform)
  check_thresholds(thresholds)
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

  columns <- base$params$columns
  attr_list <- lapply(names(columns), function(column) {
    a <- columns[[column]]
    out <- funnel_by_unit(visit_df[[paste0("resid_", column)]], visit_df,
                          exposure)
    out$attribute <- a
    out$level <- column_level(column, a)
    out$direction <- directions[[a]]
    out$flag <- flag_z(out$z, thresholds, side = directions[[a]])
    out
  })
  attribute_scores <- do.call(rbind, attr_list)
  attribute_scores <- attribute_scores[, c("site_id", "attribute", "level",
                                           "direction", "exposure", "metric",
                                           "z", "flag")]
  rownames(attribute_scores) <- NULL
  attr(attribute_scores, "params") <- stats::setNames(
    lapply(attr_list, attr, "params"), names(columns)
  )

  pat_attr_list <- lapply(names(columns), function(column) {
    funnel_score(visit_df[[paste0("resid_", column)]], visit_df$patient_id)
  })
  patient_attribute_scores <- do.call(rbind, Map(function(out, column) {
    a <- columns[[column]]
    data.frame(
      patient_id = out$group,
      site_id = visit_df$site_id[match(out$group, visit_df$patient_id)],
      attribute = a,
      level = column_level(column, a),
      direction = directions[[a]],
      out[c("exposure", "metric", "z")],
      flag = flag_z(out$z, thresholds, side = directions[[a]]),
      stringsAsFactors = FALSE
    )
  }, pat_attr_list, names(columns)))
  rownames(patient_attribute_scores) <- NULL
  attr(patient_attribute_scores, "params") <- stats::setNames(
    lapply(pat_attr_list, attr, "params"), names(columns)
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

#' Level of an encoded column
#'
#' @param column Encoded column, see [attribute_columns()].
#' @param attribute Its attribute.
#' @return The level for level columns of nominal attributes, otherwise
#'   `NA`.
#' @keywords internal
column_level <- function(column, attribute) {
  if (column == attribute) {
    return(NA_character_)
  }
  substring(column, nchar(attribute) + 2L)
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
    pat_mean <- tapply(value, visit_df$patient_id, mean, na.rm = TRUE)
    site <- visit_df$site_id[match(names(pat_mean), visit_df$patient_id)]
    value <- as.numeric(pat_mean)
  } else {
    site <- visit_df$site_id
  }
  out <- funnel_score(value, site)
  names(out)[names(out) == "group"] <- "site_id"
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
      if (any(x <= 0, na.rm = TRUE)) {
        stop("`transform = \"log\"` needs strictly positive deviation ",
             "scores; use \"log1p\".", call. = FALSE)
      }
      log(x)
    },
    none = x
  )
}

#' @rdname qtldeep-classes
validate_hsps_funnel <- function(x) {
  validate_hsps(x)
  check_fields(x, c("site_funnel", "patient_funnel", "attribute_scores",
                    "patient_attribute_scores", "thresholds", "exposure",
                    "transform"), "hsps_funnel")
  x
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
  pf <- x$patient_funnel$flag
  cat("  flagged patients:", sum(pf != 0L), paste0("(", sum(pf > 0L),
      " higher, ", sum(pf < 0L), " lower than expected)"), "\n")
  cat("  flagged patient x attribute combinations:",
      sum(x$patient_attribute_scores$flag != 0L), "\n")
  invisible(x)
}

#' Plot funnel scores
#'
#' One entry point for all plots of an `hsps_funnel` object. Returns the
#' `ggplot` (a patchwork object for `"cumcounts"`), so it can be extended with
#' `+`.
#'
#' * `"site_funnel"`, `"patient_funnel"`: mean (transformed) visit deviation
#'   score per site or patient against its exposure, with two-sided control
#'   limits. Limits widen for small exposure, so a small site or a patient
#'   with few visits needs a larger deviation to be flagged.
#' * `"site_attribute_funnel"`, `"patient_attribute_funnel"`: signed mean
#'   residual per site or patient and attribute, with limits on the side(s)
#'   given by the attribute's risk direction; nominal attributes get one
#'   panel per level.
#' * `"spaghetti"`: patient trajectories of a data column, see the
#'   `values_from`, `flags_from` and `show_predicted` options.
#' * `"cumcounts"`: cumulative counts per site and patient, as in
#'   `{simaerep}`, with the expected count from `predictions`. Attributes of
#'   type `"count"` are accumulated per participant, others plotted as
#'   given; set `accumulate` to change this.
#' * `"alluvial"`: levels of a binary, nominal or ordinal attribute over
#'   visits, one facet per selected site and one for all other sites. Needs
#'   \pkg{ggalluvial}.
#'
#' Plots of raw values (`"spaghetti"`, `"cumcounts"`) read the data used for
#' scoring through its [hsps_dataref] and need a numeric, ordinal or binary
#' attribute; `"alluvial"` reads it the same way. Predictions are not
#' stored; pass them
#' as `predictions` to draw expected values, e.g. `predict(m, data)` for an
#' [autoencoder()].
#'
#' @param x An `hsps_funnel` object from [hsps()] or [score()].
#' @param what Plot type, see Details.
#' @param data Data used for scoring; looked up by name in `env` when `NULL`.
#' @param predictions Optional predictions with the identifier and attribute
#'   columns used in [hsps()], on the data scale.
#' @param env Environment to look up `data` in.
#' @param ... Options of the selected plot: `log_x` (`"auto"`, `TRUE` or
#'   `FALSE`; `"auto"` uses log10 when exposure spans at least one order of
#'   magnitude), `label_flagged`, `site_id`, `attributes` for the funnels;
#'   `values_from`, `flags_from`, `site_id`, `colour_by`, `show_predicted`
#'   for `"spaghetti"`; `attribute`, `site_id`, `n_sites`, `accumulate` for
#'   `"cumcounts"`; `attribute`, `site_id`, `n_sites` for `"alluvial"`.
#'
#' @return A `ggplot` object, or a patchwork object for `"cumcounts"`.
#' @export
plot.hsps_funnel <- function(x,
                      what = c("site_funnel", "patient_funnel",
                               "site_attribute_funnel",
                               "patient_attribute_funnel", "spaghetti",
                               "cumcounts", "alluvial"),
                      data = NULL, predictions = NULL, env = parent.frame(),
                      ...) {
  what <- match.arg(what)
  switch(what,
    site_funnel = plot_site_funnel(x, ...),
    patient_funnel = plot_patient_funnel(x, ...),
    site_attribute_funnel = plot_site_attribute_funnel(x, ...),
    patient_attribute_funnel = plot_patient_attribute_funnel(x, ...),
    spaghetti = plot_spaghetti(x, ..., data = data,
                               predictions = predictions, env = env),
    cumcounts = plot_cumcounts(x, ..., data = data,
                               predictions = predictions, env = env),
    alluvial = plot_alluvial(x, ..., data = data, env = env)
  )
}

#' @rdname inspect
#' @export
inspect.hsps_funnel <- function(x, site_id = NULL, patient_id = NULL, ...) {
  check_inspect_ids(site_id, patient_id)
  if (!is.null(site_id)) {
    return(inspect_site(x, site_id,
                        visit_deviation_scores(x, site_id = site_id)))
  }
  if (!patient_id %in% x$patient_funnel$patient_id) {
    stop("Unknown patient: ", patient_id, call. = FALSE)
  }
  inspect_patient(x, patient_id,
                  visit_deviation_scores(x, patient_id = patient_id))
}

#' Site-level inspection
#'
#' @param object An `hsps` object.
#' @param site_id Site identifier.
#' @param sub Visit-level deviation scores of the site, from
#'   [visit_deviation_scores()].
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
#' @param sub Visit-level deviation scores of the patient, from
#'   [visit_deviation_scores()].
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
