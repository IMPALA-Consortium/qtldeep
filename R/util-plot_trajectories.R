#' Patient trajectories over visits
#'
#' Draws every patient as a line over visits, with the study mean per visit
#' in gold. With `site_id`, each site gets its own facet: all other patients
#' stay in the background in grey and the site's patients are coloured by
#' their patient flag or by the site flag. Facet labels show the site
#' z-score and number of patients.
#'
#' Values come from the data used for scoring, retrieved through its
#' [hsps_dataref] (or passed as `data`), so any column can be plotted,
#' e.g. raw ALT while flags come from the scored log ALT.
#'
#' @inheritParams plot.hsps_funnel
#' @inheritParams plot_funnel
#' @param values_from Column of the data to plot; defaults to `flags_from`.
#' @param flags_from Scored attribute whose flags colour the patients. `NULL`
#'   plots the transformed visit deviation score and colours by the
#'   deviation-score funnel flags.
#' @param site_id Optional site identifier(s), one facet per site.
#' @param colour_by Colour highlighted patients by their own flag
#'   (`"patient"`) or by their site's flag (`"site"`).
#' @param show_predicted Add `predictions` of highlighted patients as
#'   dashed lines; needs `site_id` and `values_from` equal to `flags_from`.
#'   Reconstruction models (autoencoders, PCA) see the value they predict and
#'   largely follow it, site shifts included; predictions from models that
#'   do not see it (e.g. regression) show the expected level.
#'
#' @return A `ggplot` object.
#' @keywords internal
plot_spaghetti <- function(x, values_from = NULL, flags_from = NULL,
                           site_id = NULL, colour_by = c("patient", "site"),
                           show_predicted = FALSE, data = NULL,
                           predictions = NULL, env = parent.frame()) {
  colour_by <- match.arg(colour_by)
  if (is.null(flags_from)) {
    if (!is.null(values_from) || show_predicted) {
      stop("`values_from` and `show_predicted` need `flags_from`.",
           call. = FALSE)
    }
    vd <- visit_deviation_scores(x)
    vd$y <- transform_scores(vd$score, x$method$transform)
    pz <- x$patient_funnel
    sz <- x$site_funnel
    y_lab <- sub("^Mean ", "", transform_label(x$method$transform))
  } else {
    check_single_attribute(flags_from, x$attributes)
    check_not_nominal(x, flags_from)
    values_from <- values_from %||% flags_from
    if (show_predicted && values_from != flags_from) {
      stop("`show_predicted` needs `values_from` equal to `flags_from`; ",
           "predictions are on the scale of the scored attribute.",
           call. = FALSE)
    }
    data <- as.data.frame(x$data_ref, data = data, env = env)
    if (!values_from %in% names(data)) {
      stop("`values_from` must be a column of the data: ", values_from,
           call. = FALSE)
    }
    vd <- key_frame(data, x$params$keys)
    vd$y <- attribute_values(x, data, values_from)
    pz <- x$patient_attribute_scores[
      x$patient_attribute_scores$attribute == flags_from, , drop = FALSE]
    sz <- x$attribute_scores[x$attribute_scores$attribute == flags_from, ,
                             drop = FALSE]
    y_lab <- values_from
  }
  vd <- vd[order(vd$patient_id, vd$visit), , drop = FALSE]
  study <- stats::aggregate(y ~ visit, data = vd, FUN = mean)

  p <- ggplot2::ggplot(mapping = ggplot2::aes(.data$visit, .data$y)) +
    ggplot2::theme_minimal() +
    ggplot2::labs(x = "Visit", y = y_lab)
  study_line <- ggplot2::geom_line(data = study, colour = "goldenrod",
                                   linewidth = 1.2)

  if (is.null(site_id)) {
    return(p +
      ggplot2::geom_line(data = vd, ggplot2::aes(group = .data$patient_id),
                         colour = "grey50", alpha = 0.3, linewidth = 0.3) +
      study_line +
      ggplot2::labs(title = "Patient trajectories"))
  }

  check_site_id(site_id, vd$site_id)
  # Background rows lack site_id, so ggplot repeats them in every facet.
  bg <- vd[!vd$site_id %in% site_id, c("patient_id", "visit", "y")]
  fg <- vd[vd$site_id %in% site_id, , drop = FALSE]
  fg$flag <- if (colour_by == "patient") {
    pz$flag[match(fg$patient_id, pz$patient_id)]
  } else {
    sz$flag[match(fg$site_id, sz$site_id)]
  }
  fg$flag <- factor(fg$flag, levels = -2:2)
  fg$facet <- site_facets(fg$site_id, site_id, sz, fg$patient_id)
  if (show_predicted && is.null(predictions)) {
    message("Pass `predictions =` to draw the predicted lines.")
    show_predicted <- FALSE
  }
  if (show_predicted) {
    pv <- key_frame(predictions, x$params$keys)
    fg$pred_y <- predictions[[flags_from]][
      match(paste(fg$patient_id, fg$visit), paste(pv$patient_id, pv$visit))]
  }

  p <- p +
    ggplot2::geom_line(data = bg, ggplot2::aes(group = .data$patient_id),
                       colour = "grey80", alpha = 0.3, linewidth = 0.3) +
    study_line +
    flag_lines(fg) +
    ggplot2::facet_wrap(~facet) +
    flag_colour_scale(colour_by) +
    ggplot2::labs(title = "Patient trajectories by site")
  if (show_predicted) {
    p <- p + ggplot2::geom_line(
      data = fg,
      ggplot2::aes(y = .data$pred_y, group = .data$patient_id,
                   colour = .data$flag),
      linetype = "dashed"
    )
  }
  p
}

#' Cumulative counts per site and patient
#'
#' Recreates the `{simaerep}` study plot for any attribute scored by
#' [hsps()]. Counts per visit are accumulated per participant; cumulative
#' counts are plotted as given. The left panel shows the mean cumulative
#' count per
#' site over each patient's visit index (1, 2, ...) against the study mean
#' (gold); flagged sites are coloured. The right panel has one facet per
#' selected site with each patient's cumulative count coloured by the
#' patient flag, the site's observed mean (solid) and, when `predictions`
#' are given, its expected mean (dashed), and the study mean. The site
#' signal is the gap between the solid and dashed lines; the dashed line is
#' close to the study mean when the site's patients resemble the study
#' population. Means at visit `k` use the patients with at least `k` visits.
#' Intended for count attributes such as adverse events.
#'
#' Sites are selected in this order: `site_id` if given, otherwise the sites
#' flagged for `attribute`, otherwise the `n_sites` sites with the largest
#' absolute z-score.
#'
#' @inheritParams plot.hsps_funnel
#' @param attribute Attribute to accumulate.
#' @param site_id Optional site identifier(s) for the right panel.
#' @param n_sites Maximum number of sites in the right panel.
#' @param accumulate Sum the values per participant; by default for
#'   attributes of type `"count"`.
#'
#' @return A `patchwork` object if \pkg{patchwork} is installed, otherwise a
#'   list of two `ggplot` objects, `study` and `sites`.
#' @keywords internal
plot_cumcounts <- function(x, attribute, site_id = NULL, n_sites = 16L,
                           accumulate = NULL, data = NULL, predictions = NULL,
                           env = parent.frame()) {
  check_single_attribute(attribute, x$attributes)
  check_not_nominal(x, attribute)
  accumulate <- accumulate %||% identical(x$params$types[[attribute]],
                                          "count")
  data <- as.data.frame(x$data_ref, data = data, env = env)
  obs <- key_frame(data, x$params$keys)
  obs$value <- attribute_values(x, data, attribute)

  az <- x$attribute_scores
  sites <- az[az$attribute == attribute, c("site_id", "z", "flag")]
  if (!is.null(site_id)) {
    check_site_id(site_id, sites$site_id)
    selected <- site_id
  } else {
    ranked <- sites$site_id[order(-abs(sites$z))]
    flagged <- ranked[ranked %in% sites$site_id[sites$flag != 0L]]
    selected <- utils::head(if (length(flagged)) flagged else ranked,
                            n_sites)
  }
  pred <- NULL
  if (is.null(predictions)) {
    message("Pass `predictions =` to draw the expected counts.")
  } else {
    pred <- key_frame(predictions, x$params$keys)
    pred$value <- predictions[[attribute]]
    pred <- pred[pred$site_id %in% selected, , drop = FALSE]
  }
  cc <- cumcount_data(obs, pred, accumulate)
  pa <- x$patient_attribute_scores
  pa <- pa[pa$attribute == attribute, , drop = FALSE]
  cc$patients$flag <- pa$flag[match(cc$patients$patient_id, pa$patient_id)]

  site_mean <- cc$site_mean
  site_mean$flag <- factor(sites$flag[match(site_mean$site_id,
                                            sites$site_id)], levels = -2:2)
  last <- site_mean[site_mean$site_id %in% selected, , drop = FALSE]
  last <- last[order(last$site_id, -last$visit_index), , drop = FALSE]
  last <- last[!duplicated(last$site_id), , drop = FALSE]

  study_line <- ggplot2::geom_line(
    data = cc$study, ggplot2::aes(.data$visit_index, .data$cum_obs),
    colour = "goldenrod", linewidth = 1.2
  )
  # Selected sites keep their flag colour even when unflagged (0 = blue).
  shown <- site_mean$flag != "0" | site_mean$site_id %in% selected
  left <- ggplot2::ggplot(mapping = ggplot2::aes(.data$visit_index,
                                                 .data$cum_obs)) +
    ggplot2::geom_line(data = site_mean[!shown, ],
                       ggplot2::aes(group = .data$site_id),
                       colour = "grey70", alpha = 0.6) +
    ggplot2::geom_line(data = site_mean[shown, ],
                       ggplot2::aes(group = .data$site_id,
                                    colour = .data$flag), linewidth = 0.8) +
    study_line +
    ggplot2::geom_point(data = last, ggplot2::aes(colour = .data$flag),
                        size = 2) +
    ggplot2::scale_colour_manual(values = flag_colours, drop = TRUE,
                                 name = "Site flag") +
    ggplot2::theme_minimal() +
    ggplot2::labs(x = "Visit index", y = paste("Mean cumulative", attribute),
                  title = paste("Sites, N =", nrow(sites)))

  pat <- cc$patients[cc$patients$site_id %in% selected, , drop = FALSE]
  pat$flag <- factor(pat$flag, levels = -2:2)
  pat$facet <- site_facets(pat$site_id, selected, sites, pat$patient_id)
  sm <- site_mean[site_mean$site_id %in% selected, , drop = FALSE]
  sm$facet <- site_facets(sm$site_id, selected, sites, pat$patient_id,
                          pat$site_id)
  line_types <- c(`Site mean` = "solid", `Site expected` = "dashed",
                  `Study mean` = "solid")
  key_colours <- c("grey30", "grey30", "goldenrod")
  if (is.null(pred)) {
    line_types <- line_types[-2L]
    key_colours <- key_colours[-2L]
  }
  right <- ggplot2::ggplot(pat,
                           ggplot2::aes(.data$visit_index, .data$cum_obs)) +
    flag_lines(pat, alpha = 0.7, linewidth = 0.4) +
    ggplot2::geom_line(data = cc$study,
                       ggplot2::aes(linetype = "Study mean"),
                       colour = "goldenrod", linewidth = 1.2) +
    ggplot2::geom_line(data = sm,
                       ggplot2::aes(colour = .data$flag,
                                    linetype = "Site mean"),
                       linewidth = 1.2) +
    (if (!is.null(pred)) {
      ggplot2::geom_line(data = sm,
                         ggplot2::aes(y = .data$cum_pred,
                                      colour = .data$flag,
                                      linetype = "Site expected"),
                         linewidth = 1.2)
    }) +
    ggplot2::facet_wrap(~facet) +
    ggplot2::scale_colour_manual(values = flag_colours, drop = TRUE,
                                 name = "Flag") +
    ggplot2::scale_linetype_manual(
      values = line_types, breaks = names(line_types), name = "Line",
      guide = ggplot2::guide_legend(override.aes = list(
        colour = key_colours, linewidth = 1
      ))
    ) +
    ggplot2::theme_minimal() +
    ggplot2::labs(x = "Visit index", y = paste("Cumulative", attribute),
                  title = "Selected sites")

  # nocov start
  # Only reachable without patchwork installed.
  if (!requireNamespace("patchwork", quietly = TRUE)) {
    message("Install patchwork to combine the panels; returning a list.")
    return(list(study = left, sites = right))
  }
  # nocov end
  patchwork::wrap_plots(left, right, widths = c(1, 2))
}

#' Categorical levels over visits as an alluvial plot
#'
#' Shows how patients move between the levels of a binary, nominal or
#' ordinal attribute from visit to visit. Each selected site gets its own
#' facet, labelled with its z-score and number of patients; all other sites
#' are pooled into a last facet for comparison. Missing values are shown as
#' the level `"missing"`. The z-score of a nominal attribute is the one of
#' its most extreme level.
#'
#' Sites are selected in this order: `site_id` if given, otherwise the sites
#' flagged for `attribute`, otherwise the `n_sites` sites with the largest
#' absolute z-score. Needs \pkg{ggalluvial}.
#'
#' @inheritParams plot.hsps_funnel
#' @param attribute Binary, nominal or ordinal attribute.
#' @param site_id Optional site identifier(s), one facet per site.
#' @param n_sites Maximum number of selected sites.
#'
#' @return A `ggplot` object.
#' @keywords internal
plot_alluvial <- function(x, attribute, site_id = NULL, n_sites = 6L,
                          data = NULL, env = parent.frame()) {
  check_single_attribute(attribute, x$attributes)
  type <- x$params$types[[attribute]]
  if (!type %in% c("binary", "nominal", "ordinal")) {
    stop("Alluvial plots need a binary, nominal or ordinal attribute; `",
         attribute, "` is ", type, ". Use \"spaghetti\" or \"cumcounts\".",
         call. = FALSE)
  }
  if (!requireNamespace("ggalluvial", quietly = TRUE)) {
    stop("Install ggalluvial for alluvial plots.", call. = FALSE) # nocov
  }
  data <- as.data.frame(x$data_ref, data = data, env = env)
  obs <- key_frame(data, x$params$keys)
  level <- as.character(data[[attribute]])
  level[is.na(level)] <- "missing"
  levels <- x$params$levels[[attribute]]
  obs$level <- factor(level, levels = c(levels, "missing"))
  obs$level <- droplevels(obs$level)
  obs$visit <- factor(obs$visit, levels = sort(unique(obs$visit)))

  # Nominal attributes have one row per level; keep each site's most extreme.
  az <- x$attribute_scores
  az <- az[az$attribute == attribute, , drop = FALSE]
  az <- az[order(-abs(az$z)), , drop = FALSE]
  flagged <- unique(az$site_id[az$flag != 0L])
  sites <- az[!duplicated(az$site_id), c("site_id", "z"), drop = FALSE]
  if (!is.null(site_id)) {
    check_site_id(site_id, sites$site_id)
    selected <- site_id
  } else {
    selected <- utils::head(if (length(flagged)) flagged else sites$site_id,
                            n_sites)
  }

  is_selected <- obs$site_id %in% selected
  facet <- site_facets(obs$site_id[is_selected], selected, sites,
                       obs$patient_id[is_selected])
  labels <- levels(facet)
  obs$facet <- NA_character_
  obs$facet[is_selected] <- as.character(facet)
  if (any(!is_selected)) {
    other_label <- sprintf("Other sites\nN = %d",
                           length(unique(obs$patient_id[!is_selected])))
    obs$facet[!is_selected] <- other_label
    labels <- c(labels, other_label)
  }
  obs$facet <- factor(obs$facet, levels = labels)

  ggplot2::ggplot(obs, ggplot2::aes(x = .data$visit, stratum = .data$level,
                                    alluvium = .data$patient_id,
                                    fill = .data$level)) +
    ggalluvial::geom_flow(alpha = 0.5) +
    ggalluvial::geom_stratum(colour = NA) +
    ggplot2::facet_wrap(~facet, scales = "free_y") +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom") +
    ggplot2::labs(x = "Visit", y = "Patients", fill = attribute,
                  title = paste(attribute, "by site"))
}

#' Identifier columns with standard names
#'
#' @param data Data frame.
#' @param keys Named identifier columns: `site_id`, `subject_id`, `visit`.
#' @return A data frame with `site_id`, `patient_id` and `visit`.
#' @keywords internal
key_frame <- function(data, keys) {
  data.frame(
    site_id = as.character(data[[keys[["site_id"]]]]),
    patient_id = as.character(data[[keys[["subject_id"]]]]),
    visit = data[[keys[["visit"]]]],
    stringsAsFactors = FALSE
  )
}

#' Counts per patient, site and study
#'
#' @param obs Observed counts: `site_id`, `patient_id`, `visit`, `value`.
#' @param pred Optional predictions in the same format, e.g. for selected
#'   sites only.
#' @param accumulate Sum the values per participant; otherwise they are
#'   cumulative counts already.
#' @return A list with `patients` (observed cumulative counts per visit
#'   index), `study` (mean per visit index) and `site_mean` (observed and,
#'   where available, predicted mean per site and visit index). Means at
#'   visit index `k` use the patients with at least `k` visits.
#' @keywords internal
cumcount_data <- function(obs, pred = NULL, accumulate = FALSE) {
  index_visits <- function(df) {
    df <- df[order(df$patient_id, df$visit), , drop = FALSE]
    df$visit_index <- stats::ave(seq_along(df$patient_id), df$patient_id,
                                 FUN = seq_along)
    df$cum <- as.numeric(df$value)
    if (accumulate) {
      df$cum <- stats::ave(df$cum, df$patient_id, FUN = cumsum)
    }
    df
  }
  patients <- index_visits(obs)
  names(patients)[names(patients) == "cum"] <- "cum_obs"
  site_mean <- stats::aggregate(cum_obs ~ site_id + visit_index,
                                data = patients, FUN = mean)
  if (!is.null(pred) && nrow(pred) > 0L) {
    pred <- index_visits(pred)
    site_pred <- stats::aggregate(cum ~ site_id + visit_index, data = pred,
                                  FUN = mean)
    names(site_pred)[names(site_pred) == "cum"] <- "cum_pred"
    site_mean <- merge(site_mean, site_pred, all.x = TRUE)
  } else {
    site_mean$cum_pred <- NA_real_
  }
  list(
    patients = patients,
    study = stats::aggregate(cum_obs ~ visit_index, data = patients,
                             FUN = mean),
    site_mean = site_mean
  )
}

#' Validate a single attribute
#'
#' @param attribute Attribute name.
#' @param available Scored attributes.
#' @return `attribute`, invisibly.
#' @keywords internal
check_single_attribute <- function(attribute, available) {
  if (length(attribute) != 1L) {
    stop("Pass a single attribute.", call. = FALSE)
  }
  check_attributes(attribute, available)
  invisible(attribute)
}

#' Stop for nominal attributes
#'
#' @param x An `hsps` object.
#' @param attribute Scored attribute.
#' @return `attribute`, invisibly; errors for nominal attributes, which have
#'   no single value per visit to plot.
#' @keywords internal
check_not_nominal <- function(x, attribute) {
  if (identical(x$params$types[[attribute]], "nominal")) {
    stop("Nominal attribute `", attribute, "` cannot be plotted as ",
         "trajectories; use the attribute funnels or \"alluvial\".",
         call. = FALSE)
  }
  invisible(attribute)
}

#' Plotted values of a data column
#'
#' @param x An `hsps` object.
#' @param data Data used for scoring.
#' @param column Column of `data`.
#' @return Numeric values: scored binary and ordinal attributes are encoded
#'   as in scoring, other columns are returned as they are.
#' @keywords internal
attribute_values <- function(x, data, column) {
  if (!column %in% x$attributes) {
    return(data[[column]])
  }
  check_not_nominal(x, column)
  types <- x$params$types[column]
  encode_attributes(data, types, x$params$levels)[, column]
}

#' Patient lines coloured by flag, flagged lines on top
#'
#' @param df Data with `patient_id` and factor `flag`.
#' @param ... Passed to [ggplot2::geom_line()].
#' @return A list of two line layers.
#' @keywords internal
flag_lines <- function(df, ...) {
  list(
    ggplot2::geom_line(data = df[df$flag == "0", , drop = FALSE],
                       ggplot2::aes(group = .data$patient_id,
                                    colour = .data$flag), ...),
    ggplot2::geom_line(data = df[df$flag != "0", , drop = FALSE],
                       ggplot2::aes(group = .data$patient_id,
                                    colour = .data$flag), ...)
  )
}

#' Colour scale for flags
#'
#' @param colour_by `"patient"` or `"site"`, used in the legend title.
#' @return A ggplot2 scale.
#' @keywords internal
flag_colour_scale <- function(colour_by) {
  ggplot2::scale_colour_manual(
    values = flag_colours, drop = TRUE,
    name = paste0(if (colour_by == "site") "Site" else "Patient", " flag")
  )
}

#' Facet labels with site z-score and patient count
#'
#' @param site Site per row.
#' @param selected Selected sites, in facet order.
#' @param site_scores Data frame with `site_id` and `z`.
#' @param patient_id Patient identifiers used for counting.
#' @param patient_site Site of each `patient_id`.
#' @return A factor of labels `"site\nz = .., N = .."`.
#' @keywords internal
site_facets <- function(site, selected, site_scores, patient_id,
                        patient_site = site) {
  n <- tapply(patient_id, patient_site, function(p) length(unique(p)))
  z <- site_scores$z[match(selected, site_scores$site_id)]
  labels <- sprintf("%s\nz = %.1f, N = %d", selected, z,
                    as.integer(n[selected]))
  factor(labels[match(site, selected)], levels = labels)
}
