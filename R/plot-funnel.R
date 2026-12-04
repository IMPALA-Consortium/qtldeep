#' Plot hierarchical study prediction scores
#'
#' One entry point for all plots of an `hsps` object. Returns the `ggplot`
#' (a patchwork object for `"cumcounts"`), so it can be extended with `+`.
#'
#' * `"site_funnel"`, `"patient_funnel"`: mean (transformed) visit deviation
#'   score per site or patient against its exposure, with two-sided control
#'   limits. Limits widen for small exposure, so a small site or a patient
#'   with few visits needs a larger deviation to be flagged.
#' * `"site_attribute_funnel"`, `"patient_attribute_funnel"`: signed mean
#'   residual per site or patient and attribute, with limits on the side(s)
#'   given by the attribute's risk direction.
#' * `"spaghetti"`: patient trajectories of a data column, see the
#'   `values_from`, `flags_from` and `show_predicted` options.
#' * `"cumcounts"`: cumulative counts per site and patient, as in
#'   `{simaerep}`, with the expected count from `predictions`.
#' * `"ecdf"`: site scores of the empirical quantile scoring against its
#'   threshold.
#'
#' Plots of raw values (`"spaghetti"`, `"cumcounts"`) read the data used for
#' scoring through its [hsps_dataref]. Predictions are not stored; pass them
#' as `predictions` to draw expected values. For [monitor()] objects they are
#' computed with [predict()].
#'
#' @param x An `hsps` object from [hsps()] or [monitor()].
#' @param what Plot type, see Details.
#' @param data Data used for scoring; looked up by name in `env` when `NULL`.
#' @param predictions Optional predictions with the identifier and attribute
#'   columns used in [hsps()], on the data scale.
#' @param env Environment to look up `data` in.
#' @param ... Options of the selected plot: `log_x` (`"auto"`, `TRUE` or
#'   `FALSE`; `"auto"` uses log10 when exposure spans at least one order of
#'   magnitude), `label_flagged`, `site_id`, `attributes` for the funnels;
#'   `values_from`, `flags_from`, `site_id`, `colour_by`, `show_predicted`
#'   for `"spaghetti"`; `attribute`, `site_id`, `n_sites` for
#'   `"cumcounts"`.
#'
#' @return A `ggplot` object, or a patchwork object for `"cumcounts"`.
#' @importFrom ggplot2 .data
#' @export
plot.hsps <- function(x,
                      what = c("site_funnel", "patient_funnel",
                               "site_attribute_funnel",
                               "patient_attribute_funnel", "spaghetti",
                               "cumcounts", "ecdf"),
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
    ecdf = plot_ecdf(x)
  )
}

#' @rdname plot.hsps
#' @export
plot.qtldeep_monitor <- function(x,
                                 what = c("site_funnel", "patient_funnel",
                                          "site_attribute_funnel",
                                          "patient_attribute_funnel",
                                          "spaghetti", "cumcounts", "ecdf"),
                                 data = NULL, predictions = NULL,
                                 env = parent.frame(), ...) {
  what <- match.arg(what)
  if (is.null(predictions) && what %in% c("spaghetti", "cumcounts")) {
    data <- as.data.frame(x$data_ref, data = data, env = env)
    predictions <- stats::predict(x, newdata = data)
  }
  NextMethod(what = what, data = data, predictions = predictions)
}

#' ECDF site scores against their threshold
#'
#' @param x An `hsps` object.
#' @return A `ggplot` object.
#' @keywords internal
plot_ecdf <- function(x) {
  check_hsps(x)
  ss <- x$site_scores
  alpha <- x$threshold$alpha
  ss$site_id <- factor(ss$site_id, levels = ss$site_id[order(ss$E_site)])
  ss$above <- ss$E_site > alpha
  ggplot2::ggplot(ss, ggplot2::aes(.data$E_site, .data$site_id,
                                   colour = .data$above)) +
    ggplot2::geom_vline(xintercept = alpha, linetype = "dashed",
                        colour = "firebrick") +
    ggplot2::geom_point() +
    ggplot2::scale_colour_manual(
      values = c(`FALSE` = "steelblue", `TRUE` = "firebrick"),
      name = "Above alpha"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 6)) +
    ggplot2::labs(x = "Site deviation score", y = NULL,
                  title = "Site scores against the empirical quantile")
}

#' Funnel plots of site and patient scores
#'
#' Internal implementations of the funnel types of [plot.hsps()].
#'
#' @param x An `hsps` object.
#' @param attributes Optional subset of attributes to plot.
#' @param site_id Optional site identifier(s); these sites' patients are
#'   highlighted and all other patients are drawn in grey.
#' @param log_x Use a log10 exposure axis: `TRUE`, `FALSE` or `"auto"`.
#' @param label_flagged Label flagged sites or patients with their identifier.
#'
#' @return A `ggplot` object.
#' @name plot_funnel
#' @keywords internal
NULL

#' @rdname plot_funnel
plot_site_funnel <- function(x, log_x = "auto", label_flagged = TRUE) {
  check_hsps(x)
  df <- x$site_funnel
  params <- attr(df, "params")
  lim <- bound_limits(funnel_limits(params, df$exposure, x$thresholds),
                      x$transform)
  funnel_plot_base(df, lim, data.frame(mu = params$mu),
                   resolve_log_x(log_x, df$exposure), label_flagged) +
    ggplot2::labs(x = paste("Site exposure", paste0("(", x$exposure, ")")),
                  y = transform_label(x$transform),
                  title = "Site deviation-score funnel")
}

#' Hide deviation-score limits below the score's lower bound
#'
#' @param lim Output of [funnel_limits()].
#' @param transform Deviation-score transform; scores are bounded at 0
#'   unless `transform = "log"`.
#' @return `lim` without unreachable limits.
#' @keywords internal
bound_limits <- function(lim, transform) {
  if (transform == "log") return(lim)
  lim[lim$limit >= 0, , drop = FALSE]
}

#' Axis label for transformed deviation scores
#'
#' @param transform `"log1p"`, `"log"` or `"none"`.
#' @return A character label.
#' @keywords internal
transform_label <- function(transform) {
  switch(transform,
    log1p = "Mean log(1 + deviation score)",
    log = "Mean log(deviation score)",
    none = "Mean deviation score"
  )
}

#' @rdname plot_funnel
plot_patient_funnel <- function(x, site_id = NULL, log_x = "auto",
                                label_flagged = TRUE) {
  check_hsps(x)
  if (is.null(x$patient_funnel)) {
    stop("`x` has no patient funnel; re-score with hsps().",
         call. = FALSE)
  }
  df <- x$patient_funnel
  params <- attr(df, "params")
  lim <- bound_limits(funnel_limits(params, df$exposure, x$thresholds),
                      x$transform)
  log_x <- resolve_log_x(log_x, df$exposure)
  background <- NULL
  if (!is.null(site_id)) {
    check_site_id(site_id, df$site_id)
    background <- df[!df$site_id %in% site_id, , drop = FALSE]
    df <- df[df$site_id %in% site_id, , drop = FALSE]
  }
  funnel_plot_base(df, lim, data.frame(mu = params$mu), log_x, label_flagged,
                   label = "patient_id", background = background) +
    ggplot2::labs(x = "Patient exposure (visits)",
                  y = transform_label(x$transform),
                  title = site_title("Patient deviation-score funnel",
                                     site_id))
}

#' @rdname plot_funnel
plot_site_attribute_funnel <- function(x, attributes = NULL, log_x = "auto",
                                       label_flagged = TRUE) {
  check_hsps(x)
  attributes <- check_attributes(attributes, x$attributes)
  az <- x$attribute_scores
  df <- az[az$attribute %in% attributes, , drop = FALSE]
  attribute_funnel_plot(x, df, attr(az, "params"), attributes,
                        resolve_log_x(log_x, df$exposure), label_flagged) +
    ggplot2::labs(x = paste("Site exposure", paste0("(", x$exposure, ")")),
                  title = "Site attribute residual funnels")
}

#' @rdname plot_funnel
plot_patient_attribute_funnel <- function(x, attributes = NULL,
                                          site_id = NULL, log_x = "auto",
                                          label_flagged = TRUE) {
  check_hsps(x)
  if (is.null(x$patient_attribute_scores)) {
    stop("`x` has no patient attribute scores; re-score with ",
         "hsps().", call. = FALSE)
  }
  attributes <- check_attributes(attributes, x$attributes)
  pa <- x$patient_attribute_scores
  df <- pa[pa$attribute %in% attributes, , drop = FALSE]
  log_x <- resolve_log_x(log_x, df$exposure)
  lim <- attribute_limits(x, df, attr(pa, "params"), attributes)
  background <- NULL
  if (!is.null(site_id)) {
    check_site_id(site_id, df$site_id)
    background <- df[!df$site_id %in% site_id, , drop = FALSE]
    df <- df[df$site_id %in% site_id, , drop = FALSE]
  }
  attribute_funnel_plot(x, df, attr(pa, "params"), attributes, log_x,
                        label_flagged, label = "patient_id",
                        background = background, lim = lim) +
    ggplot2::labs(x = "Patient exposure (visits)",
                  title = site_title("Patient attribute residual funnels",
                                     site_id))
}

#' Direction-aware control limits per attribute
#'
#' @param x An `hsps` object.
#' @param df Attribute scores with `attribute` and `exposure`.
#' @param params Funnel parameters per attribute.
#' @param attributes Attributes to include.
#' @return Output of [funnel_limits()] with an `attribute` column.
#' @keywords internal
attribute_limits <- function(x, df, params, attributes) {
  th <- x$thresholds
  do.call(rbind, lapply(attributes, function(a) {
    keep <- switch(x$directions[[a]], `two-sided` = th, under = th[th < 0],
                   over = th[th > 0])
    out <- funnel_limits(params[[a]], df$exposure[df$attribute == a], keep)
    out$attribute <- a
    out
  }))
}

#' Faceted attribute funnel plot
#'
#' @inheritParams attribute_limits
#' @inheritParams funnel_plot_base
#' @param lim Optional precomputed limits.
#' @return A `ggplot` object.
#' @keywords internal
attribute_funnel_plot <- function(x, df, params, attributes, log_x,
                                  label_flagged, label = "site_id",
                                  background = NULL, lim = NULL) {
  lim <- lim %||% attribute_limits(x, df, params, attributes)
  mu <- data.frame(attribute = attributes,
                   mu = vapply(params[attributes], `[[`, numeric(1L), "mu"))
  funnel_plot_base(df, lim, mu, log_x, label_flagged, label = label,
                   background = background) +
    ggplot2::facet_wrap(~attribute, scales = "free_y") +
    ggplot2::labs(y = "Mean signed residual")
}

#' Validate attribute names
#'
#' @param attributes Requested attributes, or `NULL` for all.
#' @param available Scored attributes.
#' @return The attributes to use.
#' @keywords internal
check_attributes <- function(attributes, available) {
  attributes <- attributes %||% available
  unknown <- setdiff(attributes, available)
  if (length(unknown) > 0L) {
    stop("Unknown attributes: ", paste(unknown, collapse = ", "),
         call. = FALSE)
  }
  attributes
}

#' Validate site identifiers
#'
#' @param site_id Requested sites.
#' @param available Known sites.
#' @return `site_id`, invisibly; errors on unknown sites.
#' @keywords internal
check_site_id <- function(site_id, available) {
  unknown <- setdiff(site_id, available)
  if (length(unknown) > 0L) {
    stop("Unknown sites: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  invisible(site_id)
}

#' Plot title with selected sites
#'
#' @param title Base title.
#' @param site_id Selected sites or `NULL`.
#' @return A character title.
#' @keywords internal
site_title <- function(title, site_id) {
  if (is.null(site_id)) return(title)
  paste0(title, ", site ", paste(site_id, collapse = ", "))
}

#' Resolve the `log_x` argument
#'
#' @param log_x `"auto"`, `TRUE` or `FALSE`.
#' @param exposure Exposures on the x axis.
#' @return `TRUE` for a log10 axis; `"auto"` gives `TRUE` when exposure spans
#'   at least one order of magnitude.
#' @keywords internal
resolve_log_x <- function(log_x, exposure) {
  if (identical(log_x, "auto")) {
    return(max(exposure) / max(1, min(exposure)) >= 10)
  }
  if (!isTRUE(log_x) && !isFALSE(log_x)) {
    stop("`log_x` must be \"auto\", TRUE or FALSE.", call. = FALSE)
  }
  log_x
}

#' Check for a scored object
#'
#' @param x Object to check.
#' @return `x`, invisibly; errors unless it is an `hsps` object.
#' @keywords internal
check_hsps <- function(x) {
  if (!inherits(x, "hsps")) {
    stop("`x` must come from hsps() or monitor().",
         call. = FALSE)
  }
  invisible(x)
}

flag_colours <- c(`-2` = "firebrick", `-1` = "darkorange", `0` = "steelblue",
                  `1` = "darkorange", `2` = "firebrick")

#' Funnel plot layers
#'
#' @param df Points with `exposure`, `metric` and `flag`.
#' @param lim Control limits from [funnel_limits()].
#' @param mu Data frame with the centre line `mu`.
#' @param log_x Use a log10 exposure axis.
#' @param label_flagged Label flagged points.
#' @param label Column used for labels.
#' @param background Optional points drawn in grey behind `df`.
#' @return A `ggplot` object.
#' @keywords internal
funnel_plot_base <- function(df, lim, mu, log_x, label_flagged,
                             label = "site_id", background = NULL) {
  df$flag <- factor(df$flag, levels = -2:2)
  lim$limit_type <- ifelse(abs(lim$threshold) >= max(abs(lim$threshold)),
                           "outer", "inner")
  p <- ggplot2::ggplot(df, ggplot2::aes(.data$exposure, .data$metric)) +
    ggplot2::geom_hline(data = mu, ggplot2::aes(yintercept = .data$mu),
                        colour = "grey40") +
    ggplot2::geom_line(
      data = lim,
      ggplot2::aes(.data$exposure, .data$limit,
                   group = .data$threshold, linetype = .data$limit_type),
      colour = "grey30"
    ) +
    (if (!is.null(background)) {
      ggplot2::geom_point(data = background, colour = "grey80", size = 1)
    }) +
    ggplot2::geom_point(ggplot2::aes(colour = .data$flag), size = 2) +
    ggplot2::scale_colour_manual(values = flag_colours, drop = TRUE,
                                 name = "Flag") +
    ggplot2::scale_linetype_manual(
      values = c(inner = "dashed", outer = "solid"), name = "Limit"
    ) +
    ggplot2::theme_minimal()
  if (label_flagged && any(df$flag != "0")) {
    p <- p + ggplot2::geom_text(
      data = df[df$flag != "0", , drop = FALSE],
      ggplot2::aes(label = .data[[label]]), vjust = -0.7, size = 3,
      check_overlap = TRUE
    )
  }
  if (log_x) p <- p + ggplot2::scale_x_log10()
  p
}
