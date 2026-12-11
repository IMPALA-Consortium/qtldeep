#' Funnel plots of site and patient scores
#'
#' Internal implementations of the funnel types of [plot.hsps_funnel()].
#'
#' @param x An `hsps_funnel` object.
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
  df <- x$site_funnel
  params <- attr(df, "params")
  method <- x$method
  lim <- bound_limits(funnel_limits(params, df$exposure, method$thresholds),
                      method$transform)
  funnel_plot_base(df, lim, data.frame(mu = params$mu),
                   resolve_log_x(log_x, df$exposure), label_flagged) +
    ggplot2::labs(x = paste("Site exposure",
                            paste0("(", method$exposure, ")")),
                  y = transform_label(method$transform),
                  title = "Site deviation-score funnel")
}

#' @rdname plot_funnel
plot_patient_funnel <- function(x, site_id = NULL, log_x = "auto",
                                label_flagged = TRUE) {
  df <- x$patient_funnel
  params <- attr(df, "params")
  method <- x$method
  lim <- bound_limits(funnel_limits(params, df$exposure, method$thresholds),
                      method$transform)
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
                  y = transform_label(method$transform),
                  title = site_title("Patient deviation-score funnel",
                                     site_id))
}

#' @rdname plot_funnel
plot_site_attribute_funnel <- function(x, attributes = NULL, log_x = "auto",
                                       label_flagged = TRUE) {
  attributes <- check_attributes(attributes, x$attributes)
  az <- x$attribute_scores
  df <- attribute_panels(az[az$attribute %in% attributes, , drop = FALSE])
  attribute_funnel_plot(x, df, attr(az, "params"),
                        resolve_log_x(log_x, df$exposure), label_flagged) +
    ggplot2::labs(x = paste("Site exposure",
                            paste0("(", x$method$exposure, ")")),
                  title = "Site attribute residual funnels")
}

#' @rdname plot_funnel
plot_patient_attribute_funnel <- function(x, attributes = NULL,
                                          site_id = NULL, log_x = "auto",
                                          label_flagged = TRUE) {
  attributes <- check_attributes(attributes, x$attributes)
  pa <- x$patient_attribute_scores
  df <- attribute_panels(pa[pa$attribute %in% attributes, , drop = FALSE])
  log_x <- resolve_log_x(log_x, df$exposure)
  lim <- attribute_limits(x, df, attr(pa, "params"))
  background <- NULL
  if (!is.null(site_id)) {
    check_site_id(site_id, df$site_id)
    background <- df[!df$site_id %in% site_id, , drop = FALSE]
    df <- df[df$site_id %in% site_id, , drop = FALSE]
  }
  attribute_funnel_plot(x, df, attr(pa, "params"), log_x,
                        label_flagged, label = "patient_id",
                        background = background, lim = lim) +
    ggplot2::labs(x = "Patient exposure (visits)",
                  title = site_title("Patient attribute residual funnels",
                                     site_id))
}

#' Panel of each attribute score
#'
#' @param df Attribute scores with `attribute` and `level`.
#' @return `df` with `panel`: the attribute, or `<attribute>_<level>` for
#'   levels of nominal attributes, as named in the funnel parameters.
#' @keywords internal
attribute_panels <- function(df) {
  df$panel <- ifelse(is.na(df$level), df$attribute,
                     paste0(df$attribute, "_", df$level))
  df
}

#' Direction-aware control limits per attribute
#'
#' @param x An `hsps` object.
#' @param df Attribute scores with `panel`, `direction` and `exposure`.
#' @param params Funnel parameters per panel.
#' @return Output of [funnel_limits()] with a `panel` column.
#' @keywords internal
attribute_limits <- function(x, df, params) {
  th <- x$method$thresholds
  do.call(rbind, lapply(unique(df$panel), function(panel) {
    in_panel <- df$panel == panel
    keep <- switch(df$direction[in_panel][1L], `two-sided` = th,
                   under = th[th < 0], over = th[th > 0])
    out <- funnel_limits(params[[panel]], df$exposure[in_panel], keep)
    out$panel <- panel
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
attribute_funnel_plot <- function(x, df, params, log_x, label_flagged,
                                  label = "site_id", background = NULL,
                                  lim = NULL) {
  lim <- lim %||% attribute_limits(x, df, params)
  panels <- unique(df$panel)
  mu <- data.frame(panel = panels,
                   mu = vapply(params[panels], `[[`, numeric(1L), "mu"))
  funnel_plot_base(df, lim, mu, log_x, label_flagged, label = label,
                   background = background) +
    ggplot2::facet_wrap(~panel, scales = "free_y") +
    ggplot2::labs(y = "Mean signed residual")
}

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
  # The centre line spans the same exposures as the limits.
  if ("panel" %in% names(mu)) {
    exposures <- split(lim$exposure, lim$panel)[mu$panel]
  } else {
    exposures <- list(lim$exposure)
  }
  mu$exposure_min <- vapply(exposures, min, numeric(1L))
  mu$exposure_max <- vapply(exposures, max, numeric(1L))
  p <- ggplot2::ggplot(df, ggplot2::aes(.data$exposure, .data$metric)) +
    ggplot2::geom_segment(
      data = mu,
      ggplot2::aes(x = .data$exposure_min, xend = .data$exposure_max,
                   y = .data$mu, yend = .data$mu),
      colour = "grey40"
    ) +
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

flag_colours <- c(`-2` = "firebrick", `-1` = "darkorange", `0` = "steelblue",
                  `1` = "darkorange", `2` = "firebrick")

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
