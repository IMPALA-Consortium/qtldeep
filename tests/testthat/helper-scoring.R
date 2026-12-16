library(dplyr, warn.conflicts = FALSE)

# Fails if a plot (or each panel of a cumulative count plot) cannot be drawn
expect_plot_builds <- function(plot) {
  panels <- if (inherits(plot, "patchwork")) {
    list(plot[[1]], plot[[2]])
  } else if (inherits(plot, "ggplot")) {
    list(plot)
  } else {
    plot
  }
  for (panel in panels) expect_no_error(ggplot2::ggplot_build(panel))
}

make_scoring_data <- function(seed = 21, n_sites = 20L) {
  set.seed(seed)
  sizes <- sample(3:15, n_sites, replace = TRUE)
  subj <- data.frame(
    site_id = rep(sprintf("site%02d", seq_len(n_sites)), times = sizes),
    subject_id = sprintf("p%03d", seq_len(sum(sizes)))
  )
  d <- merge(subj, data.frame(visit = 1:4))
  d$day <- (d$visit - 1L) * 7L
  d$lab <- rnorm(nrow(d), 100, 10)
  d$ae <- rpois(nrow(d), 0.5)
  d$alt <- rlnorm(nrow(d), log(30), 0.5)
  pred <- d
  pred$lab <- 100
  pred$ae <- 0.5
  pred$alt <- 30
  list(data = d, pred = pred)
}
