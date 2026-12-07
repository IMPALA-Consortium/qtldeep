library(dplyr, warn.conflicts = FALSE)

make_scoring_data <- function(seed = 21, n_sites = 20L) {
  set.seed(seed)
  sizes <- sample(3:15, n_sites, replace = TRUE)
  subj <- data.frame(
    site_id = rep(sprintf("site%02d", seq_len(n_sites)), times = sizes),
    subject_id = sprintf("p%03d", seq_len(sum(sizes)))
  )
  d <- merge(subj, data.frame(visit = 1:4))
  d$lab <- rnorm(nrow(d), 100, 10)
  d$ae <- rpois(nrow(d), 0.5)
  pred <- d
  pred$lab <- 100
  pred$ae <- 0.5
  list(data = d, pred = pred)
}
