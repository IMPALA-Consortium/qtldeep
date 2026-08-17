# Generates the bundled example dataset `qtl_trial`.
# Run from the package root: source("data-raw/qtl_trial.R")

devtools::load_all()

sim <- simulate_trial(
  n_sites = 24L,
  subjects_per_site = 25L,
  n_visits = 6L,
  p_cont = 4L,
  p_count = 1L,
  p_binary = 1L,
  anomaly = "under",
  anomaly_fraction = 0.125,
  effect_size = 1.5,
  seed = 42
)

qtl_trial <- sim$data
qtl_trial_labels <- sim$site_labels

if (requireNamespace("usethis", quietly = TRUE)) {
  usethis::use_data(qtl_trial, qtl_trial_labels, overwrite = TRUE)
} else {
  dir.create("data", showWarnings = FALSE)
  save(qtl_trial, qtl_trial_labels, file = "data/qtl_trial.rda",
       compress = "bzip2")
}
