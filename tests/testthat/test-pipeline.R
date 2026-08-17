test_that("simulate_trial returns a coherent hierarchical structure", {
  sim <- simulate_trial(n_sites = 8L, subjects_per_site = 5L, n_visits = 4L,
                        seed = 1)
  expect_s3_class(sim, "qtldeep_sim")
  expect_equal(nrow(sim$data), 8L * 5L * 4L)
  expect_equal(sum(sim$site_labels), 1L)
  expect_true(all(c("site_id", "subject_id", "visit") %in% names(sim$data)))
})

test_that("drill_down traces patients, visits and attributes", {
  sim <- simulate_trial(n_sites = 8L, subjects_per_site = 5L, n_visits = 4L,
                        seed = 2)
  seqs <- prep_sequences(sim$data, attributes = sim$attributes$name)
  obs <- do.call(rbind, seqs$x)
  pred <- obs + rnorm(length(obs), 0, 0.01)
  vs <- deviation_scores_visit(obs, pred, weight = "variance")
  ids <- seqs$ids
  visit_df <- data.frame(
    site_id = rep(ids$site_id, times = seqs$lengths),
    patient_id = rep(ids$subject_id, times = seqs$lengths),
    visit = unlist(lapply(seqs$lengths, seq_len)),
    score = vs$score
  )
  contrib <- as.data.frame(vs$contributions)
  names(contrib) <- paste0("contrib_", names(contrib))
  visit_df <- cbind(visit_df, contrib)
  pat <- aggregate_patient(visit_df, "mean")
  pat$site_id <- ids$site_id[match(pat$patient_id, ids$subject_id)]
  site <- aggregate_site(pat, "mean")
  thr <- calibrate_threshold(stats::setNames(site$E_site, site$site_id),
                             q = 0.9)
  mon <- structure(
    list(visit_data = visit_df, patient_scores = pat, site_scores = site,
         threshold = thr, flags = flag_sites(site, thr),
         directions = stats::setNames(rep("two-sided",
                                          length(sim$attributes$name)),
                                      sim$attributes$name),
         g1 = "mean", g2 = "mean", model_type = "none", model = NULL,
         attributes = sim$attributes$name, seqs = seqs),
    class = "qtldeep_monitor"
  )
  dd <- drill_down(mon, site_id = site$site_id[which.max(site$E_site)])
  expect_s3_class(dd, "qtldeep_drilldown")
  expect_true(nrow(dd$patients) > 0)
  expect_true(nrow(dd$attributes) == length(sim$attributes$name))
  expect_true(all(dd$attributes$contribution >= 0))
})

test_that("monitor runs end-to-end with the LSTM autoencoder", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 10L, subjects_per_site = 6L, n_visits = 4L,
                        seed = 3)
  mon <- monitor(sim$data, attributes = sim$attributes$name,
                 model = "lstm_ae", q = 0.9,
                 model_args = list(epochs = 2L, latent_dim = 4L,
                                   hidden_dim = 8L),
                 verbose = FALSE)
  expect_s3_class(mon, "qtldeep_monitor")
  expect_equal(nrow(mon$site_scores), 10L)
  expect_true(all(grepl("^contrib_", grep("contrib", names(mon$visit_data),
                                          value = TRUE))))
  expect_output(print(mon), "qtldeep monitor")
})
