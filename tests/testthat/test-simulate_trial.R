test_that("simulate_trial returns a coherent hierarchical structure", {
  sim <- simulate_trial(n_sites = 8L, subjects_per_site = 5L, n_visits = 4L,
                        seed = 1)
  expect_s3_class(sim, "qtldeep_sim")
  expect_equal(nrow(sim$data), 8L * 5L * 4L)
  expect_equal(sum(sim$site_labels), 1L)
  expect_true(all(c("site_id", "subject_id", "visit") %in% names(sim$data)))
})
