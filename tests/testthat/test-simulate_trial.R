test_that("simulate_trial returns a coherent hierarchical structure", {
  sim <- simulate_trial(n_sites = 8L, subjects_per_site = 5L, n_visits = 4L,
                        seed = 1)
  expect_s3_class(sim, "qtldeep_sim")
  expect_equal(nrow(sim$data), 8L * 5L * 4L)
  expect_equal(sum(sim$site_labels), 1L)
  expect_true(all(c("site_id", "subject_id", "visit") %in% names(sim$data)))
})

test_that("simulated counts are cumulative and binaries logical", {
  sim <- simulate_trial(n_sites = 4L, subjects_per_site = 3L, n_visits = 5L,
                        seed = 2)
  decreasing <- sim$data %>%
    group_by(subject_id) %>%
    summarise(decreasing = any(diff(count1) < 0)) %>%
    pull(decreasing)
  expect_false(any(decreasing))
  expect_type(sim$data %>% pull(bin1), "logical")
})
