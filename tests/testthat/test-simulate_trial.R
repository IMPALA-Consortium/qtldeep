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

test_that("simulated counts are given per visit or cumulatively (#19)", {
  # Strategy: simulate the same trial twice with the same seed, once with
  # counts per visit and once with cumulative counts. Summing the counts per
  # visit of each participant must give the cumulative counts, and the
  # attribute types say which form was given.

  # The same trial with counts per visit and cumulative counts
  sim_per_visit <- simulate_trial(n_sites = 3L, subjects_per_site = 2L,
                                  n_visits = 4L, counts = "per_visit",
                                  seed = 4)
  sim_cumulative <- simulate_trial(n_sites = 3L, subjects_per_site = 2L,
                                   n_visits = 4L, counts = "cumulative",
                                   seed = 4)
  # Counts per visit summed per participant
  summed <- sim_per_visit$data %>%
    group_by(subject_id) %>%
    mutate(count1 = cumsum(count1)) %>%
    ungroup() %>%
    pull(count1)
  # equal the cumulative counts
  expect_equal(summed, sim_cumulative$data %>% pull(count1))
  # Type of count1 in each simulation
  per_visit_type <- sim_per_visit$attributes %>%
    filter(name == "count1") %>%
    pull(type)
  cumulative_type <- sim_cumulative$attributes %>%
    filter(name == "count1") %>%
    pull(type)
  expect_equal(per_visit_type, "count")
  expect_equal(cumulative_type, "cumulative_count")
})
