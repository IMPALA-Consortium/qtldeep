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

test_that("simulated counts are given per visit or cumulatively", {
  sim_per_visit <- simulate_trial(n_sites = 3L, subjects_per_site = 2L,
                                  n_visits = 4L, counts = "per_visit",
                                  seed = 4)
  sim_cumulative <- simulate_trial(n_sites = 3L, subjects_per_site = 2L,
                                   n_visits = 4L, counts = "cumulative",
                                   seed = 4)
  summed <- sim_per_visit$data %>%
    group_by(subject_id) %>%
    mutate(count1 = cumsum(count1)) %>%
    ungroup() %>%
    pull(count1)
  expect_equal(summed, sim_cumulative$data %>% pull(count1))
  per_visit_type <- sim_per_visit$attributes %>%
    filter(name == "count1") %>%
    pull(type)
  cumulative_type <- sim_cumulative$attributes %>%
    filter(name == "count1") %>%
    pull(type)
  expect_equal(per_visit_type, "count")
  expect_equal(cumulative_type, "cumulative_count")
})

test_that("sites can enroll different numbers of subjects", {
  sizes <- c(2L, 5L, 1L)
  sim <- simulate_trial(n_sites = 3L, subjects_per_site = sizes,
                        n_visits = 2L, seed = 5)
  subjects_per_site <- sim$data %>%
    distinct(site_id, subject_id) %>%
    count(site_id) %>%
    pull(n)
  expect_equal(subjects_per_site, sizes)
  expect_error(simulate_trial(n_sites = 3L, subjects_per_site = c(2L, 3L)),
               "one per site")
  expect_error(simulate_trial(n_sites = 3L, subjects_per_site = 0L),
               "at least 1")
})

test_that("dropout ends the visits of some subjects early", {
  sim_complete <- simulate_trial(n_sites = 4L, subjects_per_site = 10L,
                                 n_visits = 6L, seed = 6)
  sim_dropout <- simulate_trial(n_sites = 4L, subjects_per_site = 10L,
                                n_visits = 6L, dropout = 0.2, seed = 6)
  visits_complete <- sim_complete$data %>%
    count(subject_id) %>%
    pull(n)
  visits_dropout <- sim_dropout$data %>%
    count(subject_id) %>%
    pull(n)
  expect_true(all(visits_complete == 6L))
  expect_true(any(visits_dropout < 6L))
  expect_true(all(visits_dropout >= 1L))
  last_visits <- sim_dropout$data %>%
    summarise(gapless = all(visit == seq_along(visit)), .by = subject_id) %>%
    pull(gapless)
  expect_true(all(last_visits))
  expect_error(simulate_trial(dropout = 1), "below 1")
})

