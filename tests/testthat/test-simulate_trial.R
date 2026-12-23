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

test_that("continuous attributes can be correlated", {
  sim_independent <- simulate_trial(n_sites = 10L, subjects_per_site = 10L,
                                    p_cont = 2L, anomaly = "none", seed = 7)
  sim_correlated <- simulate_trial(n_sites = 10L, subjects_per_site = 10L,
                                   p_cont = 2L, anomaly = "none",
                                   correlation = 0.9, seed = 7)
  independent <- sim_independent$data %>%
    summarise(r = cor(cont1, cont2)) %>%
    pull(r)
  correlated <- sim_correlated$data %>%
    summarise(r = cor(cont1, cont2)) %>%
    pull(r)
  expect_lt(abs(independent), 0.2)
  expect_gt(correlated, 0.8)
  expect_error(simulate_trial(correlation = 1), "below 1")
})

test_that("plausible anomalies alter the first continuous attribute at anomalous sites only", {
  simulate <- function(anomaly, effect_size = 2) {
    simulate_trial(n_sites = 6L, subjects_per_site = 4L, n_visits = 4L,
                   p_cont = 2L, anomaly = anomaly, anomaly_fraction = 0.5,
                   effect_size = effect_size, seed = 8)
  }
  # A shift of 0 draws the same anomalous sites but leaves the data unchanged
  sim_none <- simulate("shift", effect_size = 0)
  for (anomaly in c("swap", "permute", "resample", "repeat_first")) {
    sim <- simulate(anomaly)
    anomalous_sites <- names(sim$site_labels)[sim$site_labels]
    changed <- sim$data %>%
      mutate(changed = cont1 != sim_none$data$cont1) %>%
      summarise(changed = any(changed), .by = site_id)
    expect_true(all(changed %>%
                      filter(site_id %in% anomalous_sites) %>%
                      pull(changed)), label = anomaly)
    expect_false(any(changed %>%
                       filter(!site_id %in% anomalous_sites) %>%
                       pull(changed)), label = anomaly)
    expect_equal(sim$data$cont2, sim_none$data$cont2)
  }
  sim_repeat <- simulate("repeat_first")
  repeated <- sim_repeat$data %>%
    filter(sim_repeat$site_labels[site_id]) %>%
    summarise(constant = n_distinct(cont1) == 1L, .by = subject_id) %>%
    pull(constant)
  expect_true(all(repeated))
})

