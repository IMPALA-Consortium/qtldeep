test_that("aggregate_patient applies each g1 operator", {
  df <- data.frame(
    patient_id = c("a", "a", "a", "b", "b"),
    score = c(1, 2, 6, 3, 5)
  )
  expect_equal(aggregate_patient(df, "mean")$E_patient, c(3, 4))
  expect_equal(aggregate_patient(df, "median")$E_patient, c(2, 4))
  expect_equal(aggregate_patient(df, "sum")$E_patient, c(9, 8))
  expect_equal(aggregate_patient(df, "max")$E_patient, c(6, 5))
  expect_equal(aggregate_patient(df)$n_visits, c(3L, 2L))
})

test_that("aggregate_site applies each g2 operator", {
  df <- data.frame(
    site_id = rep(c("s1", "s2"), c(5, 3)),
    E_patient = c(1, 2, 3, 4, 100, 2, 4, 6)
  )
  m <- aggregate_site(df, "mean")
  expect_equal(m$E_site, c(mean(c(1, 2, 3, 4, 100)), 4))
  tr <- aggregate_site(df, "trimmed", trim = 0.2)
  s1_trimmed <- tr %>% filter(site_id == "s1") %>% pull(E_site)
  expect_equal(s1_trimmed, mean(c(2, 3, 4)))
  md <- aggregate_site(df, "median")
  expect_equal(md$E_site, c(3, 4))
  expect_equal(m$n_patients, c(5L, 3L))
})

test_that("recommend_g2 follows the site-size guideline", {
  expect_equal(recommend_g2(c(2, 7, 15)), c("median", "trimmed", "mean"))
})
