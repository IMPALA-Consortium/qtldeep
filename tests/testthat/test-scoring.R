test_that("direction mask retains only risk-aligned residuals", {
  obs <- matrix(c(2, 1, 3, 1, 0, 4), nrow = 2, byrow = TRUE)
  pred <- matrix(1, nrow = 2, ncol = 3)
  # residuals: row1 = (1, 0, 2); row2 = (0, -1, 3)
  vs_under <- deviation_scores_visit(obs, pred, directions = "under",
                                     weight = "identity")
  expect_equal(unname(vs_under$masked_residuals[1, ]), c(0, 0, 0))
  expect_equal(unname(vs_under$masked_residuals[2, ]), c(0, -1, 0))

  vs_over <- deviation_scores_visit(obs, pred, directions = "over",
                                    weight = "identity")
  expect_equal(unname(vs_over$masked_residuals[1, ]), c(1, 0, 2))
  expect_equal(unname(vs_over$masked_residuals[2, ]), c(0, 0, 3))

  vs_two <- deviation_scores_visit(obs, pred, weight = "identity")
  expect_equal(unname(vs_two$masked_residuals[2, ]), c(0, -1, 3))
})

test_that("identity weighting is the sum of squared masked residuals", {
  obs <- matrix(c(1, 3, -2), nrow = 1)
  pred <- matrix(0, nrow = 1, ncol = 3)
  vs <- deviation_scores_visit(obs, pred, weight = "identity")
  expect_equal(vs$score, 1 + 9 + 4)
})

test_that("variance weighting scales by inverse marginal variance", {
  obs <- matrix(c(2, 2, 4, 4), nrow = 2)  # each row is (2, 4)
  pred <- matrix(0, nrow = 2, ncol = 2)
  v <- c(2, 4)
  vs <- deviation_scores_visit(obs, pred, weight = "variance", variances = v)
  expect_equal(vs$score, rep(2^2 / 2 + 4^2 / 4, 2))
})

test_that("mahalanobis weighting matches the quadratic form", {
  set.seed(1)
  obs <- matrix(rnorm(200), nrow = 100)
  pred <- matrix(0, nrow = 100, ncol = 2)
  S <- matrix(c(2, 0.5, 0.5, 1), nrow = 2)
  vs <- deviation_scores_visit(obs, pred, weight = "mahalanobis", Sigma = S)
  r <- obs
  expect_equal(vs$score[1], as.numeric(r[1, ] %*% solve(S) %*% r[1, ]),
               tolerance = 1e-6)
})

test_that("top_k scoring averages the k largest contributions", {
  obs <- matrix(c(1, 2, 3, 10), nrow = 1)
  pred <- matrix(0, nrow = 1, ncol = 4)
  vs <- deviation_scores_visit(obs, pred, weight = "identity", top_k = 2)
  expect_equal(vs$score, mean(c(100, 9)))
  expect_error(
    deviation_scores_visit(obs, pred, weight = "mahalanobis", top_k = 2)
  )
})

test_that("scores are zero when reconstruction is perfect", {
  obs <- matrix(rnorm(50), nrow = 10)
  vs <- deviation_scores_visit(obs, obs, weight = "variance")
  expect_equal(vs$score, rep(0, 10))
})

test_that("signed residuals are returned unmasked (#1)", {
  obs <- matrix(c(1, -1, 2, -2), nrow = 2)
  pred <- matrix(0, nrow = 2, ncol = 2)
  vs <- deviation_scores_visit(obs, pred, directions = c("under", "over"))
  expect_equal(unname(vs$residuals), obs - pred)
  expect_equal(unname(vs$masked_residuals), matrix(c(0, -1, 2, 0), nrow = 2))
})
