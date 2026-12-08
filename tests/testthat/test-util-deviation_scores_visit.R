test_that("direction masks keep only deviations on the risk side (#4)", {
  # Strategy: two visits with known residuals, some too high and one too
  # low. "under" must keep only the negative residual, "over" only the
  # positive ones, and "two-sided" all of them.

  # Observed values of two visits (rows) for three attributes (columns)
  observed <- matrix(c(2, 1, 3,
                       1, 0, 4), nrow = 2, byrow = TRUE)
  # Every prediction is 1, so the residuals are (1, 0, 2) and (0, -1, 3)
  predicted <- matrix(1, nrow = 2, ncol = 3)

  # Score with all attributes at risk of under-reporting
  scores_under <- deviation_scores_visit(observed, predicted,
                                         directions = "under",
                                         weight = "identity")
  # Only the negative residual is kept
  expect_equal(scores_under$masked_residuals,
               matrix(c(0, 0, 0,
                        0, -1, 0), nrow = 2, byrow = TRUE),
               ignore_attr = TRUE)

  # Score with all attributes at risk of over-reporting
  scores_over <- deviation_scores_visit(observed, predicted,
                                        directions = "over",
                                        weight = "identity")
  # Only the positive residuals are kept
  expect_equal(scores_over$masked_residuals,
               matrix(c(1, 0, 2,
                        0, 0, 3), nrow = 2, byrow = TRUE),
               ignore_attr = TRUE)

  # Score with deviations on both sides counting (default)
  scores_two_sided <- deviation_scores_visit(observed, predicted,
                                             weight = "identity")
  # All residuals are kept
  expect_equal(scores_two_sided$masked_residuals,
               matrix(c(1, 0, 2,
                        0, -1, 3), nrow = 2, byrow = TRUE),
               ignore_attr = TRUE)
})

test_that("equal weighting sums the squared masked residuals (#4)", {
  # Strategy: one visit with residuals 1, 3 and -2. With equal weighting
  # the visit deviation score must be 1 + 9 + 4 = 14.

  # Observed values of one visit for three attributes
  observed <- matrix(c(1, 3, -2), nrow = 1)
  # Every prediction is 0, so the residuals equal the observed values
  predicted <- matrix(0, nrow = 1, ncol = 3)
  # Score with equal weighting of attributes
  scores <- deviation_scores_visit(observed, predicted, weight = "identity")
  # The score is the sum of the squared residuals
  expect_equal(scores$score, 1 + 9 + 4)
})

test_that("Mahalanobis weighting uses the inverse residual covariance (#4)", {
  # Strategy: 100 visits with two attributes and a given residual covariance.
  # Each visit deviation score must equal r' S^-1 r, the Mahalanobis
  # distance of its residual vector r.

  # Fix the random numbers so the test is reproducible
  set.seed(1)
  # Observed values of 100 visits for two attributes
  observed <- matrix(rnorm(200), nrow = 100)
  # Every prediction is 0, so the residuals equal the observed values
  predicted <- matrix(0, nrow = 100, ncol = 2)
  # Residual covariance with correlated attributes
  covariance <- matrix(c(2, 0.5,
                         0.5, 1), nrow = 2)
  # Score with Mahalanobis weighting
  scores <- deviation_scores_visit(observed, predicted,
                                   weight = "mahalanobis",
                                   Sigma = covariance)
  # r' S^-1 r for every visit (row) of the residual matrix
  expected <- rowSums((observed %*% solve(covariance)) * observed)
  # Each visit deviation score is its Mahalanobis distance
  expect_equal(scores$score, expected, tolerance = 1e-6)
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
  vs <- deviation_scores_visit(obs, obs)
  expect_equal(vs$score, rep(0, 10))
})

test_that("signed residuals keep their sign and are not masked (#4)", {
  # Strategy: two attributes with opposite directions and residuals of both
  # signs. The stored residuals must keep every value with its sign; only
  # the masked residuals used for the visit deviation score drop the side
  # that does not count.

  # Observed values of two visits; attribute 1 is (1, -1), attribute 2 (2, -2)
  observed <- matrix(c(1, -1, 2, -2), nrow = 2)
  # Every prediction is 0, so the residuals equal the observed values
  predicted <- matrix(0, nrow = 2, ncol = 2)
  # Attribute 1 counts when too low, attribute 2 when too high
  scores <- deviation_scores_visit(observed, predicted,
                                   directions = c("under", "over"))
  # Signed residuals are kept in full
  expect_equal(scores$residuals, observed, ignore_attr = TRUE)
  # Masked residuals keep -1 for attribute 1 and 2 for attribute 2
  expect_equal(scores$masked_residuals, matrix(c(0, -1, 2, 0), nrow = 2),
               ignore_attr = TRUE)
})

test_that("visit deviation score validator checks lengths", {
  observed <- matrix(c(1, 2, 3, 4), nrow = 2)
  predicted <- matrix(0, nrow = 2, ncol = 2)
  scores <- deviation_scores_visit(observed, predicted, weight = "identity")
  scores$score <- scores$score[-1]
  expect_error(validate_hsps_visit_deviation_scores(scores),
               "differ in length")
})

test_that("Mahalanobis scores use only the observed attributes of a visit (#9)", {
  # Strategy: three attributes with correlated residuals; the third value of
  # the first visit is missing. Its score must be the Mahalanobis distance of
  # the two observed residuals, using their block of the covariance,
  # rescaled to three attributes. The complete second visit uses the full
  # covariance.

  # Residual covariance of the three attributes
  covariance <- matrix(c(1.0, 0.5, 0.2,
                         0.5, 1.0, 0.3,
                         0.2, 0.3, 1.0), nrow = 3)
  # Observed values of two visits; the first visit lacks attribute 3
  observed <- matrix(c(1.0, -1.0, NA,
                       0.5, 0.2, -0.3), nrow = 2, byrow = TRUE)
  # Every prediction is 0, so the residuals equal the observed values
  predicted <- matrix(0, nrow = 2, ncol = 3)
  # Score with Mahalanobis weighting
  scores <- deviation_scores_visit(observed, predicted,
                                   weight = "mahalanobis",
                                   Sigma = covariance)

  # Observed residuals of the first visit (attributes 1 and 2)
  first_residuals <- c(1.0, -1.0)
  # Covariance block of attributes 1 and 2
  first_covariance <- covariance[1:2, 1:2]
  # Mahalanobis distance of the observed residuals
  first_distance <- drop(t(first_residuals) %*% solve(first_covariance) %*%
                           first_residuals)
  # The first visit score rescales this distance from 2 to 3 attributes
  expect_equal(scores$score[1], first_distance * 3 / 2, tolerance = 1e-6)
  # The first visit has 2 observed attributes
  expect_equal(scores$n_observed[1], 2L)

  # Residuals of the complete second visit
  second_residuals <- c(0.5, 0.2, -0.3)
  # Mahalanobis distance with the full covariance
  second_distance <- drop(t(second_residuals) %*% solve(covariance) %*%
                            second_residuals)
  # The second visit score is this distance, unchanged
  expect_equal(scores$score[2], second_distance, tolerance = 1e-6)
})

test_that("top-k scoring picks among observed attributes only (#9)", {
  # Strategy: with top_k = 2, a visit with two observed attributes averages
  # both, and a visit with one observed attribute uses that one alone.
  # Missing attributes are never picked.

  # Observed values of two visits; the first lacks attribute 2, the second
  # lacks attributes 1 and 2
  observed <- matrix(c(3, NA, 1,
                       NA, NA, 2), nrow = 2, byrow = TRUE)
  # Every prediction is 0, so the contributions are the squared values
  predicted <- matrix(0, nrow = 2, ncol = 3)
  # Score the mean of the two largest contributions per visit
  scores <- deviation_scores_visit(observed, predicted, weight = "identity",
                                   top_k = 2)
  # First visit: mean of 9 and 1
  expect_equal(scores$score[1], mean(c(9, 1)))
  # Second visit: only 4 is observed
  expect_equal(scores$score[2], 4)
})

test_that("visits without observed attributes get no score", {
  observed <- matrix(c(1, 2, NA, NA, 0.5, -1), nrow = 3, byrow = TRUE)
  predicted <- matrix(0, nrow = 3, ncol = 2)
  covariance <- matrix(c(1, 0.3, 0.3, 1), nrow = 2)
  scores_identity <- deviation_scores_visit(observed, predicted)
  scores_mahalanobis <- deviation_scores_visit(observed, predicted,
                                               weight = "mahalanobis",
                                               Sigma = covariance)
  expect_equal(scores_identity$n_observed, c(2L, 0L, 2L))
  expect_true(is.na(scores_identity$score[2]))
  expect_true(is.na(scores_mahalanobis$score[2]))
  expect_false(anyNA(scores_mahalanobis$score[c(1, 3)]))
})
