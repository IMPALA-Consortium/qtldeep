test_that("prep_sequences builds normalized, padded per-subject sequences", {
  set.seed(1)
  df <- data.frame(
    site_id = rep(c("s1", "s2"), c(6, 4)),
    subject_id = rep(c("a", "b", "c", "d"), c(3, 3, 2, 2)),
    visit = c(1:3, 1:3, 1:2, 1:2),
    x1 = rnorm(10),
    x2 = rnorm(10, 5, 2),
    lbl = letters[1:10]
  )
  seqs <- prep_sequences(df)
  expect_s3_class(seqs, "qtldeep_seqs")
  expect_equal(length(seqs$x), 4L)
  expect_equal(dim(seqs$array), c(4L, 3L, 2L))
  expect_equal(rowSums(seqs$mask), c(3, 3, 2, 2))
  expect_equal(seqs$attributes, c("x1", "x2"))
  # pooled means after normalization are ~0
  pooled <- do.call(rbind, seqs$x)
  expect_equal(unname(colMeans(pooled)), c(0, 0), tolerance = 1e-8)
  # padding is zero
  expect_equal(seqs$array[4, 3, ], c(0, 0))
})

test_that("prep_sequences respects explicit attributes and no normalization", {
  df <- data.frame(
    site_id = "s1", subject_id = rep(c("a", "b"), each = 2),
    visit = c(1, 2, 1, 2), x1 = c(1, 2, 3, 4), x2 = c(10, 20, 30, 40)
  )
  seqs <- prep_sequences(df, attributes = "x2", normalize = FALSE)
  expect_equal(seqs$attributes, "x2")
  expect_equal(seqs$array[1, , 1], c(10, 20))
  expect_equal(seqs$array[2, , 1], c(30, 40))
})
