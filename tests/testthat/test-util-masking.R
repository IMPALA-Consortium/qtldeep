test_that("prediction passes mask every value exactly once", {
  value_masks <- prediction_masks("value", 0.25, n_units = 2L,
                                  n_attributes = 3L, n_visits = 5L)
  expect_length(value_masks, 4L)
  times_masked <- Reduce(`+`, lapply(value_masks, function(m) 1 * m))
  expect_true(all(times_masked == 1))
  first_pass <- value_masks[[1L]][1L, , ]
  expect_true(all(rowSums(first_pass) < 3L))
  expect_true(all(colSums(first_pass) < 5L))

  attribute_masks <- prediction_masks("attribute", 0.2, n_units = 2L,
                                      n_attributes = 3L, n_visits = 5L)
  expect_length(attribute_masks, 3L)
  expect_true(all(attribute_masks[[2L]][, , 2L]))
  expect_false(any(attribute_masks[[2L]][, , -2L]))

  row_masks <- prediction_masks("attribute", 0.2, n_units = 4L,
                                n_attributes = 2L)
  expect_equal(row_masks[[1L]], matrix(c(TRUE, FALSE), 4L, 2L, byrow = TRUE))
})

test_that("random attribute masks keep one attribute of every unit unmasked", {
  set.seed(1)
  rows <- random_mask("attribute", 0.9, n_units = 200L, n_attributes = 2L)
  expect_true(all(rowSums(rows) < 2L))
  expect_gt(mean(rows), 0.3)
  sequences <- random_mask("attribute", 0.5, n_units = 3L, n_attributes = 2L,
                           n_visits = 4L)
  expect_equal(dim(sequences), c(3L, 4L, 2L))
  expect_true(all(apply(sequences, c(1L, 3L), function(v) length(unique(v)))
                  == 1L))
  values <- random_mask("value", 0.5, n_units = 3L, n_attributes = 2L,
                        n_visits = 4L)
  expect_equal(dim(values), c(3L, 4L, 2L))
})

test_that("masking settings are checked", {
  expect_error(lstm(masking = "visit"), "must be one of")
  expect_error(feedforward(masking = "value"), "none, attribute")
  expect_error(lstm(mask_rate = 0), "above 0 and below 1")
  expect_error(check_masked_attributes("attribute", "lab"),
               "at least two attributes")
  expect_null(check_masked_attributes("value", "lab"))
})
