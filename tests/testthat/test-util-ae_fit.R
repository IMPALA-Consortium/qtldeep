test_that("feed-forward autoencoder fits and reconstructs", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  simulated <- make_scoring_data()
  data <- simulated$data
  keys <- c(site_id = "site_id", subject_id = "subject_id", visit = "visit")
  prepared <- prep_apply(prep_fit(data, keys, "day", c("lab", "ae")), data)
  fit <- ae_fit(prepared, latent_dim = 3L, hidden = c(16L, 8L), epochs = 3L,
                batch_size = 25L, seed = 1, verbose = FALSE)
  expect_s3_class(fit, "qtldeep_ae")
  expect_equal(fit$attributes, c("x1", "x2"))
  rec <- reconstruct(fit, prepared)
  expect_equal(dim(rec), c(nrow(data), 2L))
  expect_true(all(is.finite(rec)))
})

test_that("missing values and padding do not enter the training loss (#8)", {
  # Strategy: two visits with two attributes; the second attribute is missing
  # at the second visit. The loss averages squared errors over the observed
  # values of each attribute, then over attributes: (1 + 9) / 2 = 5 and
  # 4 / 1 = 4 give 4.5. Changing the prediction of the missing value must
  # not change the loss, and the same values as one padded sequence must
  # give the same loss.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Observed values: visit 1 (1, 2), visit 2 (3, missing)
  observed <- torch::torch_tensor(rbind(c(1, 2), c(3, 0)))
  # 1 where a value was observed
  mask <- torch::torch_tensor(rbind(c(1, 1), c(1, 0)))
  # Predictions are 0, so squared errors are 1, 4 and 9 where observed
  predicted <- torch::torch_zeros(2, 2)
  # Loss on observed values
  loss <- masked_mse(predicted, observed, mask)$item()
  # Attribute 1: (1 + 9) / 2 = 5; attribute 2: 4 / 1 = 4; mean 4.5
  expect_equal(loss, 4.5)

  # A different prediction for the missing value
  predicted_other <- torch::torch_tensor(rbind(c(0, 0), c(0, 100)))
  # The loss does not change
  expect_equal(masked_mse(predicted_other, observed, mask)$item(), 4.5)

  # The same visits as one sequence with a padded third step
  observed_sequence <- torch::torch_tensor(array(
    c(1, 3, 0, 2, 0, 0), dim = c(1, 3, 2)
  ))
  # Padding and the missing value have mask 0
  mask_sequence <- torch::torch_tensor(array(
    c(1, 1, 0, 1, 0, 0), dim = c(1, 3, 2)
  ))
  # Loss of the padded sequence with predictions 0
  loss_sequence <- masked_mse(torch::torch_zeros(1, 3, 2), observed_sequence,
                              mask_sequence)$item()
  # Padding does not change the loss
  expect_equal(loss_sequence, 4.5)
})
