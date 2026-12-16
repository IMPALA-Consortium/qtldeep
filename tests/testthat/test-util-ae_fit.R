test_that("feed-forward autoencoder fits and reconstructs", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  simulated <- make_scoring_data()
  data <- simulated$data
  keys <- c(site_id = "site_id", subject_id = "subject_id", visit = "visit")
  prepared <- prep_apply(prep_fit(data, keys, "day", c("lab", "ae")), data)
  m <- ae_fit(prepared, latent_dim = 3L, hidden = c(16L, 8L), epochs = 3L,
              batch_size = 25L, seed = 1, verbose = FALSE)
  expect_s3_class(m, "qtldeep_ae")
  expect_equal(m$attributes, c("lab", "ae"))
  rec <- reconstruct(m, prepared)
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
  # Both attributes use squared error
  squared_error <- c("mse", "mse")
  # Loss on observed values
  loss <- masked_loss(predicted, observed, mask, squared_error)$item()
  # Attribute 1: (1 + 9) / 2 = 5; attribute 2: 4 / 1 = 4; mean 4.5
  expect_equal(loss, 4.5)

  # A different prediction for the missing value
  predicted_other <- torch::torch_tensor(rbind(c(0, 0), c(0, 100)))
  # The loss does not change
  expect_equal(
    masked_loss(predicted_other, observed, mask, squared_error)$item(), 4.5
  )

  # The same visits as one sequence with a padded third step
  observed_sequence <- torch::torch_tensor(array(
    c(1, 3, 0, 2, 0, 0), dim = c(1, 3, 2)
  ))
  # Padding and the missing value have mask 0
  mask_sequence <- torch::torch_tensor(array(
    c(1, 1, 0, 1, 0, 0), dim = c(1, 3, 2)
  ))
  # Loss of the padded sequence with predictions 0
  loss_sequence <- masked_loss(torch::torch_zeros(1, 3, 2), observed_sequence,
                               mask_sequence, squared_error)$item()
  # Padding does not change the loss
  expect_equal(loss_sequence, 4.5)
})

test_that("the Huber loss ignores missing values and checks its settings", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  observed <- torch::torch_tensor(rbind(c(1, 2), c(3, 0)))
  mask <- torch::torch_tensor(rbind(c(1, 1), c(1, 0)))
  predicted_other <- torch::torch_tensor(rbind(c(0, 0), c(0, 100)))
  # Huber losses 1, 3 and 5: attribute 1 (1 + 5) / 2, attribute 2 3 / 1
  loss <- masked_loss(predicted_other, observed, mask, c("huber", "huber"))
  expect_equal(loss$item(), 3)
  expect_equal(build_loss_map("mse", c("a", "b"), 1), c(a = "mse", b = "mse"))
  expect_error(build_loss_map("zip", "a", 1), "Unsupported losses")
  expect_error(build_loss_map(c("mse", "huber"), c("a", "b"), 1),
               "one loss or a vector named")
  expect_error(build_loss_map(c(z = "mse"), "a", 1),
               "unknown attributes: z")
  expect_error(build_loss_map("huber", "a", 0), "single positive number")
})

test_that("the Huber loss equals squared error for small errors and grows linearly for large ones (#15, #19)", {
  # Strategy: one attribute with errors 0.5 and 3 and threshold 1. Below the
  # threshold, Huber equals the squared error (0.25); above it, it grows
  # linearly: 2 * 1 * 3 - 1 = 5 instead of 9.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Observed value 0, observed
  observed <- torch::torch_zeros(1, 1)
  mask <- torch::torch_ones(1, 1)
  # A small error of 0.5
  small_error <- torch::torch_tensor(matrix(0.5))
  # A large error of 3
  large_error <- torch::torch_tensor(matrix(3))

  # Small error: Huber equals squared error
  expect_equal(masked_loss(small_error, observed, mask, "huber")$item(), 0.25)
  expect_equal(masked_loss(small_error, observed, mask, "mse")$item(), 0.25)
  # Large error: Huber 5, squared error 9
  expect_equal(masked_loss(large_error, observed, mask, "huber")$item(), 5)
  expect_equal(masked_loss(large_error, observed, mask, "mse")$item(), 9)
})

test_that("an outlier pulls less on the Huber loss than on squared error (#15)", {
  # Strategy: the pull of an error on the model is the gradient of the loss.
  # For an error of 10 with threshold 1, squared error pulls with 2 * 10 =
  # 20, the Huber loss only with 2 * 1 = 2, the same as for any error above
  # the threshold.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Observed value 0, observed
  observed <- torch::torch_zeros(1, 1)
  mask <- torch::torch_ones(1, 1)
  # Gradient of a loss for a prediction 10 away from the observation
  pull <- function(loss) {
    prediction <- torch::torch_tensor(matrix(10), requires_grad = TRUE)
    masked_loss(prediction, observed, mask, loss)$backward()
    prediction$grad$item()
  }
  # Squared error pulls with 20
  expect_equal(pull("mse"), 20)
  # Huber pulls with 2
  expect_equal(pull("huber"), 2)
})

test_that("binary and nominal attributes are trained with cross-entropy (#18, #19)", {
  # Strategy: one visit with a binary and a three-level nominal attribute
  # and all model outputs 0, i.e. probability 1/2 for the binary and 1/3
  # per level. Their cross-entropies are log(2) and log(3); the nominal
  # attribute counts once, so the loss is the mean of the two.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Losses of a binary and a nominal attribute
  loss_map <- build_loss_map("huber", c("dose_reduced", "status"), 1,
                             types = c(dose_reduced = "binary",
                                       status = "nominal"))
  # Binary cross-entropy and multi-level cross-entropy
  expect_equal(loss_map, c(dose_reduced = "bce", status = "cross_entropy"))
  # Columns: dose_reduced, then status ok, late and missed
  column_attribute <- c(1L, 2L, 2L, 2L)
  # Dose reduced (1) and status late (0, 1, 0)
  observed <- torch::torch_tensor(matrix(c(1, 0, 1, 0), nrow = 1))
  # All values observed
  mask <- torch::torch_ones(1, 4)
  # All model outputs 0
  outputs <- torch::torch_zeros(1, 4)
  # Loss of the visit
  loss <- masked_loss(outputs, observed, mask, loss_map,
                      column_attribute = column_attribute)$item()
  # Mean of log(2) and log(3)
  expect_equal(loss, (log(2) + log(3)) / 2, tolerance = 1e-6)
})

test_that("the Poisson loss trains log expected counts (#19)", {
  # Strategy: the model output for a count is the log expected count. For
  # 2 observed events, the Poisson loss exp(output) - 2 * output is
  # smallest where the output is log(2), i.e. where the expected count
  # equals the observation; there it is 2 - 2 * log(2).
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Two events observed
  observed <- torch::torch_tensor(matrix(2))
  mask <- torch::torch_ones(1, 1)
  # Model output log(2), i.e. an expected count of 2
  output <- torch::torch_tensor(matrix(log(2)), requires_grad = TRUE)
  # Poisson loss
  loss <- masked_loss(output, observed, mask, "poisson")
  # exp(log(2)) - 2 * log(2)
  expect_equal(loss$item(), 2 - 2 * log(2), tolerance = 1e-6)
  # Gradient of the loss at this output
  loss$backward()
  # The loss is smallest here: its gradient is 0
  expect_equal(output$grad$item(), 0, tolerance = 1e-6)
})

test_that("losses of categorical attributes cannot be overridden", {
  expect_error(build_loss_map(c(status = "mse"), c("lab", "status"), 1,
                              types = c(lab = "continuous",
                                        status = "nominal")),
               "do not suit their attribute: status")
})
