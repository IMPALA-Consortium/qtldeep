test_that("LSTM autoencoder fits and reconstructs padded sequences", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  set.seed(1)
  x <- array(rnorm(12 * 5 * 2), dim = c(12, 5, 2))
  lengths <- rep(c(5L, 3L), 6)
  fit <- lstm_ae_fit(x, lengths, latent_dim = 4L, hidden_dim = 8L,
                     epochs = 3L, batch_size = 4L, verbose = FALSE)
  expect_s3_class(fit, "qtldeep_lstm_ae")
  expect_equal(fit$attributes, c("x1", "x2"))
  rec <- reconstruct(fit, x, lengths = lengths)
  expect_equal(length(rec), 12L)
  expect_equal(dim(rec[[1]]), c(5L, 2L))
  expect_equal(dim(rec[[2]]), c(3L, 2L))
  expect_true(all(is.finite(rec[[7]])))
  expect_equal(length(reconstruct(fit, x)), 12L)
})

test_that("LSTM autoencoder supports the dual-headed variant", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  set.seed(1)
  x <- array(rnorm(10 * 3 * 2), dim = c(10, 3, 2))
  fit <- lstm_ae_fit(x, latent_dim = 4L, hidden_dim = 8L, epochs = 2L,
                     aux_outcome = rnorm(10), batch_size = 5L,
                     verbose = FALSE)
  expect_s3_class(fit, "qtldeep_lstm_ae")
})
