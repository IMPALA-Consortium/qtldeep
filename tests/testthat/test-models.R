test_that("feed-forward autoencoder fits and reconstructs", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  set.seed(1)
  x <- matrix(rnorm(200), nrow = 100)
  fit <- ae_fit(x, latent_dim = 3L, hidden = c(16L, 8L), epochs = 3L,
                batch_size = 25L, verbose = FALSE)
  expect_s3_class(fit, "qtldeep_ae")
  rec <- reconstruct(fit, x)
  expect_equal(dim(rec), dim(x))
  expect_true(all(is.finite(rec)))
})

test_that("LSTM autoencoder fits and reconstructs per-subject sequences", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  set.seed(1)
  seqs <- lapply(1:12, function(i) matrix(rnorm(10), ncol = 2))
  fit <- lstm_ae_fit(seqs, latent_dim = 4L, hidden_dim = 8L, epochs = 3L,
                     batch_size = 4L, verbose = FALSE)
  expect_s3_class(fit, "qtldeep_lstm_ae")
  rec <- reconstruct(fit, seqs)
  expect_equal(length(rec), 12L)
  expect_equal(dim(rec[[1]]), c(5L, 2L))
  expect_true(all(is.finite(rec[[7]])))
})

test_that("LSTM autoencoder supports the dual-headed variant", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  set.seed(1)
  seqs <- lapply(1:10, function(i) matrix(rnorm(6), ncol = 2))
  fit <- lstm_ae_fit(seqs, latent_dim = 4L, hidden_dim = 8L, epochs = 2L,
                     aux_outcome = rnorm(10), batch_size = 5L,
                     verbose = FALSE)
  expect_s3_class(fit, "qtldeep_lstm_ae")
})

test_that("mixed per-variable losses run", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  set.seed(1)
  x <- cbind(matrix(rnorm(200), nrow = 100),
             rbinom(100, 1, 0.5))
  colnames(x) <- c("c1", "c2", "b1")
  fit <- ae_fit(x, latent_dim = 2L, hidden = 8L, epochs = 2L,
                loss = c(c1 = "mse", c2 = "mse", b1 = "bce"),
                verbose = FALSE)
  rec <- reconstruct(fit, x)
  expect_equal(dim(rec), dim(x))
})
