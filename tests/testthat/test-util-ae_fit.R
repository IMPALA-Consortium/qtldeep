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
