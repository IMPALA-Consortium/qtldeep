lstm_ae_net <- torch::nn_module(
  classname = "qtldeep_lstm_ae_net",
  initialize = function(p, hidden_dim, latent_dim, n_layers, dropout) {
    rnn_dropout <- if (n_layers > 1L) dropout else 0
    self$encoder <- torch::nn_lstm(input_size = p, hidden_size = hidden_dim,
                                   num_layers = n_layers, batch_first = TRUE,
                                   dropout = rnn_dropout)
    self$to_latent <- torch::nn_linear(hidden_dim, latent_dim)
    self$from_latent <- torch::nn_linear(latent_dim, hidden_dim)
    self$decoder <- torch::nn_lstm(input_size = hidden_dim,
                                   hidden_size = hidden_dim,
                                   num_layers = n_layers, batch_first = TRUE,
                                   dropout = rnn_dropout)
    self$output <- torch::nn_linear(hidden_dim, p)
    self$aux_head <- torch::nn_linear(latent_dim, 1L)
    self$n_layers <- n_layers
  },
  forward = function(x, target_len = NULL) {
    enc <- self$encoder(x)
    # R torch RNNs return list(output, hx); for LSTM hx is list(h_n, c_n),
    # for GRU/RNN a bare tensor. h_n is (n_layers, batch, hidden).
    hc <- enc[[2L]]
    h_n <- if (is.list(hc)) hc[[1L]] else hc
    # z summarizes the whole trajectory: final hidden state of the top layer.
    h_last <- h_n[self$n_layers, , ]
    z <- self$to_latent(h_last)
    t_len <- target_len %||% x$size(2L)
    # The decoder input is z repeated at every time step, so each
    # reconstructed visit is generated from the same global summary.
    d <- self$from_latent(z)$unsqueeze(2L)$`repeat`(c(1L, t_len, 1L))
    dec <- self$decoder(d)
    dec_out <- dec[[1L]]
    recon <- self$output(dec_out)
    aux <- self$aux_head(z)$squeeze(2L)
    list(recon = recon, z = z, aux = aux)
  }
)

#' Masked reconstruction loss for one group of attributes
#'
#' Elementwise losses are multiplied by the (N, T, 1) padding mask and
#' normalized by the number of real time points, so padded steps contribute
#' no gradient whatever the mix of sequence lengths in a batch.
#'
#' @param yhat,y Predicted and observed (N, T, p) tensors.
#' @param mask Padding mask tensor (N, T, 1).
#' @param type Loss type.
#' @param nb_theta Negative-binomial size parameter.
#' @return A scalar loss tensor.
#' @keywords internal
masked_group_loss <- function(yhat, y, mask, type, nb_theta) {
  switch(type,
    mse = {
      se <- (yhat - y)^2 * mask
      se$sum() / (mask$sum() * y$size(3L))
    },
    bce = {
      l <- torch::nnf_binary_cross_entropy_with_logits(yhat, y,
                                                       reduction = "none")
      (l * mask)$sum() / (mask$sum() * y$size(3L))
    },
    poisson = {
      l <- torch::nnf_poisson_nll_loss(yhat, y, log_input = TRUE,
                                       reduction = "none")
      (l * mask)$sum() / (mask$sum() * y$size(3L))
    },
    negbin = {
      mu <- torch::nnf_softplus(yhat) + 1e-6
      r <- nb_theta
      nll <- -(torch::torch_lgamma(y + r) - lgamma(r) -
                 torch::torch_lgamma(y + 1) +
                 r * torch::torch_log(r / (r + mu)) +
                 y * torch::torch_log(mu / (r + mu)))
      (nll * mask)$sum() / (mask$sum() * y$size(3L))
    }
  )
}

#' Fit an LSTM autoencoder for sequential visit data (Section 2.2.2)
#'
#' Trains a sequence-to-sequence LSTM autoencoder on per-subject visit
#' sequences. The encoder compresses a patient's chronological visit vectors
#' into a latent vector (the transformed final hidden state); the decoder
#' unrolls from this code to reconstruct the visit sequence, optionally in
#' reverse order, capturing cross-variable correlations and temporal patterns
#' such as trends and abrupt shifts. An optional auxiliary head can
#' simultaneously predict an outcome (e.g. a QTL metric) from the latent code.
#'
#' @param seqs A `qtldeep_seqs` object from [prep_sequences()], or a list of
#'   per-subject numeric matrices (visits x attributes).
#' @param latent_dim Size of the latent code `z`.
#' @param hidden_dim Width of the LSTM hidden state.
#' @param n_layers Number of stacked LSTM layers.
#' @param epochs,lr,dropout,batch_size Training hyper-parameters.
#' @param loss Either a single loss type applied to all attributes, or a named
#'   character vector mapping attribute names to `"mse"`, `"bce"`,
#'   `"poisson"` or `"negbin"`.
#' @param reverse Reconstruct the sequence in reverse order (composite task).
#' @param aux_outcome Optional numeric vector with one auxiliary outcome per
#'   subject; enables the dual-headed decoder variant.
#' @param aux_weight Weight of the auxiliary prediction loss.
#' @param nb_theta Dispersion (size) parameter of the negative-binomial loss.
#' @param device Torch device, e.g. `"cpu"` or `"cuda"`.
#' @param seed Optional random seed.
#' @param verbose Print training progress.
#'
#' @return An object of class `qtldeep_lstm_ae` containing the trained network
#'   and training configuration.
#' @keywords internal
lstm_ae_fit <- function(seqs,
                        latent_dim = 16L,
                        hidden_dim = 32L,
                        n_layers = 1L,
                        epochs = 50L,
                        lr = 1e-3,
                        dropout = 0.2,
                        batch_size = 16L,
                        loss = "mse",
                        reverse = TRUE,
                        aux_outcome = NULL,
                        aux_weight = 0.5,
                        nb_theta = 10,
                        device = "cpu",
                        seed = NULL,
                        verbose = TRUE) {
  check_torch_backend()
  if (inherits(seqs, "qtldeep_seqs")) {
    arr <- seqs$array
    mask <- seqs$mask
    attributes <- seqs$attributes
  } else if (is.list(seqs)) {
    padded <- pad_list(seqs)
    arr <- padded$array
    mask <- padded$mask
    attributes <- colnames(seqs[[1L]])
    if (is.null(attributes)) attributes <- paste0("x", seq_len(dim(arr)[3L]))
  } else {
    stop("`seqs` must be a qtldeep_seqs object or a list of matrices.")
  }
  p <- dim(arr)[3L]
  loss_map <- build_loss_map(loss, attributes)
  groups <- split(seq_len(p), loss_map)
  if (!is.null(seed)) {
    set.seed(seed)
    torch::torch_manual_seed(seed)
  }

  net <- lstm_ae_net(p, as.integer(hidden_dim), as.integer(latent_dim),
                     as.integer(n_layers), dropout)
  net$to(device = device)
  opt <- torch::optim_adam(net$parameters, lr = lr)

  xt <- torch::torch_tensor(arr, dtype = torch::torch_float(), device = device)
  mt <- torch::torch_tensor(mask, dtype = torch::torch_float(),
                            device = device)$unsqueeze(3L)
  aux_t <- if (!is.null(aux_outcome)) {
    torch::torch_tensor(as.numeric(aux_outcome), dtype = torch::torch_float(),
                        device = device)
  }
  n <- dim(arr)[1L]
  history <- numeric(epochs)

  for (epoch in seq_len(epochs)) {
    net$train()
    perm <- sample(n)
    epoch_loss <- 0
    n_batches <- ceiling(n / batch_size)
    for (b in seq_len(n_batches)) {
      idx <- perm[((b - 1L) * batch_size + 1L):min(b * batch_size, n)]
      xb <- xt[idx, , ]
      mb <- mt[idx, , ]
      # Reverse-order reconstruction: flipping both the batch and its mask
      # along time keeps real visits aligned (padding stays at the tail of
      # the flipped tensor), so the same masked loss applies unchanged.
      target <- if (reverse) torch::torch_flip(xb, dims = 2L) else xb
      mtarget <- if (reverse) torch::torch_flip(mb, dims = 2L) else mb
      opt$zero_grad()
      out <- net(xb)
      l <- 0
      for (g in names(groups)) {
        l <- l + masked_group_loss(out$recon[, , groups[[g]]],
                                   target[, , groups[[g]]],
                                   mtarget, g, nb_theta)
      }
      if (!is.null(aux_t)) {
        l <- l + aux_weight *
          torch::nnf_mse_loss(out$aux, aux_t[idx])
      }
      l$backward()
      opt$step()
      epoch_loss <- epoch_loss + l$item()
    }
    history[epoch] <- epoch_loss / n_batches
    if (verbose && (epoch == 1L || epoch %% max(1L, epochs %/% 10L) == 0L)) {
      message(sprintf("epoch %d/%d - loss %.4f", epoch, epochs,
                      history[epoch]))
    }
  }

  validate_qtldeep_lstm_ae(new_qtldeep_lstm_ae(
    list(model = net, p = p, attributes = attributes,
         latent_dim = latent_dim, hidden_dim = hidden_dim,
         n_layers = n_layers, reverse = reverse, loss_map = loss_map,
         nb_theta = nb_theta, history = history, device = device,
         max_len = dim(arr)[2L],
         center = if (inherits(seqs, "qtldeep_seqs")) seqs$center,
         scale = if (inherits(seqs, "qtldeep_seqs")) seqs$scale)
  ))
}

#' @export
reconstruct.qtldeep_lstm_ae <- function(object, newdata, ...) {
  if (inherits(newdata, "qtldeep_seqs")) {
    arr <- newdata$array
    lengths <- newdata$lengths
  } else if (is.list(newdata)) {
    if (!is.null(object$center) && !is.null(object$scale)) {
      newdata <- lapply(newdata, function(m) {
        sweep(sweep(as.matrix(m), 2L, object$center, `-`), 2L,
              object$scale, `/`)
      })
    }
    padded <- pad_list(newdata, max_len = object$max_len)
    arr <- padded$array
    lengths <- padded$lengths
  } else {
    stop("`newdata` must be a qtldeep_seqs object or a list of matrices.")
  }
  object$model$eval()
  xt <- torch::torch_tensor(arr, dtype = torch::torch_float(),
                            device = object$device)
  torch::with_no_grad({
    out <- object$model(xt)
  })
  recon <- out$recon$cpu()
  # Undo the reverse-order training target so row t aligns with visit t.
  if (object$reverse) recon <- torch::torch_flip(recon, dims = 2L)
  recon <- as.array(recon)
  n <- dim(recon)[1L]
  result <- vector("list", n)
  for (i in seq_len(n)) {
    len <- lengths[i]
    m <- recon[i, seq_len(len), , drop = FALSE]
    # drop = FALSE keeps 3 dims for len == 1; restore the matrix shape.
    dim(m) <- c(len, object$p)
    colnames(m) <- object$attributes
    result[[i]] <- m
  }
  result
}

#' @rdname qtldeep-classes
new_qtldeep_lstm_ae <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "qtldeep_lstm_ae")
}

#' @rdname qtldeep-classes
validate_qtldeep_lstm_ae <- function(x) {
  check_fields(x, c("model", "p", "attributes", "device", "max_len",
                    "reverse"), "qtldeep_lstm_ae")
  x
}
