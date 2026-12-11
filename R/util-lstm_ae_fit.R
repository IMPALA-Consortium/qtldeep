lstm_ae_net <- torch::nn_module(
  classname = "qtldeep_lstm_ae_net",
  initialize = function(input_dim, p, hidden_dim, latent_dim, n_layers,
                        dropout) {
    rnn_dropout <- if (n_layers > 1L) dropout else 0
    self$encoder <- torch::nn_lstm(input_size = input_dim,
                                   hidden_size = hidden_dim,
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

#' Fit an LSTM autoencoder for sequential visit data (Section 2.2.2)
#'
#' Trains a sequence-to-sequence LSTM autoencoder on per-participant visit
#' sequences. The input of a visit is its values, which of them were observed
#' and its two time inputs; the encoder compresses a participant's visits
#' into a latent vector (the transformed final hidden state), and the decoder
#' unrolls from this code to reconstruct the values, optionally in reverse
#' order. The loss is computed on observed values only, see [masked_loss()].
#' An optional auxiliary head can simultaneously
#' predict an outcome (e.g. a QTL metric) from the latent code.
#'
#' @param prepared Prepared data from [prep_apply()]; uses `x`, `mask`,
#'   `time`, `types` and `columns`.
#' @param attributes Attribute names; those of `prepared` if `NULL`.
#' @param latent_dim Size of the latent code `z`.
#' @param hidden_dim Width of the LSTM hidden state.
#' @param n_layers Number of stacked LSTM layers.
#' @param epochs,lr,dropout,batch_size Training hyper-parameters; `epochs`
#'   is the upper limit with early stopping.
#' @param weight_decay,holdout,patience,tolerance See [ae_fit()].
#' @inheritParams ae_fit
#' @param reverse Reconstruct the sequence in reverse order (composite task).
#' @param aux_outcome Optional numeric vector with one auxiliary outcome per
#'   participant; enables the dual-headed decoder variant.
#' @param aux_weight Weight of the auxiliary prediction loss.
#' @param device Torch device, e.g. `"cpu"` or `"cuda"`.
#' @param seed Optional random seed.
#' @param verbose Print training progress.
#'
#' @return An object of class `qtldeep_lstm_ae` containing the trained network
#'   and training configuration; `training` as in [ae_fit()].
#' @keywords internal
lstm_ae_fit <- function(prepared,
                        attributes = NULL,
                        latent_dim = 16L,
                        hidden_dim = 32L,
                        n_layers = 1L,
                        epochs = 50L,
                        lr = 1e-3,
                        dropout = 0.2,
                        batch_size = 16L,
                        weight_decay = 0,
                        holdout = NULL,
                        patience = 10L,
                        tolerance = 0,
                        loss = NULL,
                        huber_delta = 1,
                        reverse = TRUE,
                        aux_outcome = NULL,
                        aux_weight = 0.5,
                        device = "cpu",
                        seed = NULL,
                        verbose = TRUE) {
  check_torch_backend()
  p <- dim(prepared$x)[3L]
  attributes <- attributes %||% names(prepared$types)
  loss_map <- build_loss_map(loss, attributes, huber_delta, prepared$types)
  column_attribute <- match(unname(prepared$columns), attributes)
  if (!is.null(seed)) {
    set.seed(seed)
    torch::torch_manual_seed(seed)
  }

  input <- lstm_input(prepared, device)
  net <- lstm_ae_net(input$size(3L), p, as.integer(hidden_dim),
                     as.integer(latent_dim), as.integer(n_layers), dropout)
  net$to(device = device)
  opt <- training_optimizer(net$parameters, lr, weight_decay)

  xt <- torch::torch_tensor(prepared$x, dtype = torch::torch_float(),
                            device = device)
  mt <- torch::torch_tensor(prepared$mask, dtype = torch::torch_float(),
                            device = device)
  aux_t <- if (!is.null(aux_outcome)) {
    torch::torch_tensor(as.numeric(aux_outcome), dtype = torch::torch_float(),
                        device = device)
  }
  held_out <- if (is.null(holdout)) logical(dim(prepared$x)[1L]) else holdout
  train_units <- which(!held_out)
  validation_units <- which(held_out)
  n <- length(train_units)
  history <- numeric(0)
  validation_history <- numeric(0)
  candidates <- list()
  batch_loss <- function(idx) {
    xb <- xt[idx, , , drop = FALSE]
    mb <- mt[idx, , , drop = FALSE]
    # Values and their mask are flipped together, so the mask still marks
    # the observed values of the reversed target.
    target <- if (reverse) torch::torch_flip(xb, dims = 2L) else xb
    mtarget <- if (reverse) torch::torch_flip(mb, dims = 2L) else mb
    out <- net(input[idx, , , drop = FALSE])
    l <- masked_loss(out$recon, target, mtarget, loss_map, huber_delta,
                     column_attribute)
    if (!is.null(aux_t)) {
      l <- l + aux_weight * torch::nnf_mse_loss(out$aux, aux_t[idx])
    }
    l
  }

  for (epoch in seq_len(epochs)) {
    net$train()
    perm <- train_units[sample(n)]
    epoch_loss <- 0
    n_batches <- ceiling(n / batch_size)
    for (b in seq_len(n_batches)) {
      idx <- perm[((b - 1L) * batch_size + 1L):min(b * batch_size, n)]
      opt$zero_grad()
      l <- batch_loss(idx)
      l$backward()
      opt$step()
      epoch_loss <- epoch_loss + l$item()
    }
    history[epoch] <- epoch_loss / n_batches
    if (verbose && (epoch == 1L || epoch %% max(1L, epochs %/% 10L) == 0L)) {
      message(sprintf("epoch %d/%d - loss %.4f", epoch, epochs,
                      history[epoch]))
    }
    if (length(validation_units) > 0L) {
      net$eval()
      torch::with_no_grad({
        validation_history[epoch] <- batch_loss(validation_units)$item()
      })
      candidates <- keep_near_best(candidates, net, validation_history,
                                   tolerance)
      if (!is.null(early_stop_epoch(validation_history, patience,
                                    tolerance))) break
    }
  }
  training <- training_record(history, validation_history, tolerance)
  if (length(candidates) > 0L) {
    net$load_state_dict(candidates[[as.character(training$best_epoch)]])
  }

  validate_qtldeep_lstm_ae(new_qtldeep_lstm_ae(
    list(model = net, p = p, attributes = attributes,
         columns = names(prepared$columns),
         latent_dim = latent_dim, hidden_dim = hidden_dim,
         n_layers = n_layers, reverse = reverse, loss_map = loss_map,
         huber_delta = huber_delta, history = history, training = training,
         device = device, max_len = dim(prepared$x)[2L])
  ))
}

#' Network input of the LSTM autoencoder
#'
#' @param prepared Prepared data from [prep_apply()].
#' @param device Torch device.
#' @return An (N, T, 2 columns + 2) tensor: values, observed indicators and
#'   the two time inputs.
#' @keywords internal
lstm_input <- function(prepared, device) {
  as_tensor <- function(a) {
    torch::torch_tensor(a, dtype = torch::torch_float(), device = device)
  }
  torch::torch_cat(list(as_tensor(prepared$x), as_tensor(prepared$mask),
                        as_tensor(prepared$time)), dim = 3L)
}

#' @export
reconstruct.qtldeep_lstm_ae <- function(object, prepared, ...) {
  object$model$eval()
  torch::with_no_grad({
    out <- object$model(lstm_input(prepared, object$device))
  })
  recon <- out$recon$cpu()
  # Undo the reverse-order training target so row t aligns with visit t.
  if (object$reverse) recon <- torch::torch_flip(recon, dims = 2L)
  recon <- as.array(recon)
  lengths <- prepared$lengths
  result <- vector("list", length(lengths))
  for (i in seq_along(lengths)) {
    len <- lengths[i]
    m <- recon[i, seq_len(len), , drop = FALSE]
    # drop = FALSE keeps 3 dims for len == 1; restore the matrix shape.
    dim(m) <- c(len, object$p)
    colnames(m) <- object$columns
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
