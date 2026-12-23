lstm_ae_net <- torch::nn_module(
  classname = "qtldeep_lstm_ae_net",
  initialize = function(input_dim, p, hidden_dim, latent_dim, n_layers,
                        dropout, n_covariates = 0L, bidirectional = FALSE,
                        visit_inputs = FALSE, reverse = FALSE) {
    rnn_dropout <- if (n_layers > 1L) dropout else 0
    self$encoder <- torch::nn_lstm(input_size = input_dim,
                                   hidden_size = hidden_dim,
                                   num_layers = n_layers, batch_first = TRUE,
                                   dropout = rnn_dropout,
                                   bidirectional = bidirectional)
    n_directions <- if (bidirectional) 2L else 1L
    self$to_latent <- torch::nn_linear(n_directions * hidden_dim, latent_dim)
    self$from_latent <- torch::nn_linear(latent_dim, hidden_dim)
    # Covariates enter the decoder only, at every visit (ADR-0021).
    self$decoder <- torch::nn_lstm(input_size = hidden_dim + n_covariates +
                                     if (visit_inputs) input_dim else 0L,
                                   hidden_size = hidden_dim,
                                   num_layers = n_layers, batch_first = TRUE,
                                   dropout = rnn_dropout)
    self$output <- torch::nn_linear(hidden_dim, p)
    self$aux_head <- torch::nn_linear(latent_dim, 1L)
    self$n_layers <- n_layers
    self$bidirectional <- bidirectional
    self$input_dim <- input_dim
    self$n_covariates <- n_covariates
    self$visit_inputs <- visit_inputs
    self$reverse <- reverse
  },
  forward = function(x, target_len = NULL) {
    covariates <- NULL
    if (self$n_covariates > 0L) {
      covariates <- x[, 1:1, (self$input_dim + 1L):(self$input_dim +
                                                      self$n_covariates),
                      drop = FALSE]
      x <- x[, , 1:self$input_dim, drop = FALSE]
    }
    enc <- self$encoder(x)
    # R torch RNNs return list(output, hx); for LSTM hx is list(h_n, c_n),
    # for GRU/RNN a bare tensor. h_n is (n_layers, batch, hidden).
    hc <- enc[[2L]]
    h_n <- if (is.list(hc)) hc[[1L]] else hc
    # z summarizes the whole trajectory: final hidden state of the top layer.
    # Bidirectional h_n holds forward and backward states per layer, in turn.
    h_last <- if (self$bidirectional) {
      torch::torch_cat(list(h_n[2L * self$n_layers - 1L, , ],
                            h_n[2L * self$n_layers, , ]), dim = 2L)
    } else {
      h_n[self$n_layers, , ]
    }
    z <- self$to_latent(h_last)
    t_len <- target_len %||% x$size(2L)
    # The decoder input is z repeated at every time step, so each
    # reconstructed visit is generated from the same global summary.
    d <- self$from_latent(z)$unsqueeze(2L)$`repeat`(c(1L, t_len, 1L))
    if (!is.null(covariates)) {
      d <- torch::torch_cat(
        list(d, covariates$`repeat`(c(1L, t_len, 1L))), dim = 3L
      )
    }
    # With masking, each step also sees its visit's masked input (ADR-0022).
    if (self$visit_inputs) {
      visits <- if (self$reverse) torch::torch_flip(x, dims = 2L) else x
      d <- torch::torch_cat(list(d, visits), dim = 3L)
    }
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
#' @param reverse Order in which the decoder reconstructs the visits: `TRUE`
#'   from last to first (composite task). Independent of `bidirectional`.
#' @param bidirectional How the encoder reads the visits: `TRUE` reads them
#'   forwards and backwards and computes the latent code from the final
#'   states of both directions. Independent of `reverse`.
#' @param aux_outcome Optional numeric vector with one auxiliary outcome per
#'   participant; enables the dual-headed decoder variant.
#' @param aux_weight Weight of the auxiliary prediction loss.
#' @param device Torch device, e.g. `"cpu"` or `"cuda"`.
#' @param masking Masking mode: `"none"`, `"attribute"` or `"value"`,
#'   see [random_mask()] and [prediction_masks()].
#' @param mask_rate Share of masked units in training.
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
                        bidirectional = FALSE,
                        masking = "none",
                        mask_rate = 0.2,
                        seed = NULL,
                        verbose = TRUE) {
  check_torch_backend()
  if (!is.null(seed)) {
    set.seed(seed)
    torch::torch_manual_seed(seed)
  }
  trainer <- lstm_ae_trainer(prepared, attributes, latent_dim, hidden_dim,
                             n_layers, lr, dropout, batch_size, weight_decay,
                             loss, huber_delta, reverse, aux_outcome,
                             aux_weight, device, bidirectional, masking,
                             mask_rate)
  training <- train_with_early_stopping(trainer, holdout, epochs, patience,
                                        tolerance, verbose)
  trainer$finish(training)
}

#' Trainer of an LSTM autoencoder
#'
#' @inheritParams lstm_ae_fit
#' @return A list as from [ae_trainer()]; `participant_loss()` covers the
#'   reconstruction only, `loss()` also the auxiliary outcome.
#' @keywords internal
lstm_ae_trainer <- function(prepared, attributes, latent_dim, hidden_dim,
                            n_layers, lr, dropout, batch_size, weight_decay,
                            loss, huber_delta, reverse, aux_outcome,
                            aux_weight, device, bidirectional = FALSE,
                            masking = "none", mask_rate = 0.2) {
  p <- dim(prepared$x)[3L]
  attributes <- attributes %||% names(prepared$types)
  check_masked_attributes(masking, attributes)
  loss_map <- build_loss_map(loss, attributes, huber_delta, prepared$types)
  column_attribute <- match(unname(prepared$columns), attributes)
  input <- lstm_input(prepared, device)
  n_covariates <- ncol(prepared$covariates)
  net <- lstm_ae_net(input$size(3L) - n_covariates, p, as.integer(hidden_dim),
                     as.integer(latent_dim), as.integer(n_layers), dropout,
                     n_covariates, bidirectional, masking != "none", reverse)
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
  n_attributes <- length(attributes)
  n_visits <- dim(prepared$x)[2L]
  fill <- torch::torch_tensor(prepared$fill, dtype = torch::torch_float(),
                              device = device)
  # Values and their mask are flipped together, so the mask still marks
  # the observed values of the reversed target.
  orient <- function(t) if (reverse) torch::torch_flip(t, dims = 2L) else t
  forward <- function(idx, train = FALSE) {
    xb <- xt[idx, , , drop = FALSE]
    mb <- mt[idx, , , drop = FALSE]
    xin <- input[idx, , , drop = FALSE]
    if (masking == "none") {
      out <- net(xin)
      recon <- out$recon
      aux <- out$aux
    } else if (train) {
      mask <- column_mask(random_mask(masking, mask_rate, length(idx),
                                      n_attributes, n_visits),
                          column_attribute, device)
      out <- net(mask_input(xin, mask, fill))
      recon <- out$recon
      aux <- out$aux
      mb <- mb * mask
    } else {
      masks <- prediction_masks(masking, mask_rate, length(idx),
                                n_attributes, n_visits)
      recon <- masked_output(function(x) net(x)$recon, xin, masks,
                             column_attribute, fill, reverse)
      aux <- if (!is.null(aux_t)) net(xin)$aux
    }
    list(recon = recon, aux = aux, target = orient(xb), mask = orient(mb))
  }
  batch_loss <- function(idx, train = FALSE) {
    f <- forward(idx, train)
    l <- masked_loss(f$recon, f$target, f$mask, loss_map, huber_delta,
                     column_attribute)
    if (!is.null(aux_t)) {
      l <- l + aux_weight * torch::nnf_mse_loss(f$aux, aux_t[idx])
    }
    l
  }

  list(
    n_units = dim(prepared$x)[1L],
    net = net,
    train_epoch = function(units) {
      n <- length(units)
      net$train()
      perm <- units[sample(n)]
      epoch_loss <- 0
      n_batches <- ceiling(n / batch_size)
      for (b in seq_len(n_batches)) {
        idx <- perm[((b - 1L) * batch_size + 1L):min(b * batch_size, n)]
        opt$zero_grad()
        l <- batch_loss(idx, train = TRUE)
        l$backward()
        opt$step()
        epoch_loss <- epoch_loss + l$item()
      }
      epoch_loss / n_batches
    },
    loss = function(units) {
      net$eval()
      torch::with_no_grad(batch_loss(sort(units))$item())
    },
    participant_loss = function(units) {
      net$eval()
      torch::with_no_grad({
        f <- forward(sort(units))
        participant_loss(f$recon, f$target, f$mask, loss_map,
                         huber_delta, column_attribute)
      })
    },
    finish = function(training) {
      validate_qtldeep_lstm_ae(new_qtldeep_lstm_ae(
        list(model = net, p = p, attributes = attributes,
             columns = names(prepared$columns),
             latent_dim = latent_dim, hidden_dim = hidden_dim,
             n_layers = n_layers, reverse = reverse,
             bidirectional = bidirectional, loss_map = loss_map,
             huber_delta = huber_delta, history = training$loss,
             training = training, device = device,
             max_len = dim(prepared$x)[2L], masking = masking,
             mask_rate = mask_rate, fill = prepared$fill,
             column_attribute = column_attribute)
      ))
    }
  )
}

#' Network input of the LSTM autoencoder
#'
#' @param prepared Prepared data from [prep_apply()].
#' @param device Torch device.
#' @return An (N, T, 2 columns + 2 + covariate columns) tensor: values,
#'   observed indicators, the two time inputs and the encoded covariates,
#'   repeated at every visit, which only the decoder receives.
#' @keywords internal
lstm_input <- function(prepared, device) {
  as_tensor <- function(a) {
    torch::torch_tensor(a, dtype = torch::torch_float(), device = device)
  }
  inputs <- list(as_tensor(prepared$x), as_tensor(prepared$mask),
                 as_tensor(prepared$time))
  if (ncol(prepared$covariates) > 0L) {
    n_visits <- dim(prepared$x)[2L]
    covariates <- array(rep(prepared$covariates, each = n_visits),
                        dim = c(n_visits, dim(prepared$covariates)))
    inputs <- c(inputs, list(as_tensor(aperm(covariates, c(2L, 1L, 3L)))))
  }
  torch::torch_cat(inputs, dim = 3L)
}

#' @export
reconstruct.qtldeep_lstm_ae <- function(object, prepared, ...) {
  object$model$eval()
  input <- lstm_input(prepared, object$device)
  masking <- object$masking %||% "none"
  torch::with_no_grad({
    recon <- if (masking == "none") {
      object$model(input)$recon
    } else {
      masks <- prediction_masks(masking, object$mask_rate, input$size(1L),
                                length(object$attributes), input$size(2L))
      fill <- torch::torch_tensor(object$fill, dtype = torch::torch_float(),
                                  device = object$device)
      masked_output(function(x) object$model(x)$recon, input, masks,
                    object$column_attribute, fill, object$reverse)
    }
  })
  recon <- recon$cpu()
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
