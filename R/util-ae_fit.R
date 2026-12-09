loss_valid <- c("huber", "mse")

#' Reconstruction loss per attribute
#'
#' @param loss `"huber"` (default) or `"mse"` for all attributes, or a
#'   named vector overriding the default for the named attributes.
#' @param attributes Attribute names.
#' @param huber_delta Huber threshold on the standardized scale.
#' @return Named character vector with the loss of every attribute.
#' @keywords internal
build_loss_map <- function(loss, attributes, huber_delta) {
  if (!is.numeric(huber_delta) || length(huber_delta) != 1L ||
      !(huber_delta > 0)) {
    stop("`huber_delta` must be a single positive number.", call. = FALSE)
  }
  out <- stats::setNames(rep("huber", length(attributes)), attributes)
  if (is.null(names(loss))) {
    if (length(loss) != 1L) {
      stop("`loss` must be one loss or a vector named by attribute.",
           call. = FALSE)
    }
    out[] <- loss
  } else {
    unknown <- setdiff(names(loss), attributes)
    if (length(unknown) > 0L) {
      stop("`loss` names unknown attributes: ",
           paste(unknown, collapse = ", "), call. = FALSE)
    }
    out[names(loss)] <- loss
  }
  unsupported <- setdiff(out, loss_valid)
  if (length(unsupported) > 0L) {
    stop("Unsupported losses: ", paste(unsupported, collapse = ", "),
         "; use \"huber\" or \"mse\".", call. = FALSE)
  }
  out
}

#' Reconstruction loss on observed values
#'
#' The elementwise loss of an attribute is the squared error or the Huber
#' loss scaled to equal the squared error below `huber_delta`:
#' `e^2` if `|e| <= delta`, else `2 * delta * |e| - delta^2`. Losses are
#' averaged over the observed cells of each attribute, then over the
#' attributes with at least one observed cell, so missing values and padding
#' contribute nothing and an often missing attribute keeps its weight. See
#' ADR-0012 and ADR-0014.
#'
#' @param yhat,y Predicted and observed tensors, (N, p) or (N, T, p).
#' @param mask Tensor of the same shape, 1 where `y` was observed.
#' @param loss_map Loss of every attribute, see [build_loss_map()].
#' @param huber_delta Huber threshold on the standardized scale.
#' @return A scalar loss tensor.
#' @keywords internal
masked_loss <- function(yhat, y, mask, loss_map, huber_delta = 1) {
  error <- yhat - y
  squared <- error^2
  absolute <- error$abs()
  huber <- torch::torch_where(absolute <= huber_delta, squared,
                              2 * huber_delta * absolute - huber_delta^2)
  is_huber <- torch::torch_tensor(loss_map == "huber",
                                  dtype = torch::torch_bool(),
                                  device = y$device)
  elementwise <- torch::torch_where(is_huber, huber, squared)
  dims <- seq_len(y$dim() - 1L)
  observed <- mask$sum(dim = dims)
  per_attribute <- (elementwise * mask)$sum(dim = dims) /
    observed$clamp(min = 1)
  has_observed <- (observed > 0)$to(dtype = per_attribute$dtype)
  (per_attribute * has_observed)$sum() / has_observed$sum()$clamp(min = 1)
}

ae_net <- torch::nn_module(
  classname = "qtldeep_ae_net",
  initialize = function(input_dim, p, latent_dim, hidden, dropout) {
    enc <- list()
    in_dim <- input_dim
    for (h in hidden) {
      enc <- c(enc, list(torch::nn_linear(in_dim, h), torch::nn_relu(),
                         torch::nn_dropout(dropout)))
      in_dim <- h
    }
    enc <- c(enc, list(torch::nn_linear(in_dim, latent_dim)))
    self$encoder <- do.call(torch::nn_sequential, enc)

    hidden_rev <- rev(hidden)
    dec <- if (length(hidden_rev) > 0L) {
      list(torch::nn_linear(latent_dim, hidden_rev[1L]))
    } else {
      list(torch::nn_linear(latent_dim, p))
    }
    if (length(hidden_rev) > 0L) {
      in_dim <- hidden_rev[1L]
      for (i in seq_along(hidden_rev)) {
        out_dim <- if (i < length(hidden_rev)) hidden_rev[i + 1L] else p
        dec <- c(dec, list(torch::nn_relu(), torch::nn_dropout(dropout),
                           torch::nn_linear(in_dim, out_dim)))
        in_dim <- out_dim
      }
    }
    self$decoder <- do.call(torch::nn_sequential, dec)
  },
  forward = function(x) {
    self$decoder(self$encoder(x))
  }
)

#' Fit a feed-forward autoencoder (Section 2.2.1)
#'
#' Trains an encoder-decoder network to compress each visit into a latent
#' code and reconstruct its attribute values. The input of a visit is its
#' values, which of them were observed and the days since the participant's
#' first visit. The loss is computed on observed values only, see
#' [masked_loss()], ADR-0012 and ADR-0014.
#'
#' @param prepared Prepared data from [prep_apply()]; uses `rows`,
#'   `rows_mask` and `rows_time`.
#' @param attributes Attribute names; `x1`, `x2`, ... if `NULL`.
#' @param latent_dim Size of the latent code `z`.
#' @param hidden Integer vector of hidden layer widths for the encoder; the
#'   decoder mirrors it.
#' @param epochs,lr,dropout,batch_size Training hyper-parameters.
#' @param loss `"huber"` (default) or `"mse"` for all attributes, or a
#'   vector named by attribute overriding the default, e.g.
#'   `c(lab = "mse")`.
#' @param huber_delta Huber threshold on the standardized scale (standard
#'   deviations); default 1.
#' @param device Torch device, e.g. `"cpu"` or `"cuda"`.
#' @param seed Optional random seed.
#' @param verbose Print training progress.
#'
#' @return An object of class `qtldeep_ae` containing the trained network and
#'   training configuration.
#' @keywords internal
ae_fit <- function(prepared,
                   attributes = NULL,
                   latent_dim = 8L,
                   hidden = c(64L, 32L),
                   epochs = 50L,
                   lr = 1e-3,
                   dropout = 0.2,
                   batch_size = 32L,
                   loss = "huber",
                   huber_delta = 1,
                   device = "cpu",
                   seed = NULL,
                   verbose = TRUE) {
  check_torch_backend()
  x <- prepared$rows
  p <- ncol(x)
  attributes <- attributes %||% paste0("x", seq_len(p))
  loss_map <- build_loss_map(loss, attributes, huber_delta)
  if (!is.null(seed)) {
    set.seed(seed)
    torch::torch_manual_seed(seed)
  }

  input <- ae_input(prepared, device)
  net <- ae_net(input$size(2L), p, as.integer(latent_dim),
                as.integer(hidden), dropout)
  net$to(device = device)
  opt <- torch::optim_adam(net$parameters, lr = lr)
  xt <- torch::torch_tensor(x, dtype = torch::torch_float(), device = device)
  mt <- torch::torch_tensor(prepared$rows_mask, dtype = torch::torch_float(),
                            device = device)
  n <- nrow(x)
  history <- numeric(epochs)

  # Manual minibatch loop (rather than a torch dataloader) keeps shuffling
  # on the R side, which is what makes runs reproducible from `seed`.
  for (epoch in seq_len(epochs)) {
    net$train()
    perm <- sample(n)
    epoch_loss <- 0
    n_batches <- ceiling(n / batch_size)
    for (b in seq_len(n_batches)) {
      idx <- perm[((b - 1L) * batch_size + 1L):min(b * batch_size, n)]
      opt$zero_grad()
      yhat <- net(input[idx, ])
      l <- masked_loss(yhat, xt[idx, ], mt[idx, ], loss_map, huber_delta)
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

  validate_qtldeep_ae(new_qtldeep_ae(
    list(model = net, p = p, attributes = attributes,
         latent_dim = latent_dim, hidden = hidden, loss_map = loss_map,
         huber_delta = huber_delta, history = history, device = device)
  ))
}

#' Network input of the feed-forward autoencoder
#'
#' @param prepared Prepared data from [prep_apply()].
#' @param device Torch device.
#' @return A (visits, 2p + 1) tensor: values, observed indicators and days
#'   since the first visit.
#' @keywords internal
ae_input <- function(prepared, device) {
  torch::torch_tensor(
    cbind(prepared$rows, prepared$rows_mask, prepared$rows_time),
    dtype = torch::torch_float(), device = device
  )
}

#' Reconstruct observations with a trained autoencoder
#'
#' @param object A trained model (`qtldeep_ae` or `qtldeep_lstm_ae`).
#' @param prepared Prepared data from [prep_apply()].
#' @param ... Unused.
#' @return Reconstructions in the standardized space: a matrix with one row
#'   per visit for `qtldeep_ae`, a list of per-participant matrices for
#'   `qtldeep_lstm_ae`.
#' @keywords internal
reconstruct <- function(object, prepared, ...) {
  UseMethod("reconstruct")
}

#' @export
reconstruct.qtldeep_ae <- function(object, prepared, ...) {
  object$model$eval()
  torch::with_no_grad({
    yhat <- object$model(ae_input(prepared, object$device))
  })
  out <- as.matrix(yhat$cpu())
  colnames(out) <- object$attributes
  out
}

#' @rdname qtldeep-classes
new_qtldeep_ae <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "qtldeep_ae")
}

#' @rdname qtldeep-classes
validate_qtldeep_ae <- function(x) {
  check_fields(x, c("model", "p", "attributes", "device"), "qtldeep_ae")
  x
}
