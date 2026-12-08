loss_types <- c("mse", "bce", "poisson", "negbin")

#' Resolve the `loss` argument to one loss per attribute
#'
#' A single unnamed value applies everywhere; a named vector overrides the
#' `"mse"` default for the listed attributes only.
#'
#' @param loss Loss type(s), see [ae_fit()].
#' @param attributes Attribute names.
#' @return Named character vector of loss types.
#' @keywords internal
build_loss_map <- function(loss, attributes) {
  if (is.null(names(loss)) || length(loss) == 1L) {
    loss <- match.arg(loss[[1L]], loss_types)
    return(stats::setNames(rep(loss, length(attributes)), attributes))
  }
  if (!all(names(loss) %in% attributes)) {
    stop("Named `loss` entries must match attribute names.")
  }
  loss <- match.arg(loss, loss_types, several.ok = TRUE)
  out <- stats::setNames(rep("mse", length(attributes)), attributes)
  out[names(loss)] <- loss
  out
}

#' Reconstruction loss for one group of attributes
#'
#' The decoder emits unconstrained outputs: raw values for mse, logits for
#' bce, log-rates for poisson and a pre-softplus mean for negbin, so losses
#' can be mixed per column group without output activations.
#'
#' @param yhat,y Predicted and observed tensors.
#' @param type Loss type.
#' @param nb_theta Negative-binomial size parameter.
#' @return A scalar loss tensor.
#' @keywords internal
group_loss <- function(yhat, y, type, nb_theta) {
  switch(type,
    mse = torch::nnf_mse_loss(yhat, y),
    bce = torch::nnf_binary_cross_entropy_with_logits(yhat, y),
    poisson = torch::nnf_poisson_nll_loss(yhat, y, log_input = TRUE),
    negbin = {
      # NB size r is fixed (nb_theta); only mu is learned. softplus keeps
      # mu > 0; the eps guards log(mu) at the softplus asymptote.
      mu <- torch::nnf_softplus(yhat) + 1e-6
      r <- nb_theta
      nll <- -(torch::torch_lgamma(y + r) - lgamma(r) -
                 torch::torch_lgamma(y + 1) +
                 r * torch::torch_log(r / (r + mu)) +
                 y * torch::torch_log(mu / (r + mu)))
      nll$mean()
    }
  )
}

ae_net <- torch::nn_module(
  classname = "qtldeep_ae_net",
  initialize = function(p, latent_dim, hidden, dropout) {
    enc <- list()
    in_dim <- p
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
#' Trains an encoder-decoder network to compress each visit's attribute vector
#' into a latent code and reconstruct it, minimizing a reconstruction loss.
#' The loss can be chosen per attribute: mean-squared error for continuous
#' variables, binary cross-entropy for binary outcomes, or Poisson /
#' negative-binomial negative log-likelihood for counts.
#'
#' @param x Numeric matrix with one row per visit (use standardized values,
#'   e.g. `rows` from [prep_apply()]).
#' @param latent_dim Size of the latent code `z`.
#' @param hidden Integer vector of hidden layer widths for the encoder; the
#'   decoder mirrors it.
#' @param epochs,lr,dropout,batch_size Training hyper-parameters.
#' @param loss Either a single loss type applied to all attributes, or a named
#'   character vector mapping attribute names to one of `"mse"`, `"bce"`,
#'   `"poisson"`, `"negbin"`.
#' @param nb_theta Dispersion (size) parameter of the negative-binomial loss.
#' @param device Torch device, e.g. `"cpu"` or `"cuda"`.
#' @param seed Optional random seed.
#' @param verbose Print training progress.
#'
#' @return An object of class `qtldeep_ae` containing the trained network and
#'   training configuration.
#' @keywords internal
ae_fit <- function(x,
                   latent_dim = 8L,
                   hidden = c(64L, 32L),
                   epochs = 50L,
                   lr = 1e-3,
                   dropout = 0.2,
                   batch_size = 32L,
                   loss = "mse",
                   nb_theta = 10,
                   device = "cpu",
                   seed = NULL,
                   verbose = TRUE) {
  check_torch_backend()
  x <- as.matrix(x)
  storage.mode(x) <- "numeric"
  p <- ncol(x)
  if (is.null(colnames(x))) colnames(x) <- paste0("x", seq_len(p))
  loss_map <- build_loss_map(loss, colnames(x))
  groups <- split(seq_len(p), loss_map)
  if (!is.null(seed)) {
    set.seed(seed)
    torch::torch_manual_seed(seed)
  }

  net <- ae_net(p, as.integer(latent_dim), as.integer(hidden), dropout)
  net$to(device = device)
  opt <- torch::optim_adam(net$parameters, lr = lr)
  xt <- torch::torch_tensor(x, dtype = torch::torch_float(), device = device)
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
      xb <- xt[idx, ]
      opt$zero_grad()
      yhat <- net(xb)
      # Group losses are mean-reduced within each type and then summed, so a
      # type covering few columns still contributes comparably to the total.
      l <- 0
      for (g in names(groups)) {
        l <- l + group_loss(yhat[, groups[[g]]], xb[, groups[[g]]],
                            g, nb_theta)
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

  validate_qtldeep_ae(new_qtldeep_ae(
    list(model = net, p = p, attributes = colnames(x),
         latent_dim = latent_dim, hidden = hidden, loss_map = loss_map,
         nb_theta = nb_theta, history = history, device = device)
  ))
}

#' Reconstruct observations with a trained autoencoder
#'
#' @param object A trained model (`qtldeep_ae` or `qtldeep_lstm_ae`).
#' @param newdata For `qtldeep_ae`, a numeric matrix of visits; for
#'   `qtldeep_lstm_ae`, an N x T x p array padded at the end, with the
#'   number of visits per sequence as `lengths`.
#' @param ... For `qtldeep_lstm_ae`, `lengths`.
#' @return Reconstructions in the input (standardized) space: a matrix for
#'   `qtldeep_ae`, a list of per-subject matrices for `qtldeep_lstm_ae`.
#' @keywords internal
reconstruct <- function(object, newdata, ...) {
  UseMethod("reconstruct")
}

#' @export
reconstruct.qtldeep_ae <- function(object, newdata, ...) {
  newdata <- as.matrix(newdata)
  storage.mode(newdata) <- "numeric"
  object$model$eval()
  xt <- torch::torch_tensor(newdata, dtype = torch::torch_float(),
                            device = object$device)
  torch::with_no_grad({
    yhat <- object$model(xt)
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
