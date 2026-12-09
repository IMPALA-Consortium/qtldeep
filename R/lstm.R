#' @rdname autoencoder
#' @param latent_dim Size of the latent code: per participant for `lstm()`,
#'   per visit for `feedforward()`.
#' @param hidden_dim Width of the LSTM hidden state.
#' @param n_layers Number of stacked LSTM layers.
#' @param epochs Passes through the training data.
#' @param lr Learning rate of the Adam optimizer.
#' @param dropout Dropout rate.
#' @param batch_size Training batch size: participants for `lstm()`, visits
#'   for `feedforward()`.
#' @param loss Reconstruction loss of numeric and ordinal attributes,
#'   `"huber"` or `"mse"` (squared error) for all of them, or a vector named
#'   by attribute overriding the default, e.g. `c(alt = "mse")`. Binary and
#'   nominal attributes always use cross-entropy.
#' @param huber_delta Huber threshold in standard deviations; smaller errors
#'   are squared, larger ones grow linearly.
#' @param reverse Reconstruct each sequence in reverse order.
#' @param aux_outcome Optional numeric outcome per participant, in order of
#'   sorted participant identifiers, predicted from the latent code by a
#'   second head.
#' @param aux_weight Weight of the auxiliary loss.
#' @param device Torch device, e.g. `"cpu"` or `"cuda"`.
#' @export
lstm <- function(latent_dim = 16L,
                 hidden_dim = 32L,
                 n_layers = 1L,
                 epochs = 50L,
                 lr = 1e-3,
                 dropout = 0.2,
                 batch_size = 16L,
                 loss = "huber",
                 huber_delta = 1,
                 reverse = TRUE,
                 aux_outcome = NULL,
                 aux_weight = 0.5,
                 device = "cpu") {
  check_loss_settings(loss, huber_delta)
  structure(
    list(latent_dim = latent_dim, hidden_dim = hidden_dim,
         n_layers = n_layers, epochs = epochs, lr = lr, dropout = dropout,
         batch_size = batch_size, loss = loss, huber_delta = huber_delta,
         reverse = reverse, aux_outcome = aux_outcome,
         aux_weight = aux_weight, device = device),
    class = c("qtldeep_lstm", "qtldeep_model")
  )
}

#' Check loss settings
#'
#' @param loss,huber_delta See [lstm()].
#' @return `NULL`, invisibly; errors otherwise.
#' @keywords internal
check_loss_settings <- function(loss, huber_delta) {
  unsupported <- setdiff(loss, loss_valid)
  if (length(unsupported) > 0L) {
    stop("Unsupported losses: ", paste(unsupported, collapse = ", "),
         "; use \"huber\" or \"mse\".", call. = FALSE)
  }
  if (!is.numeric(huber_delta) || length(huber_delta) != 1L ||
      !(huber_delta > 0)) {
    stop("`huber_delta` must be a single positive number.", call. = FALSE)
  }
  invisible(NULL)
}

#' @export
print.qtldeep_model <- function(x, ...) {
  cat(sub("qtldeep_", "", class(x)[1L]), "settings\n")
  settings <- vapply(unclass(x), function(v) {
    if (is.null(v)) "NULL" else paste(format(v), collapse = ", ")
  }, character(1L))
  cat(paste0("  ", names(settings), ": ", settings, "\n"), sep = "")
  invisible(x)
}
