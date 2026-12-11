#' @rdname autoencoder
#' @param latent_dim Size of the latent code: per participant for `lstm()`,
#'   per visit for `feedforward()`.
#' @param hidden_dim Width of the LSTM hidden state.
#' @param n_layers Number of stacked LSTM layers.
#' @param epochs Passes through the training data; `NULL` derives it from
#'   the data, see section Models.
#' @param lr Learning rate of the Adam optimizer.
#' @param dropout Dropout rate.
#' @param batch_size Training batch size: participants for `lstm()`, visits
#'   for `feedforward()`; `NULL` derives it from the data, see section
#'   Models.
#' @param loss Optional training loss overrides: one loss for all numeric
#'   and ordinal attributes, or a vector named by attribute, e.g.
#'   `c(alt = "mse", n_ae = "poisson")`. `NULL` uses the defaults of the
#'   data types, see section Attribute settings.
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
                 epochs = NULL,
                 lr = 1e-3,
                 dropout = 0.2,
                 batch_size = NULL,
                 loss = NULL,
                 huber_delta = 1,
                 reverse = TRUE,
                 aux_outcome = NULL,
                 aux_weight = 0.5,
                 device = "cpu") {
  check_loss_settings(loss, huber_delta)
  check_training_settings(epochs, batch_size)
  structure(
    list(latent_dim = latent_dim, hidden_dim = hidden_dim,
         n_layers = n_layers, epochs = epochs, lr = lr, dropout = dropout,
         batch_size = batch_size, loss = loss, huber_delta = huber_delta,
         reverse = reverse, aux_outcome = aux_outcome,
         aux_weight = aux_weight, device = device),
    class = c("settings_lstm", "settings_model", "settings")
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
         call. = FALSE)
  }
  if (!is.numeric(huber_delta) || length(huber_delta) != 1L ||
      !(huber_delta > 0)) {
    stop("`huber_delta` must be a single positive number.", call. = FALSE)
  }
  invisible(NULL)
}

#' Check training settings
#'
#' @param epochs,batch_size See [lstm()].
#' @return `NULL`, invisibly; errors otherwise.
#' @keywords internal
check_training_settings <- function(epochs, batch_size) {
  is_count <- function(value) {
    is.null(value) ||
      (is.numeric(value) && length(value) == 1L && !is.na(value) &&
         value >= 1 && value == round(value))
  }
  if (!is_count(epochs)) {
    stop("`epochs` must be NULL or a positive whole number.", call. = FALSE)
  }
  if (!is_count(batch_size)) {
    stop("`batch_size` must be NULL or a positive whole number.",
         call. = FALSE)
  }
  invisible(NULL)
}
