#' @rdname autoencoder
#' @param latent_dim Size of the latent code: per participant for `lstm()`,
#'   per visit for `feedforward()`.
#' @param hidden_dim Width of the LSTM hidden state.
#' @param n_layers Number of stacked LSTM layers.
#' @param epochs Passes through the training data; with early stopping the
#'   upper limit. `NULL` derives it from the data, see section Models.
#' @param lr Learning rate of the AdamW optimizer.
#' @param dropout Dropout rate.
#' @param batch_size Training batch size: participants for `lstm()`, visits
#'   for `feedforward()`; `NULL` derives it from the data, see section
#'   Models.
#' @param weight_decay Strength of the decoupled weight decay; `0` turns it
#'   off. See section Regularization.
#' @param validation Share of participants held out for early stopping;
#'   `NULL` derives it from the data, `0` turns early stopping off. See
#'   section Regularization.
#' @param patience Epochs without improvement on the held-out participants
#'   before training stops.
#' @param tolerance Relative improvement of the loss on the held-out
#'   participants that counts; the best epoch is the earliest within it of
#'   the lowest loss. See section Regularization.
#' @param refit Train again on all participants for the best number of
#'   epochs after early stopping.
#' @param loss Optional training loss overrides: one loss for all numeric
#'   and ordinal attributes, or a vector named by attribute, e.g.
#'   `c(alt = "mse", n_ae = "poisson")`. `NULL` uses the defaults of the
#'   data types, see section Attribute settings.
#' @param huber_delta Huber threshold in standard deviations; smaller errors
#'   are squared, larger ones grow linearly.
#' @param reverse Order in which the decoder reconstructs the visits: `TRUE`
#'   from last to first. Independent of `bidirectional`, which sets how the
#'   encoder reads them.
#' @param aux_outcome Optional numeric outcome per participant, in order of
#'   sorted participant identifiers, predicted from the latent code by a
#'   second head.
#' @param aux_weight Weight of the auxiliary loss.
#' @param device Torch device, e.g. `"cpu"` or `"cuda"`.
#' @param bidirectional How the encoder reads the visits: `TRUE` reads each
#'   participant's visits forwards and backwards and builds the latent code
#'   from the final states of both directions. Independent of `reverse`,
#'   which sets the order in which the decoder reconstructs the visits; the
#'   decoder always runs in one direction.
#' @param masking Mask values in the input so they are predicted from the
#'   rest: `"none"`, `"attribute"` (an attribute at all visits of a
#'   participant) or `"value"` (single values; `lstm()` only). See section
#'   Masking.
#' @param mask_rate Share of attributes or values masked in each training
#'   batch; with `"value"` also sets the number of prediction passes.
#' @export
lstm <- function(latent_dim = 16L,
                 hidden_dim = 32L,
                 n_layers = 1L,
                 epochs = NULL,
                 lr = 1e-3,
                 dropout = 0.2,
                 batch_size = NULL,
                 weight_decay = 1e-4,
                 validation = NULL,
                 patience = 10L,
                 tolerance = 0.03,
                 refit = TRUE,
                 loss = NULL,
                 huber_delta = 1,
                 reverse = TRUE,
                 aux_outcome = NULL,
                 aux_weight = 0.5,
                 device = "cpu",
                 bidirectional = FALSE,
                 masking = "none",
                 mask_rate = 0.2) {
  check_loss_settings(loss, huber_delta)
  check_training_settings(epochs, batch_size, weight_decay, validation,
                          patience, refit, tolerance)
  check_masking_settings(masking, mask_rate, c("none", "attribute", "value"))
  if (!isTRUE(bidirectional) && !isFALSE(bidirectional)) {
    stop("`bidirectional` must be TRUE or FALSE.", call. = FALSE)
  }
  structure(
    list(latent_dim = latent_dim, hidden_dim = hidden_dim,
         n_layers = n_layers, epochs = epochs, lr = lr, dropout = dropout,
         batch_size = batch_size, weight_decay = weight_decay,
         validation = validation, patience = patience,
         tolerance = tolerance, refit = refit,
         loss = loss, huber_delta = huber_delta,
         reverse = reverse, aux_outcome = aux_outcome,
         aux_weight = aux_weight, device = device,
         bidirectional = bidirectional, masking = masking,
         mask_rate = mask_rate),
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
#' @param epochs,batch_size,weight_decay,validation,patience,refit,tolerance
#'   See [lstm()].
#' @return `NULL`, invisibly; errors otherwise.
#' @keywords internal
check_training_settings <- function(epochs, batch_size, weight_decay = 0,
                                    validation = NULL, patience = 1L,
                                    refit = TRUE, tolerance = 0) {
  is_number <- function(value) {
    is.numeric(value) && length(value) == 1L && !is.na(value)
  }
  is_count <- function(value) {
    is_number(value) && value >= 1 && value == round(value)
  }
  if (!is.null(epochs) && !is_count(epochs)) {
    stop("`epochs` must be NULL or a positive whole number.", call. = FALSE)
  }
  if (!is.null(batch_size) && !is_count(batch_size)) {
    stop("`batch_size` must be NULL or a positive whole number.",
         call. = FALSE)
  }
  if (!is_number(weight_decay) || weight_decay < 0) {
    stop("`weight_decay` must be a single non-negative number.",
         call. = FALSE)
  }
  if (!is.null(validation) &&
      !(is_number(validation) && validation >= 0 && validation < 1)) {
    stop("`validation` must be NULL or a share from 0 to below 1.",
         call. = FALSE)
  }
  if (!is_count(patience)) {
    stop("`patience` must be a positive whole number.", call. = FALSE)
  }
  if (!isTRUE(refit) && !isFALSE(refit)) {
    stop("`refit` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is_number(tolerance) || tolerance < 0 || tolerance >= 1) {
    stop("`tolerance` must be a number from 0 to below 1.", call. = FALSE)
  }
  invisible(NULL)
}
