#' @rdname autoencoder
#' @param hidden Widths of the hidden layers of the feed-forward encoder; the
#'   decoder mirrors them.
#' @export
feedforward <- function(latent_dim = 8L,
                        hidden = c(64L, 32L),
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
                        device = "cpu",
                        masking = "none",
                        mask_rate = 0.2) {
  check_loss_settings(loss, huber_delta)
  check_training_settings(epochs, batch_size, weight_decay, validation,
                          patience, refit, tolerance)
  check_masking_settings(masking, mask_rate, c("none", "attribute"))
  structure(
    list(latent_dim = latent_dim, hidden = hidden, epochs = epochs, lr = lr,
         dropout = dropout, batch_size = batch_size,
         weight_decay = weight_decay, validation = validation,
         patience = patience, tolerance = tolerance, refit = refit, loss = loss,
         huber_delta = huber_delta, device = device, masking = masking,
         mask_rate = mask_rate),
    class = c("settings_feedforward", "settings_model", "settings")
  )
}
