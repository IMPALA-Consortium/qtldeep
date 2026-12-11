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
                        loss = NULL,
                        huber_delta = 1,
                        device = "cpu") {
  check_loss_settings(loss, huber_delta)
  check_training_settings(epochs, batch_size)
  structure(
    list(latent_dim = latent_dim, hidden = hidden, epochs = epochs, lr = lr,
         dropout = dropout, batch_size = batch_size, loss = loss,
         huber_delta = huber_delta, device = device),
    class = c("settings_feedforward", "settings_model", "settings")
  )
}
