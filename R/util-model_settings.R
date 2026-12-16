#' Model settings derived from data size
#'
#' Fills `batch_size`, `epochs` and `validation` left `NULL` from the data
#' size. With `n` training units, the batch size is `n / 30` rounded, within
#' 8 to 128 for [lstm()] and 32 to 512 for [feedforward()]; the number of
#' epochs gives about 3,000 updates, within 20 to 300. The validation share
#' holds out 10% of the participants, at least 20 and at most 200, and none
#' below 40 participants.
#'
#' @param model Model settings from [lstm()] or [feedforward()].
#' @param n_units Number of training units: participants for [lstm()],
#'   visits for [feedforward()].
#' @param n_participants Number of participants.
#' @return `model` with all settings set; the names of derived settings, if
#'   any, are in its attribute `derived`.
#' @keywords internal
derive_model_settings <- function(model, n_units, n_participants = n_units) {
  # See ADR-0018 and ADR-0019.
  batches_per_epoch <- 30
  total_updates <- 3000
  batch_limits <- if (inherits(model, "settings_lstm")) c(8, 128) else
    c(32, 512)
  epoch_limits <- c(20, 300)
  derived <- character(0)
  if (is.null(model$batch_size)) {
    batch_size <- round(n_units / batches_per_epoch)
    model$batch_size <- as.integer(min(batch_limits[2L],
                                       max(batch_limits[1L], batch_size)))
    derived <- c(derived, "batch_size")
  }
  if (is.null(model$epochs)) {
    n_batches <- ceiling(n_units / model$batch_size)
    epochs <- ceiling(total_updates / n_batches)
    model$epochs <- as.integer(min(epoch_limits[2L],
                                   max(epoch_limits[1L], epochs)))
    derived <- c(derived, "epochs")
  }
  if (is.null(model$validation)) {
    held_out <- if (n_participants < 40) 0 else
      min(200, max(20, 0.1 * n_participants))
    model$validation <- held_out / n_participants
    derived <- c(derived, "validation")
  }
  if (length(derived) > 0L) attr(model, "derived") <- derived
  model
}

#' Number of folds of sites derived from the number of sites
#'
#' @param n_sites Number of sites.
#' @param site_folds Number of folds set by the user, or `NULL`.
#' @return The number of folds: `site_folds` if given, otherwise 5, one site
#'   per fold below 10 sites, and 0 (no cross-fitting) below 4 sites.
#' @keywords internal
derive_site_folds <- function(n_sites, site_folds = NULL) {
  # See ADR-0020.
  if (!is.null(site_folds)) {
    if (site_folds > n_sites) {
      stop("`site_folds` (", site_folds, ") exceeds the number of sites (",
           n_sites, ").", call. = FALSE)
    }
    return(as.integer(site_folds))
  }
  if (n_sites < 4L) return(0L)
  if (n_sites < 10L) return(as.integer(n_sites))
  5L
}
