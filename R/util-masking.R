#' Check masking settings
#'
#' @param masking Masking mode.
#' @param mask_rate Share of masked units in training.
#' @param modes Modes the model offers.
#' @return `NULL`, invisibly; errors otherwise.
#' @keywords internal
check_masking_settings <- function(masking, mask_rate, modes) {
  if (!is.character(masking) || length(masking) != 1L ||
      !masking %in% modes) {
    stop("`masking` must be one of: ", paste(modes, collapse = ", "), ".",
         call. = FALSE)
  }
  if (!is.numeric(mask_rate) || length(mask_rate) != 1L ||
      is.na(mask_rate) || mask_rate <= 0 || mask_rate >= 1) {
    stop("`mask_rate` must be a share above 0 and below 1.", call. = FALSE)
  }
  invisible(NULL)
}

#' Check that attributes can be masked
#'
#' @param masking Masking mode.
#' @param attributes Attribute names.
#' @return `NULL`, invisibly; errors when attributes are masked with fewer
#'   than two attributes, since one must stay unmasked.
#' @keywords internal
check_masked_attributes <- function(masking, attributes) {
  if (masking == "attribute" && length(attributes) < 2L) {
    stop("`masking = \"attribute\"` needs at least two attributes.",
         call. = FALSE)
  }
  invisible(NULL)
}

#' Random masks for training
#'
#' With `"attribute"`, each attribute of a unit is masked with probability
#' `mask_rate`, at all visits of a sequence, and at least one attribute of
#' every unit stays unmasked. With `"value"`, each value is masked with
#' probability `mask_rate`.
#'
#' @param masking `"attribute"` or `"value"`.
#' @param mask_rate Share of masked units.
#' @param n_units Number of units: visits for feed-forward models,
#'   participants for sequence models.
#' @param n_attributes Number of attributes.
#' @param n_visits Visits per sequence; `NULL` for feed-forward models.
#' @return A logical matrix (units, attributes) or array (units, visits,
#'   attributes), `TRUE` where masked.
#' @keywords internal
random_mask <- function(masking, mask_rate, n_units, n_attributes,
                        n_visits = NULL) {
  # See ADR-0022.
  if (masking == "value") {
    return(array(stats::runif(n_units * n_visits * n_attributes) < mask_rate,
                 dim = c(n_units, n_visits, n_attributes)))
  }
  masked <- matrix(stats::runif(n_units * n_attributes) < mask_rate,
                   n_units, n_attributes)
  all_masked <- which(rowSums(masked) == n_attributes)
  masked[cbind(all_masked,
               sample.int(n_attributes, length(all_masked), replace = TRUE))] <-
    FALSE
  if (is.null(n_visits)) {
    return(masked)
  }
  aperm(array(masked, dim = c(n_units, n_attributes, n_visits)), c(1L, 3L, 2L))
}

#' Fixed masks for prediction
#'
#' Every value is masked in exactly one pass. With `"attribute"`, pass `a`
#' masks attribute `a` at all visits. With `"value"`, there are
#' `ceiling(1 / mask_rate)` passes and the value at visit `v` of attribute
#' `a` is masked in pass `((v - 1) + (a - 1)) %% K + 1`.
#'
#' @inheritParams random_mask
#' @return A list of logical matrices or arrays as from [random_mask()],
#'   one per pass.
#' @keywords internal
prediction_masks <- function(masking, mask_rate, n_units, n_attributes,
                             n_visits = NULL) {
  # See ADR-0022.
  pattern <- if (masking == "attribute") {
    n_passes <- n_attributes
    matrix(seq_len(n_attributes), nrow = n_visits %||% 1L,
           ncol = n_attributes, byrow = TRUE)
  } else {
    n_passes <- ceiling(1 / mask_rate)
    outer(seq_len(n_visits) - 1L, seq_len(n_attributes) - 1L, `+`) %%
      n_passes + 1L
  }
  lapply(seq_len(n_passes), function(pass) {
    in_pass <- pattern == pass
    if (is.null(n_visits)) {
      matrix(in_pass, n_units, n_attributes, byrow = TRUE)
    } else {
      aperm(array(in_pass, dim = c(n_visits, n_attributes, n_units)),
            c(3L, 1L, 2L))
    }
  })
}

#' Masks of the encoded columns
#'
#' @param masked Logical matrix or array by attribute, see [random_mask()].
#' @param column_attribute Position of the attribute of every column.
#' @param device Torch device.
#' @return A float tensor with one entry per column, 1 where masked.
#' @keywords internal
column_mask <- function(masked, column_attribute, device) {
  by_column <- if (length(dim(masked)) == 2L) {
    masked[, column_attribute, drop = FALSE]
  } else {
    masked[, , column_attribute, drop = FALSE]
  }
  torch::torch_tensor(1 * by_column, dtype = torch::torch_float(),
                      device = device)
}

#' Mask the network input
#'
#' Masked values are replaced by their fill value and marked as not
#' observed, like missing values.
#'
#' @param input Network input whose last dimension starts with `p` values
#'   and `p` observed indicators.
#' @param mask Column mask of the values, see [column_mask()].
#' @param fill Fill value of every column, a tensor of length `p`.
#' @return `input` with the masked values filled and unobserved.
#' @keywords internal
mask_input <- function(input, mask, fill) {
  p <- mask$size(-1L)
  values <- input[.., 1:p]
  observed <- input[.., (p + 1L):(2L * p)]
  rest <- input[.., (2L * p + 1L):input$size(-1L)]
  torch::torch_cat(list(values * (1 - mask) + fill * mask,
                        observed * (1 - mask), rest), dim = -1L)
}

#' Predict every value while it is masked
#'
#' Runs one pass per mask of [prediction_masks()] and keeps from each pass
#' the outputs of the values it masked.
#'
#' @param run Function of the network input returning the network output,
#'   with the column positions of the input.
#' @param input Network input.
#' @param masks Masks of the passes, see [prediction_masks()].
#' @param column_attribute Position of the attribute of every column.
#' @param fill Fill value of every column, a tensor.
#' @param reverse Outputs are in reverse time order.
#' @return The combined output tensor.
#' @keywords internal
masked_output <- function(run, input, masks, column_attribute, fill,
                          reverse = FALSE) {
  # See ADR-0022.
  combined <- NULL
  for (masked in masks) {
    mask <- column_mask(masked, column_attribute, input$device)
    output <- run(mask_input(input, mask, fill))
    kept <- output * (if (reverse) torch::torch_flip(mask, dims = 2L) else
      mask)
    combined <- if (is.null(combined)) kept else combined + kept
  }
  combined
}
