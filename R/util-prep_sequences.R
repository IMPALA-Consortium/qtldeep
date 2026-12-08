#' Prepare per-subject visit sequences
#'
#' Converts long-format clinical trial data (one row per visit) into
#' per-subject numeric matrices suitable for sequence models. Attributes are
#' optionally z-score normalized using pooled means and standard deviations
#' (the scaling parameters are stored so that residuals can be computed in a
#' consistent space), and sequences of unequal length are zero-padded with an
#' accompanying mask.
#'
#' @param data A data frame in long format with one row per visit.
#' @param site_id,subject_id,visit Names of the site, subject and visit
#'   (ordering) columns.
#' @param attributes Character vector of numeric attribute columns; defaults
#'   to all numeric columns other than the identifier columns.
#' @param normalize Logical; z-score normalize attributes.
#' @param pad Logical; pad sequences to a common length.
#' @param max_len Optional target sequence length; sequences longer than this
#'   are truncated, shorter ones padded. Defaults to the longest observed
#'   sequence.
#'
#' @return An object of class `qtldeep_seqs`: a list with `x` (list of
#'   per-subject normalized matrices), `array` (padded N x T x p array),
#'   `mask` (N x T indicator of real visits), `lengths`, `ids` (per-sequence
#'   site and subject), `center`, `scale` and `attributes`.
#' @keywords internal
prep_sequences <- function(data,
                           site_id = "site_id",
                           subject_id = "subject_id",
                           visit = "visit",
                           attributes = NULL,
                           normalize = TRUE,
                           pad = TRUE,
                           max_len = NULL) {
  stopifnot(is.data.frame(data),
            all(c(site_id, subject_id, visit) %in% names(data)))
  id_cols <- c(site_id, subject_id, visit)
  if (is.null(attributes)) {
    num_cols <- names(data)[vapply(data, is.numeric, logical(1L))]
    attributes <- setdiff(num_cols, id_cols)
  }
  if (length(attributes) == 0L) stop("No numeric attributes found.")
  if (!all(attributes %in% names(data))) {
    stop("Some `attributes` are not columns of `data`.")
  }

  # predict.qtldeep_autoencoder() and benchmark() re-derive this ordering when
  # they map model outputs back to input rows; keep the sort key in sync.
  data <- data[order(data[[subject_id]], data[[visit]]), , drop = FALSE]
  x_all <- as.matrix(data[, attributes, drop = FALSE])
  storage.mode(x_all) <- "numeric"

  if (normalize) {
    center <- colMeans(x_all, na.rm = TRUE)
    scale <- apply(x_all, 2L, stats::sd, na.rm = TRUE)
    scale[!is.finite(scale) | scale <= 0] <- 1
    x_all <- sweep(sweep(x_all, 2L, center, `-`), 2L, scale, `/`)
  } else {
    center <- rep(0, length(attributes))
    scale <- rep(1, length(attributes))
  }
  # After centering, 0 doubles as the padding value, so padding rows are
  # "pooled-mean" visits that the mask excludes from the loss anyway.
  x_all[!is.finite(x_all)] <- 0

  subjects <- data[[subject_id]]
  split_idx <- split(seq_len(nrow(data)), subjects)
  seqs <- lapply(split_idx, function(ii) x_all[ii, , drop = FALSE])
  lengths <- vapply(seqs, nrow, integer(1L))
  T_max <- max_len %||% max(lengths)
  lengths_p <- pmin(lengths, T_max)

  p <- length(attributes)
  n <- length(seqs)
  arr <- array(0, dim = c(n, T_max, p))
  mask <- matrix(0, nrow = n, ncol = T_max)
  for (i in seq_len(n)) {
    len <- lengths_p[i]
    arr[i, seq_len(len), ] <- seqs[[i]][seq_len(len), , drop = FALSE]
    mask[i, seq_len(len)] <- 1
  }

  id_df <- data.frame(
    site_id = tapply(data[[site_id]], subjects, function(z) z[1L])[names(seqs)],
    subject_id = names(seqs),
    row.names = NULL,
    stringsAsFactors = FALSE
  )

  validate_qtldeep_seqs(new_qtldeep_seqs(
    list(x = seqs, array = arr, mask = mask, lengths = lengths_p,
         ids = id_df, center = center, scale = scale,
         attributes = attributes, max_len = T_max,
         call_cols = c(site_id = site_id, subject_id = subject_id,
                       visit = visit))
  ))
}

#' Zero-pad a list of sequences into an array
#'
#' @param seqs List of per-subject matrices (visits x attributes).
#' @param max_len Optional target length; longer sequences are truncated.
#' @return A list with `array` (N x T x p), `mask` (N x T) and `lengths`.
#' @keywords internal
pad_list <- function(seqs, max_len = NULL) {
  lengths <- vapply(seqs, nrow, integer(1L))
  p <- ncol(seqs[[1L]])
  T_max <- max_len %||% max(lengths)
  lengths <- pmin(lengths, T_max)
  arr <- array(0, dim = c(length(seqs), T_max, p))
  mask <- matrix(0, nrow = length(seqs), ncol = T_max)
  for (i in seq_along(seqs)) {
    len <- lengths[i]
    arr[i, seq_len(len), ] <- seqs[[i]][seq_len(len), , drop = FALSE]
    mask[i, seq_len(len)] <- 1
  }
  list(array = arr, mask = mask, lengths = lengths)
}

#' @export
print.qtldeep_seqs <- function(x, ...) {
  cat("Prepared visit sequences (qtldeep)\n")
  cat("  subjects:", length(x$x), "\n")
  cat("  max sequence length:", x$max_len, "\n")
  cat("  attributes:", length(x$attributes),
      paste0("(", paste(utils::head(x$attributes, 5), collapse = ", "),
             if (length(x$attributes) > 5) ", ..." else "", ")\n"))
  invisible(x)
}

#' @rdname qtldeep-classes
new_qtldeep_seqs <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "qtldeep_seqs")
}

#' @rdname qtldeep-classes
validate_qtldeep_seqs <- function(x) {
  check_fields(x, c("x", "array", "mask", "lengths", "ids", "center",
                    "scale", "attributes", "max_len"), "qtldeep_seqs")
  if (length(x$x) != nrow(x$ids) || length(x$lengths) != nrow(x$ids)) {
    stop("Invalid `qtldeep_seqs`: sequences, lengths and ids differ in size.",
         call. = FALSE)
  }
  x
}
