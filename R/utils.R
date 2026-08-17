`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

# Verifies both the torch R package and its native backend (lantern /
# libtorch). The backend is installed separately via torch::install_torch()
# and cannot load in the same R session that installed it, which is the most
# common source of the cryptic "Lantern is not loaded" error.
.check_torch_backend <- function() {
  if (!requireNamespace("torch", quietly = TRUE)) {
    stop("Package 'torch' is required; install it with ",
         "install.packages('torch').", call. = FALSE)
  }
  if (!torch::torch_is_installed()) {
    stop("The torch backend (lantern/libtorch) is not installed. Run\n",
         "  torch::install_torch()\n",
         "and then RESTART the R session before fitting models. On ",
         "Databricks or other DBFS-backed systems, install to local disk ",
         "(DBFS cannot host shared libraries):\n",
         '  Sys.setenv(TORCH_HOME = "/local_disk0/torch-home")\n',
         "  torch::install_torch()",
         call. = FALSE)
  }
  invisible(TRUE)
}

.directions_valid <- c("two-sided", "under", "over")

.check_directions <- function(directions, p) {
  directions <- match.arg(directions, .directions_valid, several.ok = TRUE)
  rep_len(directions, p)
}

# Columnwise masking operator M_dj (Eq. 2): keeps only residuals aligned with
# the declared risk direction and nullifies the opposite sign.
.direction_mask <- function(r, directions) {
  for (j in seq_along(directions)) {
    if (directions[j] == "under") {
      r[, j] <- pmin(0, r[, j])
    } else if (directions[j] == "over") {
      r[, j] <- pmax(0, r[, j])
    }
  }
  r
}

# Weighted ECDF inverse, i.e. inf{x : F_w(x) >= q} in the sense of Eq. (7),
# where observation i carries weight w_i (used by rolling recalibration to
# down-weight historical windows).
.weighted_quantile <- function(x, w, q) {
  o <- order(x)
  x <- x[o]
  w <- w[o]
  cw <- cumsum(w) / sum(w)
  x[which(cw >= q)[1L]]
}

# Mann-Whitney form of AUC; avoids a pROC dependency.
.auc <- function(scores, labels) {
  labels <- as.integer(labels)
  pos <- scores[labels == 1L]
  neg <- scores[labels == 0L]
  if (length(pos) == 0L || length(neg) == 0L) return(NA_real_)
  r <- rank(c(pos, neg), ties.method = "average")
  (sum(r[seq_along(pos)]) - length(pos) * (length(pos) + 1) / 2) /
    (length(pos) * length(neg))
}

# Degenerate cells (e.g. no predicted positives in a CV fold) are scored as 0
# rather than NA so that a single bad fold cannot sink the q* tuning curve.
.classification_metrics <- function(pred, truth) {
  pred <- as.integer(pred)
  truth <- as.integer(truth)
  tp <- sum(pred == 1L & truth == 1L)
  fp <- sum(pred == 1L & truth == 0L)
  fn <- sum(pred == 0L & truth == 1L)
  precision <- if (tp + fp > 0) tp / (tp + fp) else 0
  recall <- if (tp + fn > 0) tp / (tp + fn) else 0
  f1 <- if (precision + recall > 0) {
    2 * precision * recall / (precision + recall)
  } else {
    0
  }
  c(precision = precision, recall = recall, f1 = f1)
}
