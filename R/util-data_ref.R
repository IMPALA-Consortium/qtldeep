#' Reference to the original data
#'
#' Scores keep summaries, learned parameters and residuals, but not the
#' observed data. Like `simaerep::orivisit()`, an `hsps_dataref` stores the
#' name of the object passed as `data` together with a fingerprint
#' (number of rows, columns and per-column sums), so the data can be
#' retrieved again with `as.data.frame()`. The object is looked up by name in
#' `env`; pass `data` instead when it is not available there, e.g. inside a
#' function, or when the original call used an expression rather than a name.
#' Retrieved or passed data must match the fingerprint.
#'
#' @param x An `hsps_dataref` object.
#' @param row.names,optional Unused; part of the [as.data.frame()] generic.
#' @param ... Unused.
#' @param data Optional data frame to use instead of the lookup.
#' @param env Environment to look the data up in.
#'
#' @return `as.data.frame()` returns the data frame; `print()` returns `x`
#'   invisibly.
#' @name hsps_dataref
NULL

#' @rdname qtldeep-classes
#' @param name Name of the referenced object, or `NULL` when it was passed as
#'   an expression.
#' @param fingerprint List with `nrow`, `columns` and `sums`.
new_hsps_dataref <- function(name = NULL, fingerprint = list()) {
  stopifnot(is.null(name) || (is.character(name) && length(name) == 1L),
            is.list(fingerprint))
  structure(list(name = name, fingerprint = fingerprint),
            class = "hsps_dataref")
}

#' @rdname qtldeep-classes
validate_hsps_dataref <- function(x) {
  check_fields(x$fingerprint, c("nrow", "columns", "sums"), "hsps_dataref")
  x
}

#' Create a data reference from a function argument
#'
#' @param data The data frame passed to the calling function.
#' @param expr The unevaluated argument, from `substitute()`.
#' @param columns Columns covered by the fingerprint.
#' @return An `hsps_dataref` object.
#' @keywords internal
data_ref <- function(data, expr, columns) {
  name <- if (is.symbol(expr)) as.character(expr) else NULL
  validate_hsps_dataref(
    new_hsps_dataref(name, data_fingerprint(data, columns))
  )
}

#' Fingerprint of a data frame
#'
#' @param data A data frame.
#' @param columns Columns to include.
#' @return A list with `nrow`, `columns` and the sums and missing-value
#'   counts of numeric columns.
#' @keywords internal
data_fingerprint <- function(data, columns) {
  num <- columns[vapply(data[columns], is.numeric, logical(1L))]
  list(
    nrow = nrow(data),
    columns = columns,
    sums = vapply(data[num], function(v) sum(as.numeric(v), na.rm = TRUE),
                  numeric(1L)),
    missing = vapply(data[num], function(v) sum(is.na(v)), integer(1L))
  )
}

#' @rdname hsps_dataref
#' @export
as.data.frame.hsps_dataref <- function(x, row.names = NULL,
                                       optional = FALSE, ...,
                                       data = NULL,
                                       env = parent.frame()) {
  label <- if (is.null(x$name)) "The data" else paste0("`", x$name, "`")
  if (is.null(data)) {
    if (is.null(x$name)) {
      stop("The data was passed as an expression when scoring, so it ",
           "cannot be looked up; pass it with `data =`.", call. = FALSE)
    }
    if (!exists(x$name, envir = env, mode = "list")) {
      stop("Could not find ", label, "; pass the data used for scoring ",
           "with `data =`.", call. = FALSE)
    }
    data <- get(x$name, envir = env, mode = "list")
  }
  fp <- x$fingerprint
  missing <- setdiff(fp$columns, names(data))
  if (length(missing) > 0L) {
    stop(label, " is missing columns: ", paste(missing, collapse = ", "),
         call. = FALSE)
  }
  now <- data_fingerprint(data, fp$columns)
  if (now$nrow != fp$nrow || !isTRUE(all.equal(now$sums, fp$sums)) ||
      !identical(now$missing, fp$missing)) {
    stop(label, " has changed since scoring; pass the data used for ",
         "scoring with `data =`.", call. = FALSE)
  }
  as.data.frame(data)
}

#' @rdname hsps_dataref
#' @export
print.hsps_dataref <- function(x, ...) {
  cat("Reference to", if (is.null(x$name)) "unnamed data" else
    paste0("`", x$name, "`"), paste0("(", x$fingerprint$nrow, " rows, ",
                                     length(x$fingerprint$columns),
                                     " columns)\n"))
  invisible(x)
}
