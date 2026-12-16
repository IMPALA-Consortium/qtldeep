#' Fit the data preparation for modelling
#'
#' Learns from training data how attributes are encoded, transformed and
#' standardized and how time is scaled. The result is stored with the model
#' and reapplied unchanged to new data with [prep_apply()].
#'
#' * Numeric attributes are transformed (`"log"`: `log(x + offset)` with
#'   half the smallest positive training value as offset, so zeros stay
#'   finite; `"sqrt"`; `"none"`) and standardized. Attributes trained with
#'   the Poisson loss keep their counts.
#' * `"ordinal"` attributes are coded by rank and standardized.
#' * `"binary"` attributes are coded 0 and 1, `"nominal"` attributes as one
#'   indicator per level; neither is standardized.
#'
#' Means and standard deviations are taken from observed values.
#'
#' @param data Data frame with one row per participant and visit.
#' @param keys Named identifier columns: `site_id`, `subject_id`, `visit`.
#' @param time Column with the visit date or study day.
#' @param attributes Attribute columns.
#' @param types,transform,residuals Optional data types and overrides named
#'   by attribute, see [attribute_settings()].
#' @param loss Optional loss overrides, see [resolve_loss()].
#' @param max_levels Largest number of levels of a nominal attribute.
#' @return A `qtldeep_prep` object.
#' @keywords internal
prep_fit <- function(data, keys, time, attributes, types = NULL,
                     transform = NULL, residuals = NULL, loss = NULL,
                     max_levels = 7L) {
  # See ADR-0011, ADR-0016 and ADR-0017.
  kinds <- attribute_kinds(data, attributes, types)
  types <- kinds$types
  levels <- kinds$levels
  settings <- resolve_settings(types, transform, residuals, loss)
  if (!is.numeric(max_levels) || length(max_levels) != 1L ||
      !(max_levels >= 3)) {
    stop("`max_levels` must be a single number of at least 3.",
         call. = FALSE)
  }
  n_levels <- lengths(levels[names(types)[types == "nominal"]])
  too_many <- n_levels[n_levels > max_levels]
  if (length(too_many) > 0L) {
    stop("Nominal attributes with more than ", max_levels, " levels: ",
         paste0(names(too_many), " (", too_many, ")", collapse = ", "),
         "; group the levels or raise `max_levels`.", call. = FALSE)
  }
  check_prep_data(data, keys, time, attributes, settings)
  columns <- attribute_columns(types, levels)
  level_columns <- names(columns)[types[columns] == "nominal"]
  clash <- intersect(level_columns, names(data))
  if (length(clash) > 0L) {
    stop("Level columns of nominal attributes clash with data columns: ",
         paste(clash, collapse = ", "), call. = FALSE)
  }
  transform <- stats::setNames(settings$transform, attributes)
  x <- encode_attributes(data, types, levels)
  logged <- attributes[transform == "log"]
  offset <- stats::setNames(rep(0, length(attributes)), attributes)
  for (a in logged) {
    positive <- x[!is.na(x[, a]) & x[, a] > 0, a]
    if (length(positive) == 0L) {
      stop("Log-transformed attribute `", a, "` has no positive values.",
           call. = FALSE)
    }
    offset[[a]] <- min(positive) / 2
  }
  prep <- list(attributes = attributes, types = types, transform = transform,
               offset = offset)
  x <- transform_values(prep, x)
  loss <- stats::setNames(settings$loss, attributes)
  standardized <- types[columns] %in% c(numeric_types, "ordinal") &
    loss[columns] != "poisson"
  center <- colMeans(x, na.rm = TRUE)
  scale <- apply(x, 2L, stats::sd, na.rm = TRUE)
  scale[!is.finite(scale) | scale <= 0] <- 1
  # Unstandardized columns are filled with the training mean or share.
  fill <- ifelse(standardized, 0, center)
  fill[!is.finite(fill)] <- 0
  center[!standardized] <- 0
  scale[!standardized] <- 1
  days <- prep_days(data[[time]], data[[keys[["subject_id"]]]])
  validate_qtldeep_prep(new_qtldeep_prep(c(prep, list(
    levels = levels,
    settings = settings,
    loss = loss,
    columns = columns,
    keys = keys,
    time = time,
    center = center,
    scale = scale,
    fill = fill,
    time_scale = max(1, days$since_first),
    max_len = max(table(data[[keys[["subject_id"]]]]))
  ))))
}

#' Apply a fitted data preparation
#'
#' Orders visits by participant and time, encodes, transforms and
#' standardizes the attributes, fills missing values with 0 (the training
#' mean) or, for categorical attributes, the training share of each level,
#' and builds sequences padded at the end.
#'
#' @param prep A `qtldeep_prep` object from [prep_fit()].
#' @param data Data frame with the identifier, time and attribute columns.
#' @return A list with
#'   * `data`: `data` ordered by participant and time;
#'   * `types`, `columns`: data types and encoded columns, see
#'     [attribute_columns()];
#'   * `rows`: standardized values, one row per visit of `data` and one
#'     column per encoded column;
#'   * `rows_mask`: 1 where a value of `rows` was observed;
#'   * `rows_time`: days since the first visit per row, divided by the
#'     training time scale;
#'   * `ids`: site and participant per sequence;
#'   * `x`: values, an N x T x p array padded with 0, with T at least the
#'     longest training sequence;
#'   * `mask`: N x T x p array, 1 where a value was observed;
#'   * `time`: N x T x 2 array of days since the first and since the
#'     previous visit, divided by the training time scale;
#'   * `lengths`: visits per sequence.
#' @keywords internal
prep_apply <- function(prep, data) {
  keys <- prep$keys
  attributes <- prep$attributes
  check_prep_data(data, keys, prep$time, attributes, prep$settings)
  subject_col <- keys[["subject_id"]]
  data <- data[order(data[[subject_col]], as.numeric(data[[prep$time]])), ,
               drop = FALSE]
  rownames(data) <- NULL
  subjects <- as.character(data[[subject_col]])
  groups <- split(seq_len(nrow(data)),
                  factor(subjects, levels = unique(subjects)))
  lengths <- lengths(groups, use.names = FALSE)

  x <- prep_transform(prep, encode_attributes(data, prep$types,
                                              prep$levels))
  observed <- !is.na(x)
  x[!observed] <- prep$fill[col(x)[!observed]]
  days <- prep_days(data[[prep$time]], subjects)
  time <- cbind(days$since_first, days$since_previous) / prep$time_scale

  n <- length(groups)
  p <- ncol(x)
  max_len <- max(c(lengths, prep$max_len))
  x_arr <- array(0, dim = c(n, max_len, p))
  mask_arr <- array(0, dim = c(n, max_len, p))
  time_arr <- array(0, dim = c(n, max_len, 2L))
  for (i in seq_len(n)) {
    steps <- seq_len(lengths[i])
    x_arr[i, steps, ] <- x[groups[[i]], , drop = FALSE]
    mask_arr[i, steps, ] <- observed[groups[[i]], , drop = FALSE]
    time_arr[i, steps, ] <- time[groups[[i]], , drop = FALSE]
  }
  first_rows <- vapply(groups, `[`, integer(1L), 1L)
  list(
    data = data,
    types = prep$types,
    loss = prep$loss,
    columns = prep$columns,
    rows = x,
    rows_mask = 1 * observed,
    rows_time = time[, 1L, drop = FALSE],
    ids = data.frame(
      site_id = as.character(data[[keys[["site_id"]]]][first_rows]),
      subject_id = names(groups),
      row.names = NULL,
      stringsAsFactors = FALSE
    ),
    x = x_arr,
    mask = mask_arr,
    time = time_arr,
    lengths = lengths
  )
}

#' Return model outputs to the data scale
#'
#' Reverses the standardization and the transformation, e.g.
#' `exp(z * scale + center) - offset` for `"log"`. Outputs of attributes
#' trained with the Poisson loss are log expected counts and become
#' expected counts. Outputs of binary attributes are logits and become
#' probabilities; outputs of nominal attributes become a probability per
#' level with the softmax.
#'
#' @param prep A `qtldeep_prep` object.
#' @param z Matrix of model outputs, one column per encoded column.
#' @return A data frame with one column per attribute: values on the data
#'   scale, ordinal rank scores, the probability of the second level of a
#'   binary attribute, or the most likely level of a nominal attribute,
#'   followed by its level probabilities `<attribute>_<level>`.
#' @keywords internal
prep_inverse <- function(prep, z) {
  x <- sweep(sweep(z, 2L, prep$scale, `*`), 2L, prep$center, `+`)
  colnames(x) <- names(prep$columns)
  out <- list()
  for (a in prep$attributes) {
    type <- prep$types[[a]]
    transform <- prep$transform[[a]]
    if (type == "binary") {
      out[[a]] <- stats::plogis(x[, a])
    } else if (type == "nominal") {
      level_columns <- names(prep$columns)[prep$columns == a]
      logits <- x[, level_columns, drop = FALSE]
      odds <- exp(logits - apply(logits, 1L, max))
      probability <- odds / rowSums(odds)
      out[[a]] <- factor(
        prep$levels[[a]][max.col(probability, ties.method = "first")],
        levels = prep$levels[[a]]
      )
      for (j in seq_along(level_columns)) {
        out[[level_columns[j]]] <- probability[, j]
      }
    } else if (prep$loss[[a]] == "poisson") {
      out[[a]] <- exp(x[, a])
    } else if (transform == "log") {
      out[[a]] <- exp(x[, a]) - prep$offset[[a]]
    } else if (transform == "sqrt") {
      out[[a]] <- pmax(x[, a], 0)^2
    } else {
      out[[a]] <- x[, a]
    }
  }
  data.frame(out, check.names = FALSE)
}

#' Transform encoded attribute values
#'
#' @param prep A `qtldeep_prep` object or a list with `attributes`,
#'   `transform` and `offset`.
#' @param x Matrix of encoded attribute values, see [encode_attributes()].
#' @return `x` with `"log"` attributes as `log(x + offset)` and `"sqrt"`
#'   attributes as `sqrt(x)`.
#' @keywords internal
transform_values <- function(prep, x) {
  logged <- prep$attributes[prep$transform == "log"]
  x[, logged] <- log(sweep(x[, logged, drop = FALSE], 2L,
                           prep$offset[logged], `+`))
  rooted <- prep$attributes[prep$transform == "sqrt"]
  x[, rooted] <- sqrt(x[, rooted])
  x
}

#' Transform and standardize encoded attribute values
#'
#' @param prep A `qtldeep_prep` object.
#' @param x Matrix of encoded attribute values, see [encode_attributes()].
#' @return The standardized matrix; missing values stay missing.
#' @keywords internal
prep_transform <- function(prep, x) {
  x <- transform_values(prep, x)
  sweep(sweep(x, 2L, prep$center, `-`), 2L, prep$scale, `/`)
}

#' Days since the first and since the previous visit
#'
#' @param time Visit dates or study days, ordered within participant.
#' @param subjects Participant of each visit.
#' @return A list with `since_first` and `since_previous`.
#' @keywords internal
prep_days <- function(time, subjects) {
  # Dates are counted in days, so dates and study days are handled alike.
  time <- as.numeric(time)
  list(
    since_first = time - stats::ave(time, subjects, FUN = min),
    since_previous = stats::ave(time, subjects,
                                FUN = function(t) c(0, diff(t)))
  )
}

#' Check data against the data requirements
#'
#' @inheritParams prep_fit
#' @param settings Settings of every attribute, see [resolve_settings()].
#' @return `data`, invisibly; errors name the offending participants and
#'   visits.
#' @keywords internal
check_prep_data <- function(data, keys, time, attributes, settings) {
  # See ADR-0009.
  stopifnot(is.data.frame(data))
  missing_cols <- setdiff(c(unname(keys), time, attributes), names(data))
  if (length(missing_cols) > 0L) {
    stop("The data is missing columns: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  numeric_attributes <- attributes[settings$type %in% numeric_types]
  not_numeric <- numeric_attributes[
    !vapply(data[numeric_attributes], is.numeric, logical(1L))]
  if (length(not_numeric) > 0L) {
    stop("Attributes must be numeric: ", paste(not_numeric, collapse = ", "),
         call. = FALSE)
  }
  subjects <- as.character(data[[keys[["subject_id"]]]])
  row_ids <- paste0(subjects, "/", data[[keys[["visit"]]]])
  stop_rows <- function(problem, rows) {
    if (any(rows)) {
      stop(problem, ": ", paste(utils::head(unique(row_ids[rows]), 5L),
                                collapse = ", "), call. = FALSE)
    }
  }
  stop_rows("Duplicated participant and visit", duplicated(row_ids))
  n_sites <- tapply(as.character(data[[keys[["site_id"]]]]), subjects,
                    function(s) length(unique(s)))
  stop_rows("Participants at more than one site",
            subjects %in% names(n_sites)[n_sites > 1L])
  time_values <- data[[time]]
  if (!is.numeric(time_values) && !inherits(time_values, "Date")) {
    stop("`", time, "` must be a date or a numeric study day.",
         call. = FALSE)
  }
  stop_rows("Missing visit date or study day", is.na(time_values))
  same_time <- duplicated(paste0(subjects, "/", as.numeric(time_values)))
  stop_rows("Visits of a participant on the same date or study day",
            same_time)
  non_negative <- attributes[non_negative_settings(settings)]
  negative <- rowSums(as.matrix(data[non_negative]) < 0, na.rm = TRUE) > 0L
  stop_rows("Negative values of attributes that must be non-negative",
            negative)
  stop_rows("Visits without any observed attribute",
            rowSums(!is.na(data[attributes])) == 0L)
  invisible(data)
}

#' @export
print.qtldeep_prep <- function(x, ...) {
  cat("Data preparation (qtldeep)\n")
  print_settings(x$settings)
  logged <- x$transform == "log"
  if (any(logged)) {
    cat("  log offsets:", paste0(x$attributes[logged], " = ",
                                 signif(x$offset[logged], 3),
                                 collapse = ", "), "\n")
  }
  for (a in names(x$levels)) {
    cat("  levels of ", a, ": ", paste(x$levels[[a]], collapse = ", "),
        "\n", sep = "")
  }
  cat("  time:", x$time, "| time scale:", x$time_scale, "days",
      "| max visits:", x$max_len, "\n")
  invisible(x)
}

#' @rdname qtldeep-classes
new_qtldeep_prep <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "qtldeep_prep")
}

#' @rdname qtldeep-classes
validate_qtldeep_prep <- function(x) {
  check_fields(x, c("attributes", "types", "transform", "loss", "settings",
                    "levels", "columns", "keys", "time", "offset", "center",
                    "scale", "fill", "time_scale", "max_len"),
               "qtldeep_prep")
  x
}
