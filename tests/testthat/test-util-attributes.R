test_that("categorical attributes are typed and encoded from their column (#18)", {
  # Strategy: one column of each kind. Logical and two-level columns become
  # binary with the second level (or TRUE) coded 1, ordered factors their
  # rank 1 to k, and other factors one indicator per level.

  # A numeric, a logical, a two-level character, an ordered and a nominal
  # attribute for three visits
  data <- data.frame(
    lab = c(1.5, 2.5, 3.5),
    dose_reduced = c(FALSE, TRUE, NA),
    sex = c("F", "M", "F"),
    grade = factor(c("mild", "severe", "moderate"),
                   levels = c("mild", "moderate", "severe"), ordered = TRUE),
    status = factor(c("ok", "late", "missed"),
                    levels = c("ok", "late", "missed"))
  )
  # Data types derived from the columns
  kinds <- attribute_kinds(data, names(data))
  types <- kinds$types
  levels <- kinds$levels
  # Each column has its kind
  expect_equal(types, c(lab = "continuous", dose_reduced = "binary",
                        sex = "binary", grade = "ordinal",
                        status = "nominal"))
  # Encoded values
  encoded <- encode_attributes(data, types, levels)

  # TRUE is 1, FALSE 0, a missing value stays missing
  expect_equal(encoded[, "dose_reduced"], c(0, 1, NA))
  # The second level of sex (M) is 1
  expect_equal(encoded[, "sex"], c(0, 1, 0))
  # Grades are their rank: mild 1, moderate 2, severe 3
  expect_equal(encoded[, "grade"], c(1, 3, 2))
  # status has one indicator column per level
  expect_equal(colnames(encoded),
               c("lab", "dose_reduced", "sex", "grade", "status_ok",
                 "status_late", "status_missed"))
  # The second visit is late
  expect_equal(encoded[, "status_late"], c(0, 1, 0))
})

test_that("attribute types are checked", {
  data <- data.frame(lab = 1:3, alt = c(10, 20, 30),
                     day = as.Date("2026-01-01") + 0:2,
                     sex = c("F", "M", "F"))
  expect_error(attribute_kinds(data, "nope"), "missing columns: nope")
  expect_error(attribute_kinds(data, "day"),
               "numeric, logical, factor or character: day")
  expect_error(attribute_kinds(data, "sex", types = c(sex = "skewed")),
               "Numeric types need a numeric column: sex")
  expect_equal(attribute_kinds(data, c("lab", "alt"),
                               types = c(alt = "skewed"))$types,
               c(lab = "continuous", alt = "skewed"))
})
