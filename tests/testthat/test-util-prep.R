keys <- c(site_id = "site_id", subject_id = "subject_id", visit = "visit")

# Participant A: days 0, 3 and 5 (lab missing at day 3); participant B: days
# 0 and 5
make_prep_data <- function() {
  data.frame(
    site_id = "site01",
    subject_id = c("A", "A", "A", "B", "B"),
    visit = c(1, 2, 3, 1, 2),
    day = c(0, 3, 5, 0, 5),
    lab = c(10, NA, 14, 12, 16),
    alt = c(20, 30, 25, 40, 35)
  )
}

test_that("visits are ordered by study day, not by visit identifier (#10)", {
  # Strategy: one participant with three visits whose identifiers sort in a
  # different order than their study days. The prepared data must follow the
  # study days.

  # Visits listed out of order; the unscheduled visit took place between
  # baseline and week 2
  data <- data.frame(
    site_id = "site01",
    subject_id = "p001",
    visit = c("week2", "baseline", "unscheduled"),
    day = c(14, 0, 5),
    lab = c(3, 1, 2)
  )
  # Fit the preparation and apply it to the same data
  prep <- prep_fit(data, keys, time = "day", attributes = "lab")
  prepared <- prep_apply(prep, data)
  # Visit identifiers in prepared order
  visit_order <- prepared$data %>% pull(visit)
  # Baseline first, then the unscheduled visit, then week 2
  expect_equal(visit_order, c("baseline", "unscheduled", "week2"))
})

test_that("time inputs measure days since the first and the previous visit (#10)", {
  # Strategy: participant A has visits on days 0, 3 and 5. The longest
  # follow-up is 5 days, so time inputs are divided by 5: days since the
  # first visit 0, 3, 5 and days since the previous visit 0, 3, 2.

  # Participants A (days 0, 3, 5) and B (days 0, 5)
  data <- make_prep_data()
  # Fit the preparation and apply it to the same data
  prep <- prep_fit(data, keys, time = "day", attributes = c("lab", "alt"))
  prepared <- prep_apply(prep, data)

  # The time scale is the longest follow-up: 5 days
  expect_equal(prep$time_scale, 5)
  # Time inputs of participant A (rows: visits; columns: the two inputs)
  participant_a_time <- prepared$time[1, , ]
  # Days since the first visit, divided by 5
  expect_equal(participant_a_time[, 1], c(0, 3, 5) / 5)
  # Days since the previous visit, divided by 5
  expect_equal(participant_a_time[, 2], c(0, 3, 2) / 5)
})

test_that("missing values are filled with the study mean and marked in the mask (#10)", {
  # Strategy: the lab value of participant A at day 3 is missing, and
  # participant B has one visit less than A. The missing value must be 0
  # after standardization (the study mean) with mask 0; padding of B must
  # also have mask 0; all other values have mask 1.

  # Participants A (lab missing at day 3) and B (two visits)
  data <- make_prep_data()
  # Fit the preparation and apply it to the same data
  prep <- prep_fit(data, keys, time = "day", attributes = c("lab", "alt"))
  prepared <- prep_apply(prep, data)

  # The study mean is the mean of the observed lab values
  expect_equal(prep$center[["lab"]], mean(c(10, 14, 12, 16)))
  # Values of participant A: the missing value is 0, the study mean
  participant_a_lab <- prepared$x[1, , 1]
  expect_equal(participant_a_lab[2], 0)
  # Mask of participant A: only day 3 is not observed
  expect_equal(prepared$mask[1, , 1], c(1, 0, 1))
  # Mask of participant B: two visits, then padding
  expect_equal(prepared$mask[2, , 1], c(1, 1, 0))
  # Visits per participant
  expect_equal(prepared$lengths, c(3L, 2L))
})

test_that("skewed attributes are log-transformed and transformed back exactly (#10)", {
  # Strategy: a skewed attribute including a zero. The offset is half the
  # smallest positive value, the prepared values are the standardized
  # log(x + offset), and transforming them back gives the original values.

  # Skewed values with a zero
  data <- make_prep_data() %>%
    mutate(alt = c(0, 10, 40, 100, 20))
  # Fit with alt declared as skewed and apply to the same data
  prep <- prep_fit(data, keys, time = "day", attributes = "alt",
                   types = c(alt = "skewed"))
  prepared <- prep_apply(prep, data)

  # The offset is half the smallest positive value: 10 / 2
  expect_equal(prep$offset[["alt"]], 5)
  # Log-transformed values in prepared order (same as input order here)
  log_alt <- log(c(0, 10, 40, 100, 20) + 5)
  # Prepared values are the standardized log values
  expect_equal(prepared$rows[, 1], (log_alt - mean(log_alt)) / sd(log_alt))
  # Transforming back gives the original values
  back <- prep_inverse(prep, prepared$rows)
  expect_equal(back[, "alt"], c(0, 10, 40, 100, 20))
})

test_that("preparation learned on training data is reused unchanged on new data (#10)", {
  # Strategy: fit on training data, then apply to new data with larger
  # values. The new values must be standardized with the training mean and
  # standard deviation, not with their own.

  # Training data
  training <- make_prep_data()
  # New data: every lab value 100 higher
  new_data <- training %>%
    mutate(lab = lab + 100)
  # Fit on the training data and apply to the new data
  prep <- prep_fit(training, keys, time = "day",
                   attributes = c("lab", "alt"))
  prepared <- prep_apply(prep, new_data)

  # Training mean and standard deviation of lab
  training_mean <- mean(c(10, 14, 12, 16))
  training_sd <- sd(c(10, 14, 12, 16))
  # New lab values of participant A at day 0
  new_value <- 10 + 100
  # Standardized with the training parameters
  expect_equal(prepared$x[1, 1, 1], (new_value - training_mean) / training_sd)
})

test_that("input that breaks the data requirements is rejected (#10)", {
  # Strategy: start from valid data and break one requirement at a time.
  # Each must stop with an error naming the problem.

  # Valid data
  data <- make_prep_data()
  # Prepare data with lab and alt
  prepare <- function(data, types = NULL) {
    prep_fit(data, keys, time = "day", attributes = c("lab", "alt"),
             types = types)
  }

  # The same participant and visit twice
  duplicated_visit <- bind_rows(data, slice(data, 1))
  expect_error(prepare(duplicated_visit), "Duplicated participant and visit")
  # A participant at two sites
  two_sites <- data %>%
    mutate(site_id = if_else(subject_id == "A" & visit == 3, "site02",
                             site_id))
  expect_error(prepare(two_sites), "more than one site")
  # Two visits of a participant on the same day
  same_day <- data %>%
    mutate(day = if_else(subject_id == "A" & visit == 3, 3, day))
  expect_error(prepare(same_day), "same date or study day")
  # A negative value of a skewed attribute
  negative <- data %>%
    mutate(alt = if_else(subject_id == "B" & visit == 1, -1, alt))
  expect_error(prepare(negative, types = c(alt = "skewed")),
               "Negative values")
  # A visit without any observed attribute
  empty_visit <- data %>%
    mutate(alt = if_else(subject_id == "A" & visit == 2, NA_real_, alt))
  expect_error(prepare(empty_visit), "without any observed attribute")
  # A skewed attribute that is not numeric
  categorical_alt <- data %>%
    mutate(alt = alt > 15)
  expect_error(prepare(categorical_alt, types = c(alt = "skewed")),
               "Numeric types need a numeric column")
})

test_that("preparation checks columns, types and time", {
  data <- make_prep_data()
  expect_error(prep_fit(data, keys, "day", c("lab", "nope")),
               "missing columns: nope")
  expect_error(prep_fit(mutate(data, lab = as.Date("2026-01-01") + day),
                        keys, "day", "lab"),
               "must be numeric, logical, factor or character: lab")
  expect_error(prep_fit(data, keys, "day", "lab", types = c(nope = "skewed")),
               "not modelled: nope")
  expect_error(prep_fit(data, keys, "day", "lab", types = TRUE),
               "character vector named by attribute")
  expect_error(prep_fit(mutate(data, day = as.character(day)), keys, "day",
                        "lab"), "must be a date or a numeric study day")
  expect_error(prep_fit(mutate(data, day = if_else(visit == 1, NA, day)),
                        keys, "day", "lab"), "Missing visit date")
  expect_error(prep_fit(mutate(data, alt = 0), keys, "day", "alt",
                        types = c(alt = "skewed")), "no positive values")
})

test_that("dates are counted in days", {
  data <- make_prep_data() %>%
    mutate(date = as.Date("2026-01-01") + day)
  prep_date <- prep_fit(data, keys, "date", c("lab", "alt"))
  prep_day <- prep_fit(data, keys, "day", c("lab", "alt"))
  expect_equal(prep_apply(prep_date, data)$time,
               prep_apply(prep_day, data)$time)
})

test_that("preparation prints and validates", {
  data <- make_prep_data()
  prep <- prep_fit(data, keys, "day", c("lab", "alt"),
                   types = c(alt = "skewed"))
  expect_output(print(prep), "alt +skewed +log")
  expect_output(print(prep), "log offsets: alt = 10")
  prep_continuous <- prep_fit(data, keys, "day", "alt")
  expect_false(any(grepl("log offsets",
                         capture.output(print(prep_continuous)))))
  prep$scale <- NULL
  expect_error(validate_qtldeep_prep(prep), "missing: scale")
})

test_that("counts keep their scale for the Poisson loss and square roots are reversed", {
  data <- make_prep_data() %>%
    mutate(n_ae = c(0, 1, 4, 2, 9))
  prep <- prep_fit(data, keys, "day", c("lab", "n_ae"),
                   types = c(n_ae = "count"))
  prepared <- prep_apply(prep, data)
  expect_equal(prepared$rows[, "n_ae"], c(0, 1, 4, 2, 9))
  outputs <- prepared$rows
  outputs[, "n_ae"] <- log(c(1, 2, 3, 4, 5))
  back <- prep_inverse(prep, outputs)
  expect_equal(back %>% pull(n_ae), c(1, 2, 3, 4, 5))

  prep_sqrt <- prep_fit(data, keys, "day", c("lab", "n_ae"),
                        types = c(n_ae = "count"),
                        transform = c(n_ae = "sqrt"),
                        residuals = c(n_ae = "sd"),
                        loss = c(n_ae = "huber"))
  prepared_sqrt <- prep_apply(prep_sqrt, data)
  root <- sqrt(c(0, 1, 4, 2, 9))
  expect_equal(prepared_sqrt$rows[, "n_ae"], (root - mean(root)) / sd(root))
  back_sqrt <- prep_inverse(prep_sqrt, prepared_sqrt$rows)
  expect_equal(back_sqrt %>% pull(n_ae), c(0, 1, 4, 2, 9))
  negative <- data %>% mutate(n_ae = -1)
  expect_error(prep_fit(negative, keys, "day", c("lab", "n_ae"),
                        types = c(n_ae = "count")),
               "must be non-negative")
})

test_that("nominal attributes with more levels than the limit are rejected (#18)", {
  # Strategy: a nominal attribute with eight levels. With the default limit
  # of seven levels the preparation stops; with the limit raised to eight
  # it gives one column per level.

  # A category with eight levels, five of them used
  eight_levels <- letters[1:8]
  data <- make_prep_data() %>%
    mutate(category = factor(eight_levels[1:5], levels = eight_levels))

  # The default limit of seven levels stops the preparation
  expect_error(prep_fit(data, keys, "day", c("lab", "category")),
               "more than 7 levels: category \\(8\\)")
  # A limit of eight levels accepts the category; each level has at most
  # one participant, which gives a warning
  expect_warning(
    prep <- prep_fit(data, keys, "day", c("lab", "category"),
                     max_levels = 8),
    "fewer than 10 participants"
  )
  # lab has one column, the category one per level
  expect_equal(names(prep$columns),
               c("lab", paste0("category_", eight_levels)))
})

test_that("categorical attributes are prepared as indicators filled with their training share", {
  data <- make_prep_data() %>%
    mutate(
      dose_reduced = c(FALSE, TRUE, NA, FALSE, FALSE),
      status = factor(c("ok", "late", "ok", "missed", NA)),
      grade = factor(c("mild", "severe", "mild", "moderate", "mild"),
                     levels = c("mild", "moderate", "severe"),
                     ordered = TRUE)
    )
  attributes <- c("lab", "dose_reduced", "status", "grade")
  expect_warning(prep <- prep_fit(data, keys, "day", attributes),
                 "fewer than 10 participants")
  expect_equal(prep$types, c(lab = "continuous", dose_reduced = "binary",
                             status = "nominal", grade = "ordinal"))
  expect_output(print(prep), "levels of status: late, missed, ok")
  prepared <- prep_apply(prep, data)
  b_visit2 <- prepared$data %>%
    mutate(row = row_number()) %>%
    filter(subject_id == "B", visit == 2) %>%
    pull(row)
  expect_equal(prepared$rows[b_visit2, c("status_late", "status_missed",
                                         "status_ok")],
               c(status_late = 0.25, status_missed = 0.25, status_ok = 0.5))
  expect_equal(prepared$rows_mask[b_visit2, "status_ok"], c(status_ok = 0))
  expect_equal(prepared$rows[, "dose_reduced"], c(0, 1, 0.25, 0, 0))
  grade_ranks <- c(1, 3, 1, 2, 1)
  expect_equal(prepared$rows[, "grade"],
               (grade_ranks - mean(grade_ranks)) / sd(grade_ranks))

  logits <- matrix(0, nrow(data), ncol(prepared$rows),
                   dimnames = list(NULL, names(prep$columns)))
  logits[, "status_missed"] <- log(2)
  back <- prep_inverse(prep, logits)
  expect_equal(back %>% pull(dose_reduced), rep(0.5, nrow(data)))
  expect_equal(back %>% pull(status_missed), rep(0.5, nrow(data)))
  expect_equal(as.character(back %>% pull(status)), rep("missed", 5L))

  new_status <- data %>% mutate(status = factor("cancelled"))
  expect_error(prep_apply(prep, new_status), "unknown levels: cancelled")
  numeric_lab <- data %>% mutate(lab = as.character(lab))
  expect_error(prep_apply(prep, numeric_lab), "must be numeric: lab")
  expect_error(prep_fit(data, keys, "day", c("lab", "status"),
                        max_levels = 2), "at least 3")
  one_level <- data %>% mutate(status = factor("ok"))
  expect_error(prep_fit(one_level, keys, "day", c("lab", "status")),
               "needs at least two levels")
  clash <- data %>% mutate(status_ok = 1)
  expect_error(prep_fit(clash, keys, "day", c("lab", "status")),
               "clash with data columns: status_ok")
})

# Twelve sites of five participants with two visits each; country is DE at
# sites 1 to 4, FR at sites 5 to 8 and NL at sites 9 to 12
make_covariate_data <- function() {
  set.seed(31)
  participants <- data.frame(site_number = rep(1:12, each = 5)) %>%
    mutate(
      site_id = sprintf("site%02d", site_number),
      subject_id = sprintf("p%03d", row_number()),
      country = case_when(site_number <= 4 ~ "DE",
                          site_number <= 8 ~ "FR",
                          TRUE ~ "NL"),
      age = 30 + row_number()
    ) %>%
    select(-site_number)
  participants %>%
    cross_join(data.frame(visit = 1:2)) %>%
    mutate(day = (visit - 1) * 7, lab = rnorm(n(), 100, 10))
}

test_that("a covariate level at a single site stops the fit; levels at few sites or of few participants give a warning (#31)", {
  # Strategy: every country starts at four sites with 20 participants. One
  # site moved to its own country must stop the fit, because the country
  # would identify that site. Two sites moved to a new country, or five
  # participants in their own age group, must give a warning.

  # Every country at four sites
  data <- make_covariate_data()
  # These levels pass the checks
  expect_no_warning(prep_fit(data, keys, "day", "lab",
                             covariates = "country"))

  # site12 alone in IT: the error names the level and its site
  one_site <- data %>%
    mutate(country = if_else(site_id == "site12", "IT", country))
  expect_error(prep_fit(one_site, keys, "day", "lab", covariates = "country"),
               "single site: country = IT \\(site site12\\)")

  # site04 and site08 in IT: a warning for two sites
  two_sites <- data %>%
    mutate(country = if_else(site_id %in% c("site04", "site08"), "IT",
                             country))
  expect_warning(prep_fit(two_sites, keys, "day", "lab",
                          covariates = "country"),
                 "fewer than 3 sites: country = IT \\(2 sites\\)")

  # Five participants at three sites in the oldest age group
  oldest <- c("p001", "p002", "p011", "p021", "p022")
  few_participants <- data %>%
    mutate(age_group = if_else(subject_id %in% oldest, "80+", "under 80"))
  # A warning for five participants
  expect_warning(prep_fit(few_participants, keys, "day", "lab",
                          covariates = "age_group"),
                 "fewer than 10 participants: age_group = 80\\+ \\(n = 5\\)")
})

test_that("attribute levels of few participants give a warning, wherever they occur (#31)", {
  # Strategy: three participants of one site are late for a visit. The
  # level late must give the same warning as a rare covariate level, but no
  # error for being found at a single site: for an attribute, that is a
  # finding to score, not a data problem.

  # Visits of p001, p002 and p003, all at site01, are late
  data <- make_covariate_data() %>%
    mutate(status = if_else(subject_id %in% c("p001", "p002", "p003") &
                              visit == 2, "late", "on time"))
  # A warning, no error
  expect_warning(prep_fit(data, keys, "day", c("lab", "status")),
                 "Attribute levels with fewer than 10 participants: status = late \\(n = 3\\)")
})

test_that("covariates must be constant within each participant, complete and no attribute (#31)", {
  # Strategy: break one requirement at a time. Each must stop with an error
  # naming the problem.

  # Valid data
  data <- make_covariate_data()

  # p001 moves to FR at the second visit
  varying <- data %>%
    mutate(country = if_else(subject_id == "p001" & visit == 2, "FR",
                             country))
  expect_error(prep_fit(varying, keys, "day", "lab", covariates = "country"),
               "`country` varies within participants: p001")
  # The country of p001 is unknown
  missing_country <- data %>%
    mutate(country = if_else(subject_id == "p001", NA, country))
  expect_error(prep_fit(missing_country, keys, "day", "lab",
                        covariates = "country"),
               "Missing values of covariates: p001")
  # lab cannot be both an attribute and a covariate
  expect_error(prep_fit(data, keys, "day", "lab", covariates = "lab"),
               "other than the attributes, identifiers and time: lab")
})

test_that("covariate levels not seen in training give a warning and no covariate effect (#31)", {
  # Strategy: fit on data from DE, FR and NL, then apply to new data in
  # which p001 comes from ES. A warning must name the new level, and all
  # country indicators of p001 must be 0.

  # Training data and preparation
  data <- make_covariate_data()
  prep <- prep_fit(data, keys, "day", "lab", covariates = "country")
  # New data: p001 comes from ES
  new_data <- data %>%
    mutate(country = if_else(subject_id == "p001", "ES", country))
  # The warning names the new level
  expect_warning(prepared <- prep_apply(prep, new_data),
                 "not seen in training: country = ES")
  # Covariates of p001, one value per country indicator
  p001_covariates <- as.data.frame(prepared$covariates) %>%
    mutate(subject_id = prepared$ids$subject_id) %>%
    filter(subject_id == "p001") %>%
    select(-subject_id)
  # p001 gets no country effect
  expect_equal(unlist(p001_covariates),
               c(country_DE = 0, country_FR = 0, country_NL = 0))
})

test_that("covariates are encoded once per participant and visit", {
  data <- make_covariate_data() %>%
    mutate(over_50 = age > 50,
           size = factor(if_else(age > 60, "large", "small"),
                         levels = c("small", "large"), ordered = TRUE))
  prep <- prep_fit(data, keys, "day", "lab",
                   covariates = c("country", "age", "over_50", "size"))
  expect_equal(prep$covariate_types,
               c(country = "nominal", age = "continuous",
                 over_50 = "binary", size = "ordinal"))
  expect_output(print(prep), paste0("covariates: country \\(nominal, 3 ",
                                    "levels\\), age \\(continuous\\)"))
  prepared <- prep_apply(prep, data)
  expect_equal(dim(prepared$covariates), c(60L, 6L))
  expect_equal(nrow(prepared$rows_covariates), nrow(data))
  ages <- 30 + 1:60
  expect_equal(unname(prepared$covariates[, "age"]),
               (ages - mean(ages)) / sd(ages))
  expect_equal(unname(prepared$covariates[, "over_50"]), 1 * (ages > 50))
  new_data <- data %>% mutate(over_50 = NA)
  expect_error(prep_apply(prep, new_data), "Missing values of covariates")
  expect_equal(prep_apply(prep_fit(data, keys, "day", "lab"), data)$covariates,
               matrix(0, 60L, 0L))
  expect_error(prep_fit(data, keys, "day", "lab", covariates = 1),
               "must be column names")
})
