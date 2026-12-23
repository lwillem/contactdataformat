test_that("R07: missing values only as NA, no placeholder codes", {
  tables <- valid_survey()

  tokens <- tables
  tokens$contact$cnt_gender[1:3] <- c("N/A", "null", "-")
  report <- check_survey(tokens)
  expect_hit(report, "R07")
  expect_equal(only_rule(report, "R07")$n_fail[1], 3)

  placeholder <- tables
  placeholder$hh$hh_size[1] <- 999L
  placeholder$contact$duration_exact[1] <- -99
  expect_hit(check_survey(placeholder), "R07", "error")
  report <- check_survey(placeholder, existing = TRUE)
  expect_hit(report, "R07", "warning")
  expect_false("R07" %in% hits(report, "error"))

  extra <- tables
  extra$participant_extra$bmi <- c(-999, rep(22.5, nrow(tables$participant) - 1))
  expect_hit(check_survey(extra), "R07", "error")

  extra_token <- tables
  extra_token$participant_extra$smoker <- "NaN"
  expect_hit(check_survey(extra_token), "R07")
})

test_that("R08: column types and mandatory values", {
  tables <- valid_survey()

  boolean <- tables
  boolean$contact$phys_contact <- ifelse(boolean$contact$phys_contact, "Y", "N")
  boolean$contact$cnt_home <- ifelse(boolean$contact$cnt_home, "yes", "no")
  # integer 0/1 is not allowed either: an error with its own message
  boolean$contact$cnt_work <- ifelse(boolean$contact$cnt_work, 1L, 0L)
  report <- check_survey(boolean)
  expect_hit(report, "R08")
  expect_msg(report, "R08", "TRUE or FALSE")
  errors <- only_rule(report, "R08")
  expect_setequal(errors$column[errors$severity == "error"],
                  c("phys_contact", "cnt_home", "cnt_work"))
  expect_msg(report, "R08", "Legacy boolean")
  expect_false("warning" %in% errors$severity)

  integer <- tables
  integer$participant$part_age_exact[1] <- 3.5
  integer$hh$hh_size <- as.character(integer$hh$hh_size)
  integer$hh$hh_size[2] <- "three"
  report <- check_survey(integer)
  expect_setequal(only_rule(report, "R08")$column, c("part_age_exact", "hh_size"))

  date <- tables
  date$sday$sday_id[1] <- "2011-01-10"  # ISO with separators is not YYYYMMDD
  expect_hit(check_survey(date), "R12")

  missing_key <- tables
  missing_key$hh$country[2] <- NA
  report <- check_survey(missing_key)
  expect_hit(report, "R08")
  expect_msg(report, "R08", "not allowed")
})

test_that("R09: enumerations and ranges", {
  tables <- valid_survey()

  gender <- tables
  gender$participant$part_gender[1] <- "X"
  gender$contact$cnt_gender[1] <- "Male"
  report <- check_survey(gender)
  expect_setequal(only_rule(report, "R09")$column, c("part_gender", "cnt_gender"))

  country <- tables
  # text instead of a code (several countries, a region) is a warning
  country$hh$country[1] <- "XX"
  expect_hit(check_survey(country), "R09", "warning")
  expect_false("R09" %in% hits(check_survey(country), "error"))
  expect_msg(check_survey(country), "R09", "several countries or a region")
  country$hh$country[1] <- "multiple countries"
  expect_hit(check_survey(country), "R09", "warning")
  # country is required: NA (missing or the literal string) is an error
  country$hh$country[1] <- NA
  expect_hit(check_survey(country), "R08", "error")
  expect_msg(check_survey(country), "R08", "Namibia is written NAM")
  country$hh$country[1] <- "NA"
  expect_hit(check_survey(country), "R09", "error")
  expect_msg(check_survey(country), "R09", "never NA")
  ok <- tables
  ok$hh$country[1] <- "NO"
  expect_clean(check_survey(ok))
  # Namibia: the alpha-3 code NAM is allowed; other alpha-3 codes are text
  ok$hh$country[1] <- "NAM"
  expect_clean(check_survey(ok))
  ok$hh$country[1] <- "BEL"
  expect_hit(check_survey(ok), "R09", "warning")

  range <- tables
  range$sday$dayofweek[1] <- 7L
  range$sday$month[2] <- 13L
  report <- check_survey(range)
  expect_setequal(only_rule(report, "R09")$column, c("dayofweek", "month"))
  hh0 <- tables
  hh0$hh$hh_size[1] <- 0L
  expect_hit(check_survey(hh0), "R09")
})

test_that("R10: age encoding", {
  tables <- valid_survey()

  both <- tables
  both$participant$part_age_est_min[1] <- 20L
  both$participant$part_age_est_max[1] <- 29L
  both$participant$part_age_exact[1] <- 25L
  report <- check_survey(both)
  expect_hit(report, "R10")
  expect_msg(report, "R10", "never both")

  reversed <- tables
  reversed$contact$cnt_age_exact[2] <- NA
  reversed$contact$cnt_age_est_min[2] <- 40L
  reversed$contact$cnt_age_est_max[2] <- 30L
  expect_msg(check_survey(reversed), "R10", "larger than")

  range <- tables
  range$participant$part_age_exact[3] <- 130L
  range$contact$cnt_age_exact[1] <- -1L
  report <- check_survey(range)
  expect_setequal(only_rule(report, "R10")$column, c("part_age_exact", "cnt_age_exact"))
})

test_that("R10: an open-ended age category needs a chosen bound", {
  no_upper <- valid_survey()
  no_upper$participant$part_age_exact[1] <- NA
  no_upper$participant$part_age_est_min[1] <- 65L
  no_upper$participant$part_age_est_max[1] <- NA
  report <- check_survey(no_upper)
  found <- only_rule(report, "R10")
  expect_identical(found$severity, "error")
  expect_identical(found$column, "part_age_est_max")
  expect_msg(report, "R10", "open-ended category")

  no_lower <- valid_survey()
  no_lower$contact$cnt_age_exact[2] <- NA
  no_lower$contact$cnt_age_est_min[2] <- NA
  no_lower$contact$cnt_age_est_max[2] <- 12L
  found <- only_rule(check_survey(no_lower), "R10")
  expect_identical(found$column, "cnt_age_est_min")

  # closed with a number
  closed <- no_upper
  closed$participant$part_age_est_max[1] <- 100L
  expect_clean(check_survey(closed))

  # published datasets are not asked to change
  report <- check_survey(no_upper, existing = TRUE)
  expect_false(any(only_rule(report, "R10")$severity == "error"))

  # a schema setting
  schema <- read_schema()
  schema$options$allow_open_age_interval <- TRUE
  expect_clean(check_survey(no_upper, schema = schema))
})

test_that("dayofweek is a code variable from 0 to 6", {
  text <- valid_survey()
  text$sday$dayofweek <- as.character(text$sday$dayofweek)
  text$sday$dayofweek[1] <- "Monday"
  expect_identical(only_rule(check_survey(text), "R09")$column, "dayofweek")

  typed <- valid_survey()
  row <- typed$dictionary$variable == "dayofweek"
  expect_identical(typed$dictionary$type[row], "code")
  typed$dictionary$type[row] <- "integer"
  found <- only_rule(check_survey(typed), "R15")
  expect_identical(found$column, "dayofweek")
  expect_identical(found$severity, "warning")

  # every code in the data is listed in `values`
  unlisted <- valid_survey()
  unlisted$dictionary$values[row] <- "0-6"
  found <- only_rule(check_survey(unlisted), "R14")
  expect_identical(found$column, "dayofweek")
  expect_identical(found$severity, "error")
})

test_that("R11: share of missing ages is a warning", {
  tables <- valid_survey()
  tables$participant$part_age_exact[1:6] <- NA
  tables$participant$part_age_est_min[1:6] <- NA
  tables$participant$part_age_est_max[1:6] <- NA
  report <- check_survey(tables)
  expect_hit(report, "R11", "warning")
  expect_true(report$passed)

  contacts <- valid_survey()
  contacts$contact$cnt_age_exact <- NA
  contacts$contact$cnt_age_est_min <- NA
  contacts$contact$cnt_age_est_max <- NA
  expect_hit(check_survey(contacts), "R11", "warning")
})

test_that("R12: survey day consistency", {
  tables <- valid_survey()

  invalid <- tables
  invalid$sday$sday_id[1] <- "20110231"  # eight digits but not a calendar date
  expect_hit(check_survey(invalid), "R12")

  mismatch <- tables
  mismatch$sday$day[2] <- mismatch$sday$day[2] %% 28 + 1L
  mismatch$sday$year[3] <- 2012L
  report <- check_survey(mismatch)
  expect_setequal(only_rule(report, "R12")$column, c("day", "year"))
  expect_true(all(only_rule(report, "R12")$severity == "error"))

  weekday <- tables
  weekday$sday$dayofweek[1] <- (weekday$sday$dayofweek[1] + 1L) %% 7L
  # the columns must be consistent with sday_id
  expect_hit(check_survey(weekday), "R12", "error")
  report <- check_survey(weekday, existing = TRUE)
  expect_hit(report, "R12", "warning")
  expect_true(report$passed)
})

test_that("R13: location logic", {
  tables <- valid_survey()
  loc <- c("cnt_home", "cnt_work", "cnt_school", "cnt_transport",
           "cnt_leisure", "cnt_otherplace")

  all_false <- tables
  all_false$contact[1, loc] <- FALSE
  report <- check_survey(all_false)
  expect_hit(report, "R13")
  expect_equal(only_rule(report, "R13")$n_fail, 1)

  unknown_partial <- tables
  unknown_partial$contact[2, loc] <- NA
  unknown_partial$contact$cnt_home[2] <- FALSE
  expect_hit(check_survey(unknown_partial), "R13")

  all_na <- tables
  all_na$contact[3, loc] <- NA
  expect_clean(check_survey(all_na))

  multiple <- tables
  multiple$contact[4, c("cnt_home", "cnt_leisure")] <- TRUE
  expect_clean(check_survey(multiple))
})

test_that("R14: category codes are documented", {
  tables <- valid_survey()

  undocumented <- tables
  undocumented$contact$frequency_multi[1] <- 7L
  report <- check_survey(undocumented)
  expect_hit(report, "R14")
  expect_hit(report, "R14", "note")

  nodoc <- tables
  nodoc$dictionary$values[nodoc$dictionary$variable == "duration_multi"] <- NA
  expect_msg(check_survey(nodoc), "R14", "mapping")

  own_scheme <- tables
  own_scheme$contact$duration_multi[1] <- 6L
  own_scheme$dictionary$values[own_scheme$dictionary$variable == "duration_multi"] <-
    "1: a, 2: b, 3: c, 4: d, 5: e, 6: f"
  report <- check_survey(own_scheme)
  expect_false("R14" %in% hits(report, "error"))
  expect_hit(report, "R14", "note")
})

test_that("parse_codes understands common dictionary notations", {
  expect_equal(parse_codes("1 = daily; 2 = weekly"), c("1", "2"))
  expect_equal(parse_codes("1: daily, 2: weekly, 3: monthly"),
               c("1", "2", "3"))
  expect_equal(parse_codes("0=no\n1=yes"), c("0", "1"))
  expect_equal(parse_codes("1 = a 2 = b 3 = c"), c("1", "2", "3"))
  expect_equal(parse_codes("0:no 1:yes"), c("0", "1"))
  expect_equal(parse_codes("-1: none 1 : age<=12y, 2 : age>12y"),
               c("-1", "1", "2"))
  expect_equal(parse_codes("'1' = a '2' = b"), c("1", "2"))
  expect_equal(parse_codes("1 = before 12:00; 2 = 1-2 times"), c("1", "2"))
  expect_equal(parse_codes("free text"), character())
  expect_equal(parse_codes(NA), character())
})

# Optional sday$holiday ---------------------------------------------------------

test_that("holiday is optional in the survey-day file", {
  without <- valid_survey()
  expect_false("holiday" %in% names(without$sday))
  expect_clean(check_survey(without))

  with <- example_survey(with_holiday = TRUE)
  expect_true("holiday" %in% names(with$sday))
  report <- check_survey(with)
  expect_clean(report)
  # the definition must be documented: manual checklist item
  expect_msg(report, "R25", "holiday")
  expect_false(any(grepl("holiday", only_rule(check_survey(without), "R25")$message)))
})

test_that("holiday accepts TRUE/FALSE and NA; 0/1 is an error", {
  tables <- example_survey(with_holiday = TRUE)
  tables$sday$holiday[1:3] <- NA
  # NA is allowed (format), but with a known date it is a content warning (R47)
  report <- check_survey(tables)
  expect_true(report$passed)
  expect_hit(report, "R47", "warning")
  tables$sday$holiday <- as.integer(tables$sday$holiday)
  report <- check_survey(tables)
  expect_hit(report, "R08", "error")
  expect_equal(report$status, "MANDATORY UPDATES NEEDED")
})

test_that("holiday with text codes is an error", {
  tables <- example_survey(with_holiday = TRUE)
  tables$sday$holiday <- ifelse(tables$sday$holiday, "Y", "N")
  report <- check_survey(tables)
  expect_hit(report, "R08")
  expect_equal(only_rule(report, "R08")$column[1], "holiday")
  expect_msg(report, "R08", "TRUE or FALSE")
})

test_that("holiday as quoted digits is the legacy form and an error", {
  tables <- example_survey(with_holiday = TRUE)
  tables$sday$holiday <- as.integer(tables$sday$holiday)
  dir <- survey_dir(tables)
  file <- file.path(dir, "DOE_2012_BELGIUM_sday.csv")
  lines <- readLines(file)
  header <- strsplit(lines[1], ",")[[1]]
  pos <- match("holiday", header)
  body <- lapply(strsplit(lines[-1], ","), function(f) {
    if (f[pos] != "NA") f[pos] <- paste0("\"", f[pos], "\"")
    paste(f, collapse = ",")
  })
  writeLines(c(lines[1], unlist(body)), file)
  report <- check_contact_data(dir, quiet = TRUE)
  expect_hit(report, "R08", "error")
  expect_equal(report$status, "MANDATORY UPDATES NEEDED")
  expect_msg(report, "R08", "Legacy boolean")

  # unquoted digits are the same legacy form; TRUE/FALSE is clean
  unquoted <- survey_dir(tables)
  expect_hit(check_contact_data(unquoted, quiet = TRUE), "R08", "error")
  tables$sday$holiday <- as.logical(tables$sday$holiday)
  expect_clean(check_contact_data(survey_dir(tables), quiet = TRUE))
})

test_that("holiday values in files: TRUE/FALSE pass on disk", {
  dir <- survey_dir(example_survey(with_holiday = TRUE))
  expect_clean(check_contact_data(dir, quiet = TRUE))
})

test_that("dictionary headers of the Zenodo template are understood", {
  expect_equal(canonical_field(c("Data repository name", "Variable label",
                                 "Variable Type", "Value labels")),
               c("variable", "description", "type", "values"))
  expect_equal(dictionary_type_class("String of 2 chars"), "string")
  expect_equal(dictionary_type_class("string (including part_id)"), "string")
  expect_equal(dictionary_type_class("Integer"), "integer")
  expect_equal(dictionary_type_class("floating point"), "numeric")
  # non-breaking space before the colon
  expect_equal(parse_codes("1 : age<=12y\n2 : age>12y"), c("1", "2"))
})

test_that("value labels on continuation rows are folded into the variable", {
  dict <- data.frame(
    file = "contact_common",
    variable = c("frequency_multi", NA, NA, "phys_contact"),
    description = c("Frequency", NA, NA, "Physical"),
    type = c("Integer", NA, NA, "Boolean"),
    values = c("1: daily", "2: weekly", "3: monthly", NA),
    stringsAsFactors = FALSE
  )
  norm <- normalise_dictionary(dict, NA_character_, read_schema())$data
  expect_equal(norm$variable, c("frequency_multi", "phys_contact"))
  expect_equal(parse_codes(norm$values[1]), c("1", "2", "3"))
})

# Optional sday$wave ------------------------------------------------------------

test_that("wave is an optional column of the survey-day file", {
  without <- valid_survey()
  expect_false("wave" %in% names(without$sday))
  expect_clean(check_survey(without))

  with <- valid_survey()
  with$sday$wave <- rep(c("W1", "W2"), length.out = nrow(with$sday))
  with <- redocument(with)
  report <- check_survey(with)
  # accepted in the survey-day file: no "not in the specification" error
  expect_false(any(grepl("wave", only_rule(report, "R05")$message)))
  expect_true("R25" %in% hits(report, "manual"))
  expect_msg(report, "R25", "wave")

  # wave is a survey-day variable: it must not be in an extra file
  extra <- valid_survey()
  extra$participant_extra$wave <- "W1"
  report <- check_survey(redocument(extra))
  expect_hit(report, "R06", "error")
  expect_msg(report, "R06", "variables of a common file")
})

test_that("R07: missing tokens are matched case-insensitively", {
  tables <- valid_survey()
  tables$participant$part_gender[1] <- "UNKNOWN"
  tables$participant$part_gender[2] <- " Null "
  report <- check_survey(tables)
  expect_hit(report, "R07", "error")
  expect_msg(report, "R07", "UNKNOWN")
})

test_that("R10: an interval with equal bounds is empty (upper bound exclusive)", {
  tables <- valid_survey()
  tables$contact$cnt_age_exact[2] <- NA
  tables$contact$cnt_age_est_min[2] <- 40L
  tables$contact$cnt_age_est_max[2] <- 40L
  report <- check_survey(tables)
  expect_hit(report, "R10", "warning")
  expect_false("R10" %in% hits(report, "error"))
  expect_msg(report, "R10", "empty")
})

test_that("hh_size accepts counts, N+ and nursing home", {
  tables <- valid_survey()
  tables$hh$hh_size <- as.character(tables$hh$hh_size)
  tables$hh$hh_size[1:3] <- c("5+", "nursing home", "12")
  tables$dictionary$type[tables$dictionary$variable == "hh_size"] <- "string"
  report <- check_survey(tables)
  expect_false("R08" %in% hits(report, "error"))
  expect_false("R19" %in% hits(report))

  tables$hh$hh_size[4] <- "many"
  tables$hh$hh_size[5] <- "5 +"
  report <- check_survey(tables)
  expect_hit(report, "R08")
  expect_msg(report, "R08", "nursing home")

  tables$hh$hh_size[4:5] <- c("99", "3")
  expect_hit(check_survey(tables), "R07", "error")
})
