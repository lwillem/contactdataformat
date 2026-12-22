# Which files are read, and that nothing is left unchecked or counted twice

rename <- function(dir, from, to) {
  file.rename(file.path(dir, paste0("DOE_2012_BELGIUM_", from)),
              file.path(dir, paste0("DOE_2012_BELGIUM_", to)))
}

test_that("household_common is read and reported as wrongly named", {
  tables <- valid_survey()
  tables$hh$country[1] <- NA
  dir <- survey_dir(tables)
  rename(dir, "hh_common.csv", "household_common.csv")
  report <- check_contact_data(dir, quiet = TRUE)
  expect_msg(report, "R01", "must be named `DOE_2012_BELGIUM_hh_common.csv`")
  expect_equal(only_rule(report, "R01")$severity, "warning")
  # its content is checked
  expect_hit(report, "R08")
  expect_false("R34" %in% hits(report))
})

test_that("a plural file name is checked and reported as a warning", {
  tables <- valid_survey()
  tables$contact$cnt_gender[1] <- "X"
  dir <- survey_dir(tables)
  rename(dir, "contact_common.csv", "contacts_common.csv")
  report <- check_contact_data(dir, quiet = TRUE)
  expect_equal(only_rule(report, "R01")$severity, "warning")
  expect_hit(report, "R09")
})

test_that("every NAMETAG with participant and contact files is checked", {
  dir <- survey_dir()
  second <- valid_survey()
  second$contact$cnt_gender[1] <- "X"
  write_survey(second, dir, "DOE_2012_FRANCE", dictionary_format = "csv")
  unlink(file.path(dir, "DOE_2012_FRANCE_dictionary.csv"))
  report <- check_contact_data(dir, quiet = TRUE)

  expect_msg(report, "R01", "checked separately")
  # the faulty value is in the second set; the shared dictionary covers it
  r09 <- only_rule(report, "R09")
  expect_equal(r09$file, "DOE_2012_FRANCE_contact_common.csv")
  expect_false(any(grepl("does not start with", only_rule(report, "R01")$message)))
  expect_false("R15" %in% hits(report, "error"))
  # the manual checklist is listed once
  expect_false(anyDuplicated(only_rule(report, "R25")$message) > 0)
})

test_that("a badly formatted sday_id is reported once, by R12", {
  tables <- valid_survey()
  tables$sday$sday_id[1] <- "2011-01-10"
  report <- check_survey(tables)
  expect_hit(report, "R12")
  expect_false("sday_id" %in% only_rule(report, "R08")$column)
})

test_that("a misnamed dictionary is reported once", {
  dir <- survey_dir()
  rename(dir, "dictionary.xlsx", "data_dictionary.xlsx")
  report <- check_contact_data(dir, quiet = TRUE)
  expect_equal(nrow(only_rule(report, "R01")), 1)
})

test_that("another CSV that shares a column is a warning, not an error", {
  dir <- survey_dir()
  write_csv_utf8(data.frame(part_id = "P001", minutes = 10),
                 file.path(dir, "DOE_2012_BELGIUM_timeuse.csv"))
  report <- check_contact_data(dir, quiet = TRUE)
  expect_hit(report, "R34", "warning")
  # an undocumented file is an error for a new submission only
  expect_hit(report, "R15")
  expect_true(check_contact_data(dir, existing = TRUE, quiet = TRUE)$passed)
})
