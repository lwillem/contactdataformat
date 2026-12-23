# Requirements of guideline version 2.0

test_that("location information: separate file or participant_extra", {
  tables <- valid_survey()
  dir <- survey_dir(with_location(tables, location(tables)))
  expect_true(file.exists(
    file.path(dir, "DOE_2012_BELGIUM_participant_location.csv")
  ))
  expect_clean(check_contact_data(dir, quiet = TRUE))

  inside <- tables
  inside$participant_extra$part_region <- "BE-VLG"
  expect_clean(check_survey(redocument(inside)))
})

test_that("the location file has one documented row per part_id", {
  tables <- valid_survey()

  # the columns are free: any region code and further variables
  free <- location(tables)
  free$part_region <- "Flanders"
  free$urbanisation <- "urban"
  expect_clean(check_with_location(tables, free))

  twice <- rbind(location(tables), location(tables)[1, ])
  expect_hit(check_with_location(tables, twice), "R16")

  orphan <- location(tables)
  orphan$part_id[1] <- "P999"
  expect_hit(check_with_location(tables, orphan), "R17")

  undocumented <- check_with_location(tables, location(tables), redoc = FALSE)
  expect_hit(undocumented, "R15")

  # postal codes are allowed, with a warning about reidentification
  postal <- location(tables)
  postal$part_postal_code <- "2000"
  report <- check_with_location(tables, postal)
  expect_hit(report, "R27", "warning")
  expect_true(report$passed)

  # variables of a common file do not belong here
  misplaced <- location(tables)
  misplaced$country <- "BE"
  expect_hit(check_with_location(tables, misplaced), "R06")
})

test_that("a restricted location file must not be in the dataset folder", {
  dir <- survey_dir()
  write_csv_utf8(
    data.frame(part_id = "P001", municipality = "x"),
    file.path(dir, "DOE_2012_BELGIUM_participant_location_restricted.csv")
  )
  expect_hit(check_contact_data(dir, quiet = TRUE), "R27", "warning")
})

test_that("ages up to 120 are accepted", {
  tables <- valid_survey()
  tables$contact$cnt_age_est_max[2] <- 120L
  expect_clean(check_survey(tables))
  tables$contact$cnt_age_est_max[2] <- 121L
  expect_hit(check_survey(tables), "R10")
})

test_that("dictionary types follow the guideline", {
  types <- function(variable, type) {
    tables <- valid_survey()
    tables$dictionary$type[tables$dictionary$variable == variable] <- type
    check_survey(tables)
  }
  expect_clean(check_survey(valid_survey()))
  expect_false("date" %in% valid_survey()$dictionary$type)
  # identifiers, dates and codes written as digits are not integers
  expect_hit(types("part_id", "integer"), "R15", "warning")
  expect_hit(types("sday_id", "integer"), "R15", "warning")
  expect_hit(types("cnt_home", "integer"), "R15", "warning")
  # `date` is not one of the five types
  report <- types("sday_id", "date")
  expect_hit(report, "R15", "warning")
  expect_msg(report, "R15", "date")
})

test_that("common-file variables must not be in an extra file", {
  tables <- valid_survey()
  tables$participant_extra$country <- "BE"
  report <- check_survey(redocument(tables))
  expect_hit(report, "R06", "error")
  expect_msg(report, "R06", "`country`")
})

test_that("existing datasets: errors stay only where the data are unusable", {
  # format deviations become warnings
  tables <- valid_survey()
  tables$contact$phys_contact <- as.integer(tables$contact$phys_contact)
  tables$contact$duration_exact <- NULL
  tables$participant$part_age_exact[1] <- 200L
  expect_false(check_survey(tables)$passed)
  report <- check_survey(tables, existing = TRUE)
  expect_true(report$passed)
  expect_equal(report$status, "PASS WITH WARNINGS")
  expect_true(report$meta$existing)
  expect_match(printed(report), "Rules for existing datasets")

  # keys, links and privacy stay errors
  broken <- valid_survey()
  broken$participant$part_id[2] <- broken$participant$part_id[1]
  broken$contact$part_id[1] <- "P999"
  broken$participant_extra$email <- "a@b.be"
  report <- check_survey(broken, existing = TRUE)
  expect_true(all(c("R16", "R17") %in% hits(report, "error")))
  expect_hit(report, "R26", "warning")
  missing_key <- valid_survey()
  missing_key$contact$cnt_id <- NULL
  expect_hit(check_survey(missing_key, existing = TRUE), "R05", "error")
})

test_that("another table name is a warning, not an error", {
  dir <- survey_dir()
  file.rename(file.path(dir, "DOE_2012_BELGIUM_contact_common.csv"),
              file.path(dir, "DOE_2012_BELGIUM_contacts_common.csv"))
  report <- check_contact_data(dir, quiet = TRUE)
  expect_hit(report, "R01", "warning")
  expect_false("R01" %in% hits(report, "error"))
})

test_that("the dictionary is written as a spreadsheet the checker accepts", {
  skip_if_not_installed("openxlsx")
  dir <- withr::local_tempdir()
  write_survey(valid_survey(), dir, "DOE_2012_BELGIUM")
  expect_true(file.exists(file.path(dir, "DOE_2012_BELGIUM_dictionary.xlsx")))
  report <- check_contact_data(dir, quiet = TRUE)
  expect_clean(report)
  expect_false("R15" %in% hits(report))

  empty <- withr::local_tempdir()
  use_template(empty, "DOE_2012_BELGIUM")
  expect_true(file.exists(file.path(empty, "DOE_2012_BELGIUM_dictionary.xlsx")))
})

test_that("every guideline reference names a section of version 2.0", {
  sections <- c("1", "2", "2.1", "2.2", "2.3", "2.4", "2.5", "3", "3.1", "3.2",
                "3.3", "3.4", "3.5", "4", "5", "6", "7", "appendix A")
  refs <- list_rules()$guideline_ref
  expect_match(refs, "^main\\.tex sec\\. ")
  used <- unlist(strsplit(sub("^main\\.tex sec\\. ", "", refs), ", "))
  expect_true(all(used %in% sections), info = setdiff(used, sections))
})

# Requirements that need the dictionary or the raw file

# change fields of the dictionary row(s) of one column
with_entry <- function(tables, column, ...) {
  values <- list(...)
  row <- tables$dictionary$variable == column
  for (field in names(values)) tables$dictionary[row, field] <- values[[field]]
  tables
}

test_that("the survey-day file has no extra file", {
  dir <- survey_dir()
  write_csv_utf8(data.frame(part_id = "P001", study_day = 1),
                 file.path(dir, "DOE_2012_BELGIUM_sday_extra.csv"))
  report <- check_contact_data(dir, quiet = TRUE)
  expect_hit(report, "R01")
  expect_msg(report, "R01", "no extra file")
  expect_false("R01" %in%
                 hits(check_contact_data(dir, existing = TRUE, quiet = TRUE),
                      "error"))
})

test_that("a CSV dictionary must not be part of the dataset", {
  dir <- survey_dir()
  write_csv_utf8(data.frame(variable = "part_id"),
                 file.path(dir, "DOE_2012_BELGIUM_dictionary.csv"))
  report <- check_contact_data(dir, quiet = TRUE)
  expect_hit(report, "R01")
  expect_msg(report, "R01", "must not be part")
})

test_that("fields are quoted only when necessary", {
  tables <- valid_survey()
  # a value with a comma needs quotes
  tables$participant_extra$note <- "a, b"
  dir <- survey_dir(redocument(tables))
  expect_clean(check_contact_data(dir, quiet = TRUE))

  file <- file.path(dir, "DOE_2012_BELGIUM_contact_common.csv")
  lines <- readLines(file)
  lines[2] <- sub("TRUE", "\"TRUE\"", lines[2])
  writeLines(lines, file)
  report <- check_contact_data(dir, quiet = TRUE)
  expect_hit(report, "R04")
  expect_msg(report, "R04", "quoted without need")
  expect_equal(only_rule(report, "R04")$n_fail, 1)
})

test_that("extra columns follow the data type rules", {
  extra <- function(column, value, type) {
    tables <- valid_survey()
    tables$participant_extra[[column]] <- value
    tables <- redocument(tables)
    check_survey(with_entry(tables, column, type = type))
  }
  expect_hit(extra("smoker", rep(0:1, 15), "boolean"), "R08")
  expect_false("R08" %in% hits(extra("smoker", TRUE, "boolean")))
  expect_hit(extra("assigned_date", "2011-03-01", "string"), "R08")
  expect_hit(extra("assigned_date", "1/3/2011", "string"), "R08")
  expect_false("R08" %in% hits(extra("assigned_date", "20110301", "string")))
  expect_hit(extra("hh_age_1", 3.5, "numeric"), "R08")
  expect_false("R08" %in% hits(extra("hh_age_1", 3L, "integer")))
  expect_hit(extra("height", "1,75", "numeric"), "R08")
  # a documented number that holds text is a dictionary problem
  report <- extra("height", "tall", "numeric")
  expect_hit(report, "R15", "warning")
})

test_that("every code is explained in the dictionary", {
  tables <- valid_survey()
  tables$contact_extra$cnt_relationship <- "7"
  tables <- redocument(tables)
  coded <- function(values) {
    check_survey(with_entry(tables, "cnt_relationship", type = "code",
                            values = values))
  }
  expect_hit(coded("1 = household; 2 = friend"), "R14")
  expect_hit(coded(NA_character_), "R14")
  expect_false("R14" %in% hits(coded("1 = household; 7 = other")))
  expect_false("R14" %in% hits(coded("1; 7")))
  # an identifier wrongly typed `code` is a dictionary type problem only
  wrong <- with_entry(valid_survey(), "part_id", type = "factor")
  expect_false("R14" %in% hits(check_survey(wrong)))
  padded <- valid_survey()
  padded$contact_extra$note <- "  "
  expect_hit(check_survey(redocument(padded)), "R07")
  # the value itself is not quoted: extra columns may hold geography
  message <- as.data.frame(coded("1 = household"))$message
  expect_false(any(grepl("'7'", message)))
})

test_that("no column in two files; panel_id in participant_extra", {
  tables <- valid_survey()
  tables$contact_extra$panel_id <- "PAN001"
  report <- check_survey(redocument(tables))
  expect_hit(report, "R06")

  tables$participant_extra$panel_id <- NULL
  report <- check_survey(redocument(tables))
  expect_msg(report, "R06", "participant extra file")
})

test_that("statements the dictionary must make", {
  # age intervals: inclusive lower and exclusive upper bound
  tables <- valid_survey()
  silent <- tables
  silent$dictionary$description <- gsub("inclusive|exclusive", "",
                                        silent$dictionary$description)
  report <- check_survey(silent)
  expect_hit(report, "R15")
  expect_msg(report, "R15", "exclusive")

  # categorical household size
  sized <- tables
  sized$hh$hh_size <- as.character(sized$hh$hh_size)
  sized$hh$hh_size[1] <- "5+"
  sized <- with_entry(redocument(sized), "hh_size", type = "integer")
  expect_msg(check_survey(sized), "R15", "categories")
  sized <- with_entry(sized, "hh_size", type = "string",
                      values = "1; 2; 3; 4; 5+")
  expect_false("R15" %in% hits(check_survey(sized)))

  # hh_id set equal to part_id
  single <- tables
  single$participant$hh_id <- single$participant$part_id
  single$hh <- data.frame(hh_id = single$participant$part_id, country = "BE",
                          hh_size = 2L)
  single$hh_extra <- NULL
  single <- redocument(single)
  expect_msg(check_survey(single), "R15", "set equal")
  stated <- with_entry(single, "hh_id",
                       description = "Set equal to part_id")
  expect_false("R15" %in% hits(check_survey(stated)))
})

test_that("the dictionary follows the order and spelling of the files", {
  tables <- valid_survey()
  turned <- tables
  turned$dictionary <- turned$dictionary[rev(seq_len(nrow(turned$dictionary))), ]
  expect_hit(check_survey(turned), "R15", "warning")

  spaced <- with_entry(tables, "part_gender", variable = "part_gender ")
  report <- check_survey(spaced)
  expect_hit(report, "R15", "warning")
  expect_msg(report, "R15", "extra spaces")
})

test_that("a dictionary saved in Latin-1 can still be checked", {
  tables <- valid_survey()
  tables$contact_extra$cnt_relationship <- "1"
  tables <- redocument(tables)
  latin1 <- rawToChar(as.raw(c(0x31, 0x20, 0x3d, 0x20, 0xe9, 0x63, 0x6f, 0x6c,
                               0x65)))
  tables <- with_entry(tables, "cnt_relationship", type = "code",
                       values = latin1)
  report <- check_survey(tables)
  expect_false(any(grepl("could not be evaluated",
                         as.data.frame(report)$message)))
})

test_that("a code with a non-ASCII character can be checked in a C locale", {
  withr::local_locale(c(LC_CTYPE = "C"))
  tables <- valid_survey()
  dont <- rawToChar(as.raw(c(0x64, 0x6f, 0x6e, 0xe2, 0x80, 0x99, 0x74)))
  tables$contact_extra$cnt_relationship <- dont
  tables <- redocument(tables)
  tables <- with_entry(tables, "cnt_relationship", type = "code",
                       values = "1 = household")
  report <- check_survey(tables)
  expect_false(any(grepl("could not be evaluated",
                         as.data.frame(report)$message)))
})

test_that("R15: 0/1 codings of yes/no variables are recognised", {
  yes <- c("0: no 1: yes", "1: yes 0: no", "1=yes (skin contact); 0=no.",
           "1 = chronic condition, 0 = no chronic condition",
           "1 = ili symtpoms, 0 = no ili symptoms",
           "1 = telework; 0 = non-telework", "0/1", "1, 0", "0 = false; 1 = true")
  no <- c("1 = male, 0 = female", "1 = urban; 0 = rural",
          "0:once 1: more than once", "1 = onsite; 0 = offsite",
          "1 = sportsbar; 0 = others", "0 = no\n1 = partly\n2 = fully",
          "TRUE = yes; FALSE = no", "integer", NA)
  expect_true(all(vapply(yes, boolean_coded_01, TRUE)))
  expect_false(any(vapply(no, boolean_coded_01, TRUE)))
  # a boolean variable: any 0/1 coding counts
  expect_true(boolean_coded_01("0 = regular day; 1 = holiday", boolean = TRUE))
})

test_that("R15: a yes/no variable documented as 0/1 is a warning", {
  tables <- valid_survey()
  n <- nrow(tables$participant_extra)
  tables$participant_extra$smoker <- rep(c(TRUE, FALSE), length.out = n)
  tables <- redocument(tables)
  row <- tables$dictionary$variable == "smoker"
  tables$dictionary$type[row] <- "code"
  tables$dictionary$values[row] <- "0: no 1: yes"
  report <- check_survey(tables)
  f <- as.data.frame(report)
  f <- f[f$rule_id == "R15" & grepl("yes/no variable", f$message), ]
  expect_equal(f$severity, "warning")
  expect_match(f$message, "smoker")
})

test_that("R15: yes/no and category lists in values", {
  expect_true(all(vapply(c("Yes, No", "yes/no", "y; n", "yes = a, no = b",
                           "\"Yes\", \"No\""), yes_no_coded, TRUE)))
  expect_false(any(vapply(c("yes, no, unknown", "TRUE, FALSE", "1 = yes; 2 = no",
                            "free text", NA), yes_no_coded, TRUE)))
  expect_equal(value_items("\"a b\", \" c\", NA"), c("a b", "c"))
})

test_that("R15: a fixed list of categories typed string or integer is a warning", {
  tables <- valid_survey()
  n <- nrow(tables$participant_extra)
  cycle <- function(x) rep(x, length.out = n)
  tables$participant_extra$role <- cycle(c("member", " friend", "others"))
  tables$participant_extra$mobility <- cycle(1:3)
  tables$participant_extra$mask <- cycle(c("no", "partial", "yes"))
  tables$participant_extra$medical_risk <- cycle(c("no", "partial", "yes"))
  tables$participant_extra$chronic_status <- cycle(c(TRUE, FALSE))
  tables$participant_extra$smoker <- cycle(c("yes", "no"))
  tables$participant_extra$visits <- cycle(0:9)
  tables$participant_extra$comment <- cycle(c("a", "b", "c"))
  tables <- redocument(tables)
  describe <- function(tables, variable, type, values) {
    row <- tables$dictionary$variable == variable
    tables$dictionary$type[row] <- type
    tables$dictionary$values[row] <- values
    tables
  }
  tables <- describe(tables, "role", "String",
                     "\"member\", \" friend\", \"others\", NA")
  tables <- describe(tables, "mobility", "Integer",
                     "1 = none, 2 = some, 3 = severe")
  tables <- describe(tables, "mask", "String", "Yes, No")
  tables <- describe(tables, "smoker", "String", "Yes, No")
  tables <- describe(tables, "medical_risk", "String", "Yes, No")
  tables <- describe(tables, "chronic_status", "Boolean", "TRUE; FALSE")
  tables <- describe(tables, "visits", "Integer", "0 = none, 9 = nine or more")
  tables <- describe(tables, "comment", "String", "free text")

  f <- as.data.frame(check_survey(tables))
  types <- f[f$rule_id == "R15" & grepl("fixed list", f$message), ]
  expect_equal(types$severity, "warning")
  for (name in c("role", "mobility", "mask")) expect_match(types$message, name)
  for (name in c("smoker", "visits", "comment")) {
    expect_no_match(types$message, name)
  }
  yes_no <- f$message[f$rule_id == "R15" & grepl("yes/no variable", f$message)]
  expect_match(yes_no, "`mask`, `smoker`")
  # a variable the guideline gives as boolean gets that advice only
  named <- f[f$rule_id == "R15" & grepl("gives as boolean", f$message), ]
  expect_equal(named$severity, "warning")
  expect_match(named$message, "`medical_risk`")
  expect_no_match(named$message, "chronic_status")
  expect_no_match(types$message, "medical_risk")
  expect_no_match(yes_no, "medical_risk")
})
