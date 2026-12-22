# A report may be shared: messages give counts and row numbers, never the
# identifier or geography values of the data.

all_text <- function(report) {
  f <- as.data.frame(report)
  paste(c(f$message, f$file, f$column, f$example_rows), collapse = "\n")
}

test_that("no message quotes a participant, household or panel identifier", {
  tables <- valid_survey()
  for (name in c("participant", "sday", "participant_extra")) {
    tables[[name]]$part_id <- sub("^P", "SECRETP", tables[[name]]$part_id)
  }
  tables$contact$part_id <- sub("^P", "SECRETP", tables$contact$part_id)
  tables$participant$hh_id <- sub("^H", "SECRETH", tables$participant$hh_id)
  tables$hh$hh_id <- sub("^H", "SECRETH", tables$hh$hh_id)
  tables$participant_extra$panel_id <-
    sub("^PAN", "SECRETPAN", tables$participant_extra$panel_id)

  # duplicated, unmatched and badly formed identifiers
  tables$participant$part_id[2] <- tables$participant$part_id[1]
  tables$contact$part_id[1] <- "SECRETP999"
  tables$participant$hh_id[3] <- "SECRET H"
  # one individual with two genders and a jumping age; one part_id, two panels
  tables$participant$part_gender[3:4] <- c("F", "M")
  tables$participant$part_age_exact[3:4] <- c(10, 50)
  tables$participant$part_age_est_min[3:4] <- NA
  tables$participant$part_age_est_max[3:4] <- NA
  tables$participant_extra$panel_id[3:4] <- "SECRETPAN777"
  tables$participant_extra <- rbind(
    tables$participant_extra,
    transform(tables$participant_extra[5, ], panel_id = "SECRETPAN888")
  )
  # more contacts than plausible for one participant
  extra <- tables$contact[rep(3, 120), ]
  extra$cnt_id <- sprintf("X%04d", seq_len(120))
  tables$contact <- rbind(tables$contact, extra)

  report <- check_survey(tables)
  expect_true(all(c("R08", "R16", "R17", "R21", "R41", "R45") %in%
                    as.data.frame(report)$rule_id))
  expect_false(grepl("SECRET", all_text(report)))
})

test_that("rows quoted by the CSV reader are removed from its messages", {
  dir <- survey_dir()
  file <- list.files(dir, "participant_common", full.names = TRUE)
  lines <- readLines(file)
  lines <- append(lines, "SECRETP1,SECRETH1,1,2,3,F,extra,fields", after = 3)
  writeLines(lines, file)
  report <- check_contact_data(dir, quiet = TRUE)
  expect_hit(report, "R04")
  expect_false(grepl("SECRET", all_text(report)))
})
