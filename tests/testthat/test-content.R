test_that("content rules R46-R48 are silent on the valid example", {
  report <- check_survey(example_survey(with_holiday = TRUE))
  expect_false(any(c("R46", "R47", "R48") %in% hits(report)))
})

test_that("R46: implausible survey dates and missing dayofweek", {
  tables <- valid_survey()
  future <- tables
  future$sday$sday_id[1] <- format(Sys.Date() + 30, "%Y%m%d")
  expect_hit(check_survey(future), "R46", "error")

  early <- tables
  early$sday$sday_id[2] <- "19001231"
  expect_msg(check_survey(early), "R46", "before the year")

  gap <- tables
  gap$sday$dayofweek[3] <- NA
  expect_msg(check_survey(gap), "R46", "no `dayofweek`")
})

test_that("R46: weekdays that never occur are a note", {
  tables <- valid_survey(n_participants = 120)
  monday <- as.Date("2011-01-03")
  dates <- monday + rep(c(0, 7, 14, 21), length.out = nrow(tables$sday))
  tables$sday$sday_id <- format(dates, "%Y%m%d")
  tables$sday$day <- as.integer(format(dates, "%d"))
  tables$sday$month <- as.integer(format(dates, "%m"))
  tables$sday$year <- as.integer(format(dates, "%Y"))
  tables$sday$dayofweek <- 1L
  report <- check_survey(tables)
  expect_hit(report, "R46", "note")
  expect_true(report$passed)
})

test_that("R47: holiday filled, and consistent per date", {
  tables <- example_survey(with_holiday = TRUE)
  gap <- tables
  gap$sday$holiday[1] <- NA
  expect_msg(check_survey(gap), "R47", "no `holiday`")

  mixed <- tables
  same <- which(mixed$sday$sday_id == mixed$sday$sday_id[1])
  skip_if(length(same) < 2, "the example has no shared date")
  mixed$sday$holiday[same[1]] <- TRUE
  mixed$sday$holiday[same[2]] <- FALSE
  report <- check_survey(mixed)
  expect_hit(report, "R47", "note")
  expect_true(report$passed)
})

test_that("R48: work contacts of children and duplicated diaries", {
  tables <- valid_survey()
  child <- tables
  child$participant$part_age_exact[1] <- 8L
  child$participant$part_age_est_min[1] <- NA
  child$participant$part_age_est_max[1] <- NA
  first <- which(child$contact$part_id == "P001")
  child$contact$cnt_work[first[1]] <- TRUE
  child$contact$cnt_home[first[1]] <- FALSE
  expect_msg(check_survey(child), "R48", "under 16")

  copy <- tables
  source <- copy$contact[copy$contact$part_id == "P002", ]
  skip_if(nrow(source) < 5, "the example participant has too few contacts")
  drop <- copy$contact$part_id == "P003"
  copy$contact <- copy$contact[!drop, ]
  copy$contact_extra <- copy$contact_extra[copy$contact_extra$cnt_id %in%
                                             copy$contact$cnt_id, ]
  twin <- source
  twin$part_id <- "P003"
  twin$cnt_id <- sprintf("D%05d", seq_len(nrow(twin)))
  copy$contact <- rbind(copy$contact, twin)
  copy$contact_extra <- rbind(
    copy$contact_extra,
    data.frame(cnt_id = twin$cnt_id, cnt_imputed = FALSE)
  )
  expect_msg(check_survey(copy), "R48", "same contacts")
})
