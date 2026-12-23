# Local-only smoke tests that depend on CRAN or Zenodo (skipped on CI). The
# smoke tests on synthetic data also run on CI, see test-integration.R

test_that("smoke: socialmixr and contactsurveys are the latest CRAN releases", {
  skip_unless_local_smoke()
  skip_if_not_installed("contactsurveys")
  for (package in c("socialmixr", "contactsurveys")) {
    latest <- cran_version(package)
    skip_if(is.na(latest), "CRAN cannot be reached")
    expect_true(utils::packageVersion(package) >= latest,
                label = paste(package, "is at least the CRAN version", latest))
  }
})

# Downloads a published survey, so it only runs on request:
#   CONTACTDATAFORMAT_SMOKE_DOI=10.5281/zenodo.3874557 (POLYMOD, about 8 MB)
test_that("smoke: a downloaded survey loads with socialmixr and is checked", {
  skip_unless_local_smoke()
  skip_if_not_installed("contactsurveys")
  doi <- Sys.getenv("CONTACTDATAFORMAT_SMOKE_DOI", unset = "")
  skip_if(doi == "", "CONTACTDATAFORMAT_SMOKE_DOI is not set")
  directory <- withr::local_tempdir()
  files <- contactsurveys::download_survey(doi, directory = directory,
                                           verbose = FALSE)
  expect_gt(length(files), 0)
  folder <- unique(dirname(files))
  expect_length(folder, 1)
  report <- check_contact_data(folder, existing = TRUE, smoke_test = TRUE,
                               quiet = TRUE)
  expect_false("R22" %in% hits(report, "error"))
  expect_false("R35" %in% hits(report, "error"))
})
