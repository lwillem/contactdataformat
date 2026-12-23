# Every finding that any test produces must have an entry in the rule catalogue
# of the schema (vignettes/rules.Rmd is built from these entries). The engine is
# wrapped for the whole test run; a finding without an entry fails the test that
# produced it.
local({
  finalise <- contactdataformat:::finalise_findings
  checked <- function(findings, schema, waive, existing = FALSE) {
    engine <- grepl("^(The rule could not be evaluated|Rule is in the schema but)",
                    findings$message)
    known <- vapply(seq_len(nrow(findings)), function(i) {
      rule <- Filter(function(r) identical(r$id, findings$rule_id[i]), schema$rules)
      !is.null(rule[[1]]$catalogue[[findings$variant[i]]])
    }, logical(1))
    if (any(!known & !engine)) {
      missing <- unique(paste(findings$rule_id, findings$variant)[!known & !engine])
      testthat::fail(paste0("No catalogue entry in the schema for: ",
                            paste(missing, collapse = ", ")))
    }
    finalise(findings, schema, waive, existing)
  }
  testthat::local_mocked_bindings(finalise_findings = checked,
                                  .package = "contactdataformat",
                                  .env = testthat::teardown_env())
})
