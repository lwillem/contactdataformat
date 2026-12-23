# The rule catalogue of the schema. setup-catalogue.R also checks every finding
# of the whole test run against it.

test_that("every rule and listed variant says what is checked and how to fix it", {
  schema <- read_schema("latest")
  for (rule in schema$rules) {
    expect_gt(length(rule$catalogue), 0)
    listed <- setdiff(as.character(names(rule$severities)), names(rule$catalogue))
    expect_identical(listed, character(0), info = rule$id)
    for (variant in names(rule$catalogue)) {
      entry <- rule$catalogue[[variant]]
      expect_true(all(nzchar(c(entry$check, entry$fix))) &&
                    length(c(entry$check, entry$fix)) == 2,
                  info = paste(rule$id, variant))
    }
  }
})

test_that("the catalogue takes severities and thresholds from the schema", {
  schema <- read_schema("latest")
  catalogue <- contactdataformat:::rule_catalogue(schema)
  expect_setequal(catalogue$rule_id, list_rules(schema)$rule_id)
  expect_false(any(grepl("[{}]", c(catalogue$check, catalogue$fix))))

  legacy <- catalogue[catalogue$rule_id == "R08" &
                        catalogue$variant == "legacy_boolean", ]
  expect_identical(c(legacy$severity, legacy$existing), c("error", "warning"))

  schema$options$max_plausible_hh_size <- 33
  changed <- contactdataformat:::rule_catalogue(schema)
  expect_match(changed$check[changed$rule_id == "R42"], "above 33", fixed = TRUE)
})

test_that("a finding without a catalogue entry fails the tests", {
  schema <- read_schema("latest")
  unknown <- contactdataformat:::finding("R16", "x", variant = "no_such_variant")
  expect_failure(
    contactdataformat:::finalise_findings(unknown, schema, character()),
    "R16 no_such_variant"
  )
})

# Also catches a new variant that no test triggers yet, and a stale entry
test_that("catalogue variants and the variants written in the code agree", {
  # the value of a `variant` argument: a string, or one per branch of an `if`
  values <- function(x) {
    if (is.character(x)) return(x)
    if (is.call(x) && identical(x[[1]], as.name("if"))) {
      return(unlist(lapply(as.list(x)[-(1:2)], values)))
    }
    character()
  }
  # variants of the calls of finding() and of the local add() and report()
  written <- function(x) {
    if (!is.call(x)) return(character())
    name <- if (is.name(x[[1]])) as.character(x[[1]]) else ""
    found <- character()
    if (name %in% c("finding", "add", "report")) {
      args <- as.list(x)[-1]
      variant <- args[["variant"]]
      if (is.null(variant) && name != "finding" && length(args) > 0 &&
            !nzchar(names(args)[1] %||% "")) {
        variant <- args[[1]]
      }
      found <- values(variant)
    }
    c(found, unlist(lapply(Filter(is.call, as.list(x)), written)))
  }
  strings <- function(x) {
    if (is.character(x)) return(x)
    if (!is.call(x)) return(character())
    unlist(lapply(Filter(function(a) is.call(a) || is.character(a), as.list(x)),
                  strings))
  }
  functions <- Filter(is.function,
                      as.list(asNamespace("contactdataformat"), all.names = TRUE))
  in_code <- unique(unlist(lapply(functions, function(f) written(body(f)))))
  in_catalogue <- unique(unlist(lapply(read_schema("latest")$rules, function(r) {
    names(r$catalogue)
  })))
  expect_gt(length(in_code), 50)
  expect_identical(setdiff(in_code, in_catalogue), character(0))
  all_strings <- unlist(lapply(functions, function(f) strings(body(f))))
  expect_identical(setdiff(in_catalogue, all_strings), character(0))
})
