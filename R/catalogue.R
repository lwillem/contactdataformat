# The rule catalogue (vignettes/rules.Rmd), built from the `catalogue` of each
# rule in the schema

# One row per rule and finding variant, in the order of the rule ids
rule_catalogue <- function(schema = "latest") {
  schema <- read_schema(schema)
  rows <- lapply(list_rules(schema)$rule_id, function(id) {
    entries <- schema_rule(schema, id)$catalogue
    if (length(entries) == 0) {
      return(NULL)
    }
    severity <- function(existing) {
      vapply(names(entries), function(variant) {
        severity_of(schema, id, variant, existing)
      }, character(1), USE.NAMES = FALSE)
    }
    text <- function(field) {
      fill_thresholds(vapply(entries, function(entry) entry[[field]],
                             character(1), USE.NAMES = FALSE), schema)
    }
    data.frame(
      rule_id = id, variant = names(entries), severity = severity(FALSE),
      existing = severity(TRUE), check = text("check"), fix = text("fix"),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# Replace `{name}` by the schema option of that name (`{socialmixr}` by the
# reference version); shares are written as percentages
fill_thresholds <- function(text, schema) {
  values <- c(schema$options,
              list(socialmixr = schema$reference_implementation$socialmixr))
  for (name in names(values)) {
    value <- unlist(values[[name]])
    if (is.numeric(value) && all(value > 0 & value < 1)) {
      value <- paste0(100 * value, "%")
    }
    text <- gsub(paste0("{", name, "}"), paste(value, collapse = ", "), text,
                 fixed = TRUE)
  }
  text
}
