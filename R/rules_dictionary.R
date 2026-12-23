# Checks that follow from the dictionary (guideline sec. 2.4 and 3.5):
# columns outside the common specification (R08, R14, R15) and statements the
# dictionary must make (R15). Messages give counts only: these columns may hold
# identifiers or geography values.

# Columns of the extra and location files, which the schema does not define
free_columns <- function(ctx) {
  out <- list()
  for (id in intersect(names(ctx$tables),
                       schema_ids(ctx$schema, c("extra", "optional")))) {
    known <- c(schema_column_names(ctx$schema, id),
               schema_key(ctx$schema, id), "part_id", "hh_id", "cnt_id")
    for (column in setdiff(names(ctx$tables[[id]]), known)) {
      out[[length(out) + 1]] <- list(id = id, column = column,
                                     x = ctx$tables[[id]][[column]])
    }
  }
  out
}

# The type class the dictionary declares for a column, NA when not declared
declared_class <- function(ctx, id, column) {
  entry <- dictionary_entry(ctx, id, column)
  if (is.null(entry) || is.na(entry$type[1])) {
    return(NA_character_)
  }
  dictionary_type_class(entry$type[1])
}

# Dates written in another format than YYYYMMDD
other_date_format <- function(x) {
  month <- "(0?[1-9]|1[0-2])"
  day <- "(0?[1-9]|[12][0-9]|3[01])"
  year <- "(19|20)[0-9]{2}"
  time <- "([ T][0-9:.+Z-]+)?"
  grepl(paste0("^", year, "[-/.]", month, "[-/.]", day, time, "$"), x) |
    grepl(paste0("^", day, "[-/.]", month, "[-/.]", year, time, "$"), x) |
    grepl(paste0("^", month, "/", day, "/", year, time, "$"), x)
}

# R08: booleans, dates, ages and decimal separator outside the common files
free_column_findings <- function(ctx) {
  booleans <- unlist(ctx$schema$types$boolean$values)
  age_name <- "^(part_age|cnt_age|hh_age)(_exact|_est_min|_est_max|_min|_max|_[0-9]+)?$"
  found <- new.env()
  found$out <- list()
  for (item in free_columns(ctx)) {
    x <- item$x
    class <- declared_class(ctx, item$id, item$column)
    report <- function(variant, bad, message) {
      if (length(bad) == 0) return(invisible())
      found$out[[length(found$out) + 1]] <- finding(
        "R08", variant = variant, file = file_label(ctx, item$id),
        column = item$column, n_fail = length(bad), n_total = length(x),
        rows = bad, message = message
      )
    }
    if (identical(class, "boolean")) {
      report("extra_boolean", which(!is.na(x) & !x %in% booleans),
             "Documented as boolean: only TRUE or FALSE are allowed.")
    }
    if (class %in% c("numeric", "integer")) {
      report("decimal_comma", which(grepl("^-?[0-9]+,[0-9]+$", x)),
             "Use a point as decimal separator.")
    }
    if (grepl(age_name, item$column)) {
      report("extra_age", which(grepl("^-?[0-9]+[.][0-9]*[1-9][0-9]*$", x)),
             "Ages are whole numbers, in completed years.")
    }
    report("extra_date", which(other_date_format(x)),
           "Dates must be written as YYYYMMDD.")
  }
  bind_findings(found$out)
}

# R14: every code of a column documented as `code` is explained. Columns whose
# codes the schema asks for (duration_multi, ...) are checked by R14 itself.
code_column_findings <- function(ctx) {
  out <- list()
  for (id in names(ctx$tables)) {
    for (column in names(ctx$tables[[id]])) {
      spec <- schema_column(ctx$schema, id, column)
      # identifiers, booleans etc. wrongly typed `code` are left to R15
      if (isTRUE(spec$codes_in_dictionary) || grepl("_id$", column) ||
            (!is.null(spec) && !identical(spec$type, "code")) ||
            !identical(declared_class(ctx, id, column), "code")) {
        next
      }
      x <- ctx$tables[[id]][[column]]
      present <- unique(x[!is.na(x)])
      values <- dictionary_entry(ctx, id, column)$values[1]
      # a reference to a code list (ISO 3166) documents the codes
      if (length(present) == 0 || grepl("\\bISO\\b", values)) next
      listed <- parse_codes(values)
      mentioned <- vapply(present, function(code) {
        if (is.na(values)) return(FALSE)
        # byte-wise, so that a non-ASCII code also works in a C locale
        literal <- gsub("([][{}()+*^$.|?\\\\-])", "\\\\\\1", code,
                        useBytes = TRUE)
        grepl(paste0("(^|[^A-Za-z0-9_])", literal, "($|[^A-Za-z0-9_])"),
              values, perl = TRUE, useBytes = TRUE)
      }, logical(1))
      missing <- present[!present %in% listed & !mentioned]
      if (length(missing) == 0) next
      out[[length(out) + 1]] <- finding(
        "R14", file = file_label(ctx, id), column = column,
        n_fail = sum(x %in% missing), n_total = length(x),
        message = paste0(
          length(missing), " code(s) used in the data are not listed in ",
          "`values` of the dictionary. Every code needs its meaning, e.g. ",
          "`1 = yes; 2 = no`."
        )
      )
    }
  }
  bind_findings(out)
}

# All text of the dictionary, including notes on an INDEX or README sheet
dictionary_text <- function(ctx) {
  data <- ctx$dictionary$data
  ctx$dictionary$text %||% c(data$description, data$values)
}

# R15: order and spelling of the rows, types of the extra columns, other CSV
# files of the dataset, and the statements the guideline asks for
# The categories a `values` cell lists: the codes of a `code = label` mapping,
# otherwise the items of a list (`"a", "b"` or `a, b`), in lower case
value_items <- function(values, separators = "[,;|\n]+") {
  if (is.na(values)) return(character())
  items <- parse_codes(values)
  if (length(items) < 2) {
    items <- strsplit(gsub("\u00a0", " ", values, fixed = TRUE), separators)[[1]]
  }
  items <- trimws(gsub("^[\\s\"'\u201c\u201d]+|[\\s\"'\u201c\u201d]+$", "",
                       items, perl = TRUE))
  unique(tolower(items[!items %in% c("", "NA")]))
}

# TRUE when `values` gives yes and no (or their initials) as the only options
yes_no_coded <- function(values) {
  items <- value_items(values, "[,;|/\n]+")
  any(vapply(list(c("yes", "no"), c("y", "n"), c("t", "f")), setequal,
             TRUE, items))
}

# The extra columns of a file that the guideline appendix gives as boolean
suggested_booleans <- function(ctx, id, columns) {
  columns[tolower(columns) %in% unlist(ctx$schema$files[[id]]$boolean_columns)]
}

# R15 boolean_name: a column the appendix gives as boolean is documented as
# boolean, in the data as TRUE/FALSE
boolean_name_findings <- function(ctx, file) {
  found <- list()
  for (item in free_columns(ctx)) {
    if (length(suggested_booleans(ctx, item$id, item$column)) == 0 ||
          identical(declared_class(ctx, item$id, item$column), "boolean")) {
      next
    }
    found[[item$id]] <- c(found[[item$id]], item$column)
  }
  lapply(names(found), function(id) {
    finding(
      "R15", variant = "boolean_name", file = file,
      n_fail = length(found[[id]]),
      message = paste0(
        "Sheet `", id, "`: variable(s) that the guideline gives as boolean: ",
        collapse_names(found[[id]]), ". Use the type `boolean` with `TRUE`/",
        "`FALSE`/`NA` in the data; other answer categories go in a separate ",
        "`code` column."
      )
    )
  })
}

# R15 code_type: an extra column with a fixed list of categories is a `code`.
# The list must hold most of the values in the data; for numbers each code
# needs its label, so a range or a count with one special value is not meant.
code_type_findings <- function(ctx, file) {
  found <- list()
  for (item in free_columns(ctx)) {
    class <- declared_class(ctx, item$id, item$column)
    if (!class %in% c("string", "integer", "numeric") ||
          grepl("_id$", item$column) ||
          length(suggested_booleans(ctx, item$id, item$column)) > 0) {
      next
    }
    values <- dictionary_entry(ctx, item$id, item$column)$values[1]
    if (class != "string" && length(parse_codes(values)) < 2) next
    present <- unique(tolower(trimws(item$x[!is.na(item$x)])))
    documented <- sum(present %in% value_items(values))
    if (documented < 2 || documented <= length(present) / 2) next
    # a pure yes/no variable is a boolean, reported as boolean_coding
    if (yes_no_coded(values) && all(present %in% value_items(values))) next
    found[[item$id]] <- c(found[[item$id]], item$column)
  }
  lapply(names(found), function(id) {
    finding(
      "R15", variant = "code_type", file = file, n_fail = length(found[[id]]),
      message = paste0(
        "Sheet `", id, "`: variable(s) with a fixed list of categories typed ",
        "`string` or a number: ", collapse_names(found[[id]]), ". Use the ",
        "type `code` and list every value in `values`."
      )
    )
  })
}

# TRUE when `values` documents a yes/no variable with the codes 0 and 1. With
# `boolean` (dictionary type or schema type) any 0/1 coding counts, otherwise
# the labels must be yes/no, true/false or "x" / "no x".
boolean_coded_01 <- function(values, boolean = FALSE) {
  if (is.na(values)) return(FALSE)
  if (grepl("^\\s*(0\\s*[/,;|]\\s*1|1\\s*[/,;|]\\s*0)\\s*$", values)) {
    return(TRUE)
  }
  # all numbered codes, also when written as "0: no 1: yes"
  marks <- regmatches(values, gregexpr(
    "(?<![[:alnum:]_.])-?[0-9]+(?=\\s*[=:])", values,
    perl = TRUE, useBytes = TRUE
  ))[[1]]
  if (!setequal(marks, c("0", "1")) ||
        !all(parse_codes(values) %in% c("0", "1"))) {
    return(FALSE)
  }
  if (boolean) return(TRUE)
  labels <- strsplit(values, "(?<![[:alnum:]])[01]\\s*[=:]", perl = TRUE,
                     useBytes = TRUE)[[1]][-1]
  if (length(labels) != 2) return(FALSE)
  words <- lapply(labels, function(label) {
    found <- strsplit(tolower(label), "[^a-z]+", useBytes = TRUE)[[1]]
    found[nzchar(found)]
  })
  if (any(lengths(words) == 0)) return(FALSE)
  first <- vapply(words, `[`, "", 1)
  if (setequal(first, c("yes", "no")) || setequal(first, c("true", "false"))) {
    return(TRUE)
  }
  negated <- first %in% c("no", "not", "non")
  shared <- intersect(words[[1]], words[[2]])
  sum(negated) == 1 && any(nchar(shared) >= 3)
}

boolean_coding_findings <- function(ctx, file) {
  data <- ctx$dictionary$data
  out <- list()
  for (id in names(ctx$tables)) {
    rows <- data[data$file == id & data$variable %in% names(ctx$tables[[id]]), ]
    flagged <- vapply(seq_len(nrow(rows)), function(i) {
      spec <- schema_column(ctx$schema, id, rows$variable[i])
      boolean <- identical(spec$type, "boolean") ||
        identical(tolower(trimws(rows$type[i])), "boolean")
      boolean_coded_01(rows$values[i], boolean) || yes_no_coded(rows$values[i])
    }, logical(1))
    # reported by boolean_name instead
    named <- rows$variable %in% suggested_booleans(ctx, id, rows$variable) &
      !tolower(trimws(rows$type)) %in% "boolean"
    flagged <- flagged & !named
    if (!any(flagged)) next
    variables <- unique(rows$variable[flagged])
    out[[length(out) + 1]] <- finding(
      "R15", variant = "boolean_coding", file = file,
      n_fail = length(variables),
      message = paste0(
        "Sheet `", id, "`: yes/no variable(s) documented as 0/1 or yes/no: ",
        collapse_names(variables), ". Booleans are `TRUE`/`FALSE`, in the ",
        "data and in `values`; with more categories, use the type `code` and ",
        "list every value."
      )
    )
  }
  out
}

dictionary_content_findings <- function(ctx, file) {
  data <- ctx$dictionary$data
  found <- new.env()
  found$out <- list()
  add <- function(...) found$out[[length(found$out) + 1]] <- finding("R15", ...)

  unordered <- character()
  for (id in names(ctx$tables)) {
    columns <- names(ctx$tables[[id]])
    documented <- unique(data$variable[data$file == id &
                                         data$variable %in% columns])
    if (!identical(documented, columns[columns %in% documented])) {
      unordered <- c(unordered, id)
    }
  }
  if (length(unordered) > 0) {
    add(variant = "order", file = file, n_fail = length(unordered),
        message = paste0("Sheet(s) ", collapse_names(unordered), ": the ",
                         "variables are not in the order of the data file."))
  }
  spaced <- ctx$dictionary$spaced
  if (length(spaced) > 0) {
    add(variant = "spacing", file = file, n_fail = length(spaced),
        message = paste0("Variable name(s) with extra spaces in sheet(s) ",
                         collapse_names(unique(spaced)), "; write the column ",
                         "name exactly as in the CSV header."))
  }

  for (item in free_columns(ctx)) {
    class <- declared_class(ctx, item$id, item$column)
    if (!class %in% c("integer", "numeric")) next
    x <- item$x[!is.na(item$x) & !grepl("^-?[0-9]+,[0-9]+$", item$x)]
    pattern <- ctx$schema$types[[class]]$pattern
    bad <- sum(!matches(x, pattern))
    if (bad > 0) {
      add(variant = "type", file = file, column = item$column, n_fail = bad,
          message = paste0("Documented as `", class, "` in `", item$id, "`, ",
                           "but the data hold other values."))
    }
  }

  # other CSV files of the dataset need a sheet as well
  if (identical(ctx$source, "folder")) {
    prefix <- paste0(ctx$nametag, "_")
    others <- ctx$unrecognised[startsWith(ctx$unrecognised, prefix) &
                                 !is_dictionary_csv(ctx, ctx$unrecognised) &
                                 !is_sday_extra(ctx, ctx$unrecognised)]
    for (other in others) {
      header <- read_header(file.path(ctx$path, other))
      id <- normalise_file_id(other, ctx$nametag)
      undocumented <- setdiff(header, data$variable[data$file == id])
      if (length(undocumented) > 0) {
        add(file = file, n_fail = length(undocumented),
            n_total = length(header),
            message = paste0(length(undocumented), " column(s) of `", other,
                             "` are not documented (sheet `", id, "`)."))
      }
    }
  }
  c(found$out, boolean_coding_findings(ctx, file),
    code_type_findings(ctx, file),
    boolean_name_findings(ctx, file),
    dictionary_statement_findings(ctx, file))
}

dictionary_statement_findings <- function(ctx, file) {
  data <- ctx$dictionary$data
  text <- dictionary_text(ctx)
  found <- new.env()
  found$out <- list()
  add <- function(variant, message) {
    found$out[[length(found$out) + 1]] <- finding("R15", variant = variant, file = file,
                                       message = message)
  }

  intervals <- any(vapply(ctx$tables, function(tab) {
    columns <- grep("^(part|cnt)_age_est_(min|max)$", names(tab), value = TRUE)
    any(!is.na(unlist(tab[columns])))
  }, logical(1)))
  if (intervals &&
        !any(grepl("inclusive|exclusive|not includ|exclud", text,
                   ignore.case = TRUE))) {
    add("age_convention", paste0(
      "Age intervals are used: the dictionary must state that the lower ",
      "bound is inclusive and the upper bound exclusive."
    ))
  }

  size <- get_column(ctx, "hh_common", "hh_size")
  if (any(!is.na(size) & !grepl("^[0-9]+$", size))) {
    entry <- dictionary_entry(ctx, "hh_common", "hh_size")
    if (!is.null(entry) &&
          (!identical(dictionary_type_class(entry$type[1]), "string") ||
             is.na(entry$values[1]))) {
      add("hh_size_type", paste0(
        "`hh_size` holds categories: the dictionary must give it data type ",
        "`string` and state the categories used."
      ))
    }
  }

  hh <- get_column(ctx, "participant_common", "hh_id")
  part <- get_column(ctx, "participant_common", "part_id")
  if (length(hh) > 0 && !anyNA(hh) && identical(hh, part)) {
    about_hh <- data[data$variable == "hh_id", , drop = FALSE]
    stated <- any(grepl("part_id", c(about_hh$description, about_hh$values),
                        fixed = TRUE)) ||
      any(grepl("hh_id", text, fixed = TRUE) &
            grepl("part_id", text, fixed = TRUE))
    if (!stated) {
      add("hh_id_statement", paste0(
        "`hh_id` equals `part_id` for every participant: the dictionary must ",
        "state that `hh_id` was set equal to `part_id`."
      ))
    }
  }
  found$out
}

# `NAMETAG_dictionary*.csv`: a CSV dictionary must not be published
is_dictionary_csv <- function(ctx, files) {
  pattern <- paste0("^", ctx$nametag, "_", ctx$schema$dictionary$basename)
  grepl(pattern, files, ignore.case = TRUE) &
    grepl("\\.csv$", files, ignore.case = TRUE)
}

# The survey-day file has no extra file
is_sday_extra <- function(ctx, files) {
  tolower(files) == tolower(paste0(ctx$nametag, "_sday_extra.csv"))
}
