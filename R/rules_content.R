# Content (plausibility) rules: R46-R48 ---------------------------------------------------------
#
# These rules test whether values make sense, not only whether they have the right format. They
# come from the content validation of the Flanders 2010 cleaning (V-checks in
# survey_flanders2010/code/validation) and use common-file columns only, because the guideline
# does not specify extra-file columns. Messages hold counts and row numbers, never identifiers.

valid_sday_dates <- function(x) {
  parsed <- as.Date(x, format = "%Y%m%d")
  ok <- !is.na(x) & !is.na(parsed) & format(parsed, "%Y%m%d") == x
  parsed[!ok] <- as.Date(NA)
  parsed
}

# R46: survey dates are plausible (not in the future, not before min_survey_year), all weekdays
# occur, dayofweek is filled when the date is known
rule_r46 <- function(ctx) {
  x <- get_column(ctx, "sday", "sday_id")
  if (is.null(x) || length(x) == 0) {
    return(NULL)
  }
  opt <- ctx$schema$options
  file <- file_label(ctx, "sday")
  d <- valid_sday_dates(x)
  known <- which(!is.na(d))
  out <- list()
  future <- which(!is.na(d) & d > Sys.Date())
  if (length(future) > 0) {
    out[[length(out) + 1]] <- finding(
      "R46", variant = "future", file = file, column = "sday_id",
      n_fail = length(future), n_total = length(known), rows = future,
      message = paste0(length(future), " survey date(s) lie in the future.")
    )
  }
  early <- which(!is.na(d) & as.integer(format(d, "%Y")) < opt$min_survey_year)
  if (length(early) > 0) {
    out[[length(out) + 1]] <- finding(
      "R46", file = file, column = "sday_id", n_fail = length(early),
      n_total = length(known), rows = early,
      message = paste0(length(early), " survey date(s) before the year ",
                       opt$min_survey_year, ": typing error in the year?")
    )
  }
  weekday <- as.POSIXlt(d)$wday
  if (length(known) >= opt$min_dates_for_weekday_check) {
    missing_days <- setdiff(0:6, weekday[known])
    if (length(missing_days) > 0) {
      out[[length(out) + 1]] <- finding(
        "R46", variant = "weekdays", file = file, column = "sday_id",
        n_fail = length(missing_days), n_total = 7,
        message = paste0(
          length(missing_days), " of the 7 days of the week never occur as ",
          "survey day (0 = Sunday ... 6 = Saturday: ",
          paste(missing_days, collapse = ", "), "). Fine for a survey that ",
          "only covers some days; otherwise check the dates."
        )
      )
    }
  }
  dow <- get_column(ctx, "sday", "dayofweek")
  if (!is.null(dow)) {
    gap <- which(!is.na(d) & is.na(dow))
    if (length(gap) > 0) {
      out[[length(out) + 1]] <- finding(
        "R46", variant = "dayofweek_missing", file = file,
        column = "dayofweek", n_fail = length(gap), n_total = length(known),
        rows = gap,
        message = paste0(length(gap), " row(s) have a survey date but no ",
                         "`dayofweek`: derive it from `sday_id`.")
      )
    }
  }
  bind_findings(out)
}

# R47: the optional holiday indicator is filled and consistent per date
rule_r47 <- function(ctx) {
  holiday <- get_column(ctx, "sday", "holiday")
  date <- get_column(ctx, "sday", "sday_id")
  if (is.null(holiday) || is.null(date)) {
    return(NULL)
  }
  file <- file_label(ctx, "sday")
  d <- valid_sday_dates(date)
  out <- list()
  gap <- which(!is.na(d) & is.na(holiday))
  if (length(gap) > 0) {
    out[[length(out) + 1]] <- finding(
      "R47", file = file, column = "holiday", n_fail = length(gap),
      n_total = sum(!is.na(d)), rows = gap,
      message = paste0(length(gap), " row(s) have a survey date but no ",
                       "`holiday` value: fill it from one calendar for the ",
                       "whole survey.")
    )
  }
  ok <- !is.na(d) & !is.na(holiday)
  per_date <- tapply(holiday[ok], date[ok],
                     function(v) length(unique(v)) > 1)
  mixed <- sum(per_date, na.rm = TRUE)
  if (mixed > 0) {
    out[[length(out) + 1]] <- finding(
      "R47", variant = "mixed", file = file, column = "holiday",
      n_fail = mixed, n_total = length(per_date),
      message = paste0(
        mixed, " date(s) have both TRUE and FALSE as `holiday`. Legitimate ",
        "when school holidays differ by region (state it in the dictionary); ",
        "otherwise use one calendar for all participants."
      )
    )
  }
  bind_findings(out)
}

# R48: contact content: work contacts of children, duplicated diaries
rule_r48 <- function(ctx) {
  contact <- ctx$tables[["contact_common"]]
  participant <- ctx$tables[["participant_common"]]
  if (is.null(contact) || is.null(participant) ||
        !"part_id" %in% names(contact)) {
    return(NULL)
  }
  opt <- ctx$schema$options
  file <- file_label(ctx, "contact_common")
  imputed <- get_column(ctx, "contact_extra", "cnt_imputed")
  cnt_id <- contact[[intersect(c("cnt_id", "cont_id"), names(contact))[1]]]
  is_imputed <- rep(FALSE, nrow(contact))
  if (!is.null(imputed) && !is.null(cnt_id) &&
        !is.null(ctx$tables[["contact_extra"]])) {
    extra <- ctx$tables[["contact_extra"]]
    extra_id <- extra[[intersect(c("cnt_id", "cont_id"), names(extra))[1]]]
    if (!is.null(extra_id)) {
      is_imputed <- extra$cnt_imputed[match(cnt_id, extra_id)] %in% "TRUE"
    }
  }
  out <- list()

  # work contacts of participants younger than the limit (age known exactly,
  # or the whole interval below the limit; the upper bound is exclusive)
  if ("cnt_work" %in% names(contact) &&
        "part_age_exact" %in% names(participant)) {
    exact <- to_number(participant$part_age_exact)
    upper <- if ("part_age_est_max" %in% names(participant)) {
      to_number(participant$part_age_est_max)
    } else {
      rep(NA_real_, nrow(participant))
    }
    young <- (!is.na(exact) & exact < opt$min_work_contact_age) |
      (is.na(exact) & !is.na(upper) & upper <= opt$min_work_contact_age)
    young_id <- participant$part_id[young]
    bad <- which(contact$cnt_work %in% "TRUE" & contact$part_id %in% young_id)
    if (length(bad) > 0) {
      out[[length(out) + 1]] <- finding(
        "R48", variant = "work_child", file = file, column = "cnt_work",
        n_fail = length(bad), n_total = sum(contact$cnt_work %in% "TRUE"),
        rows = bad,
        message = paste0(
          length(bad), " contact(s) of participants under ",
          opt$min_work_contact_age, " are work contacts (", length(unique(contact$part_id[bad])),
          " participant(s)). Probably fellow pupils or teachers reported as ",
          "work contacts, or a typing error in the age."
        )
      )
    }
  }

  # participants with the same contacts as another participant
  signature_cols <- setdiff(names(contact), c("part_id", "cnt_id", "cont_id"))
  keep <- which(!is_imputed)
  if (length(signature_cols) > 0 && length(keep) > 0) {
    entry <- do.call(paste, c(contact[keep, signature_cols, drop = FALSE],
                              sep = "|"))
    per_part <- split(entry, contact$part_id[keep])
    # short diaries and diaries of identical-looking entries match by chance
    # when the contact columns are coarse (age group, location): skip them
    per_part <- per_part[vapply(per_part, function(e) {
      length(unique(e)) >= opt$min_distinct_duplicate_diary
    }, logical(1))]
    signature <- vapply(per_part, function(e) paste(sort(e), collapse = ";"),
                        character(1))
    dup <- duplicated(signature) | duplicated(signature, fromLast = TRUE)
    if (any(dup)) {
      rows <- which(participant$part_id %in% names(signature)[dup])
      out[[length(out) + 1]] <- finding(
        "R48", variant = "duplicated_diary", file = file_label(ctx, "participant_common"),
        column = "part_id", n_fail = sum(dup), n_total = length(signature),
        rows = rows,
        message = paste0(
          sum(dup), " participant(s) with at least ",
          opt$min_distinct_duplicate_diary, " different contact entries have ",
          "exactly the same contacts as another participant: a diary entered ",
          "twice, or a multi-day diary that should have one `part_id` per day? ",
          "Can also be chance when the contact columns are coarse."
        )
      )
    }
  }
  bind_findings(out)
}
