# contactdataformat 2.0.0 (unreleased)

Implements guideline version 2.0 (23 December 2026).

## Changes that affect results

* The `socialmixr` smoke test now runs by default (`smoke_test = TRUE` in
  `check_contact_data()` and `run_check()`): a dataset that `socialmixr` cannot
  load, or that changes row counts on loading, is reported (R22, R35).
  Identifiers and other sensitive values in `socialmixr` messages are replaced
  by `<value>`. An extra CSV file that `socialmixr` cannot merge is a note.
* Where the guideline says "must", the finding is an error: placeholder values
  (R07), a `dayofweek` that differs from `sday_id` (R12), the legacy spellings
  `cont_id` and `part_age` (R05), `cnt_imputed` other than TRUE/FALSE (R23),
  common-file variables in an extra file (R06), and Zenodo title, creators and
  version (R36).
* New argument `existing = TRUE` with softer rules for datasets published
  before version 2.0: errors remain only where data cannot be read or linked.
* Ages and age bounds are accepted up to 120 (was 110).
* An age interval needs both bounds: one bound alone is an error (R10, variant
  `open_interval`; was accepted). Close an open-ended category with a number
  (`0` without a lower bound, a realistic upper bound such as `100`) and state
  it in the dictionary. The example dataset now writes its intervals with an
  exclusive upper bound (30-40, was 30-39).
* `dayofweek` has the dictionary type `code` (was `integer`, guideline commit
  `4565627`). A dictionary that says `integer` gets a warning (R15), the codes
  0-6 must be listed in `values` (R14), and text such as a day name is an R09
  error (was R08). The template written by `write_template()` lists the codes.
* A Zenodo version without `v` (`1.0`, `2`) is accepted (R36).
* Warnings where the guideline text sets no requirement (were errors): postal
  codes, addresses, coordinates and municipalities (R27), a file named
  `restricted` in the dataset folder (R27), direct identifier column names
  (R26), and a table under another file name such as `contacts_common` (R01).
* Location information (guideline commit `510969f`): in `participant_extra` or
  in `NAMETAG_participant_location.csv` (one row per `part_id`, free columns).
  `check_tables()` has a `participant_location` argument. Planned rules R28-R33
  are removed.
* Dictionary types are `string`, `code`, `integer`, `numeric`, `boolean`
  (no `date`); identifiers, `sday_id` and booleans documented as `integer` are
  a warning.
* Another CSV file that starts with the NAMETAG is allowed (R01 note; R34
  warning when socialmixr would merge it).
* Rule R38 (integer or string identifiers) is removed.

## Rule catalogue

* New vignette `vignette("rules")`: for every rule and every kind of finding,
  what is checked, how to fix it and the severity for new and existing
  datasets. It is built from the schema, where each rule now has a `catalogue`
  block.

## New checks

* Errors: fields quoted without need, including booleans (R04); a
  `sday_extra` file and a CSV dictionary next to the spreadsheet (R01); a column
  in two files and `panel_id` outside `participant_extra` (R06); in extra
  columns, booleans other than TRUE/FALSE, dates other than YYYYMMDD, ages with
  decimals and decimal commas (R08); codes not listed in the dictionary (R14);
  other CSV files without a dictionary sheet, and missing statements on age
  intervals, categorical `hh_size` and `hh_id = part_id` (R15).
* Warnings: dictionary layout, type words, variable order and extra spaces (R15).
* Warning: a yes/no variable documented with the codes 0/1 in the dictionary,
  also for extra columns not typed `boolean` (R15, variant `boolean_coding`).
  The same holds for values given as yes/no (`Yes, No`, `y/n`).
* Warning: a column of an extra file typed `string`, `integer` or `numeric`
  whose `values` lists the categories in the data (a quoted or comma-separated
  list, or `code = label`) should be a `code` (R15, variant `code_type`).
* Warning: an extra column that the guideline appendix gives as boolean
  (`is_facemask`, `medical_risk`, `cnt_shop`, ...) is documented with another
  type (R15, variant `boolean_name`).

## Fixes

* Codes separated by spaces only in `values` (`1 = a 2 = b`) are all read; R14
  no longer reports the second and later codes as undocumented.
* R19 compares `hh_size` with the number of individuals among the participants
  of a household, counted by `panel_id` where present and otherwise by
  `part_id`. Panel and multi-day surveys, with one `part_id` per wave or diary
  day, are no longer flagged for every household.
* Messages no longer quote participant, household or panel identifiers, nor
  rows quoted by the CSV reader.
* Tables named `contacts_common`, `participants_common` or `household_common`
  are now checked; the file name is a warning.
* A folder with several NAMETAG prefixes: every prefix with participant and
  contact files is checked.
* A badly formatted `sday_id` and a misnamed dictionary are reported once.
* `write_survey()` and `use_template()` write an `.xlsx` dictionary, quote
  only where needed and explain the gender codes.
* Messages say "dataset" and "row", not "record".
* The RStudio example script runs the `socialmixr` smoke test, like the default.

# contactdataformat 1.0.0 (development, never released)

* Adds `run_check()`: one call that checks a dataset folder, or every dataset
  sub-folder of a parent folder, writes the reports (`csv`, `md`, `json`) and
  `check_summary.csv` outside the dataset folders, and prints the summary. An
  example script for RStudio is installed in `inst/examples/run_check_example.R`.

## 26 Nov 2026 (checker and guideline text)

* New content rules from the Flanders 2010 validation, on common-file columns only: R46 (survey dates plausible, weekdays occur, `dayofweek` filled), R47 (`holiday` filled, one value per date) and R48 (no work contacts of participants under 16, identical diaries). They start as warnings or notes; thresholds are schema options. The synthetic example has no work contacts for children.
* The report status `FAIL` is now `MANDATORY UPDATES NEEDED` (`passed` is unchanged).
* `cnt_age_multi` is dropped from the contact file (decision Q52): it only
  labels `cnt_age_est_min`/`cnt_age_est_max` and socialmixr does not use it.
  A dataset that still has it gets a specific R05 message (variant `retired`).
* R01: more than one file that socialmixr treats as a participant or contact
  common file (`_participants?_common*.csv`) is an error (variant `duplicate_common`).
* R05: the message for a column outside the specification says what the fix
  is: rename a misspelling (`cnt_others`), remove a column that belongs to
  another table (`sday_id`), or move a survey-specific variable to the extra file.
* The manual item R03 (NAMETAG content) is removed.
* Survey-day file: no extra file (one row per participant); R05 points to
  `participant_extra` for survey-specific day variables and names near-misses
  (`is_holiday` for `holiday`, `round` for `wave`, `weekday` for `dayofweek`).
* Schema references (`guideline_ref`) now point to sections of `main.tex`;
  internal review ids are removed from descriptions and the manual checklist.
* R36 (Zenodo metadata) is built. A local folder has no Zenodo metadata and
  gets no finding; a folder downloaded with contactsurveys is checked through
  its `NAMETAG_reference.json`, and the new optional `check_zenodo_record()`
  checks a published record (DOI, record number, URL or saved JSON; the network
  is used only for a DOI, and only the record number is sent).
* `hh_size` may be categorical (decision Q54): a count, an open-ended category
  `5+`, or `nursing home`; other text is an error (R08).
* Dictionary layout (decision Q53): the guideline asks for the header
  `variable | description | type | values` in row 1 and the types `integer`,
  `numeric`, `string`, `boolean`, `date`, `code`. R15 reports other layouts and
  type words as notes (variants `layout`, `type_word`) and names the column a
  misspelled dictionary entry looks like.
* Dictionary reader: a sheet may start with a title block; the header row is
  searched in the first 20 rows, `Allowed values / coding` is accepted, and
  Office lock files (`~$...`) are ignored.

## Guideline version 1.0 (draft)

* First working version. The package version follows the guideline version it
  implements: `MAJOR.MINOR` equals the bundled schema version, the third number
  counts checker fixes (`1.0.z`).
* Adds `check_contact_data()` and `check_tables()` returning a
  `socrates_report`, with `print()`, `summary()` and `as.data.frame()` methods
  and `report_write()` to Markdown, CSV and JSON.
* Adds the bundled schema `socrates-guidelines-1.0.yaml` as the single source
  of truth, and `list_rules()`, `guideline_versions()`, `open_decisions()`.
* Implements automatic (class A), cross-table (class X) and heuristic (class H)
  rules, a manual checklist (class M), `waive` with reasons, and a privacy rule
  (R27) that keeps restricted geography out of the public record.
* Aligned with sections 6A.7/6A.8 of the guideline review: optional columns
  may be absent, column order is not enforced by default, booleans are
  `TRUE`/`FALSE` (legacy `0/1` gives a warning, see below), study metadata is
  a YAML file (socialmixr reads the first `.json` of a record as its
  citation), and record-hygiene rules R34 (CSV files that
  socialmixr would merge), R35 (merge simulation, with `smoke_test = TRUE`),
  R38 (identifier types) and R39 (`diary_weight`) are implemented.
* Study metadata file dropped (25 Nov 2026): no `NAMETAG_metadata.yaml` is
  required, rule R24 and the `metadata` argument of `check_tables()` are
  removed, and R27 no longer has a declared geography level (municipality,
  city and NIS columns are always flagged). The manual item for the Zenodo
  record content is now R25g.
* NAMETAG form is a recommendation (25 Nov 2026): R02 is a note for a name
  that is not `NAME_YEAR_COUNTRY[_SUFFIX]` (including the year-first legacy
  prefix) and an error only if the name cannot be a file name prefix. The same
  prefix on every file stays a hard rule (R01): files with different prefixes, and a CSV outside the file set whose name does not start with the NAMETAG, are errors; other CSV files that start with the NAMETAG (e.g. `NAMETAG_timeuse.csv`) stay a warning.
* Dictionary format enforced (25 Nov 2026): the dictionary of the published record must be `.xlsx` or `.xls`; a `.csv` dictionary is still read, so the dictionary checks run, but is an R01 error. Country codes stay ISO 3166-1
  alpha-2 only (R09).
* Date format (25 Nov 2026): `sday_id` is `YYYYMMDD` (eight digits, as in
  POLYMOD), not ISO `YYYY-MM-DD`; ISO and dotted dates are errors.
* Contact ID: `cnt_id` is canonical and `cont_id` is an accepted legacy alias
  (also `part_age` for `part_age_exact`); the schema `aliases` field lists
  accepted spellings, `common_mistakes` only gives hints. New rule R40: a
  record must use one spelling of the contact ID in `contact_common` and
  `contact_extra`.
* Booleans: `TRUE`/`FALSE` is the only canonical form for new datasets.
  Integer or quoted `0`/`1` (legacy: POLYMOD, CoMix, Zenodo v1.2; also `1`/`2`
  for `phys_contact`) is reported as a warning by R08 (variant
  `legacy_boolean`): socialmixr still reads it, so published records stay
  checkable. Text codes (`Y`/`N`, `T`/`F`, `yes`/`no`) remain errors. The
  severity is a schema setting.
* Optional `holiday` column in the survey-day file (`sday`): TRUE if the diary
  day falls in a school holiday that applies to the participant (regional,
  not a public-holiday flag), FALSE otherwise, `NA` if the date is unknown.
  It follows the boolean rule (R08: `TRUE`/`FALSE`, `0`/`1` accepted, `Y`/`N`
  is an error); quoted `"0"`/`"1"` strings as in Zenodo v1.2 give the legacy
  warning described below. When the column is present, a manual checklist item
  (R25) asks that its definition is documented in the dictionary.
  `example_survey(with_holiday = TRUE)` adds it to the synthetic example.
* Dictionary: `.xls` is accepted like `.xlsx` (and `.csv`); the reader also
  understands the header names of the Zenodo dictionary template ("Data
  repository name", "Variable label", "Variable Type", "Value labels"),
  folds value labels spread over several rows into the variable above, and
  reports an unreadable spreadsheet as a note instead of failing.
* Additions from the comparison with `other_code/validate_socrates.R` and the
  three test datasets (25 Nov 2026):
  * R42 (warning): `hh_size` above `options$max_plausible_hh_size` (20).
  * R07: missing-value tokens are matched case-insensitively and trimmed;
    `unknown`, `missing`, `n.a.` added to the token list.
  * R01/read: a dictionary that starts with the NAMETAG but is named otherwise
    (`NAMETAG_data_dictionary.xlsx`, `NAMETAG_DICTIONARY.xlsx`) is reported
    (error) and still read, so R14/R15 run; it no longer produces a second
    NAMETAG candidate.
  * R05: the "missing column" message names a near-miss column (case, spaces,
    punctuation, one character off), not only the listed common mistakes.
  * R20 (variant `summary`, note): number of panel individuals and records per
    individual. `panel_id` is also read from `sday` when a submission put it
    there.
  * R43 (note; warning when all location columns are `NA`): columns that are
    entirely `NA`.
  * R44 (warning): share of participants without `sday_id` above
    `options$max_share_missing_sday` (5%), with the number that reported
    contacts.
  * R45 (warning): one `panel_id` keeps its `part_gender`, and its exact age
    follows the survey dates (no decrease, no larger jump than the time
    elapsed).
  * R10 (variant `empty_interval`, warning): equal lower and upper bound; the
    upper bound is exclusive, so the interval is empty.
* Decisions of 25 Nov 2026 (evening):
  * Booleans coded `0`/`1` (and `1`/`2` for `phys_contact`) are now an error
    (R08 variant `legacy_boolean`, was a warning); the message names the
    conversion. Published records that use 0/1 fail until converted.
  * `country` is required and never `NA`: a literal `NA` is an error (the
    alpha-2 code of Namibia is not accepted; write `NAM`), and the error message
    says so. A value that is not an ISO alpha-2 code is a warning (R09 variant
    `text`): text is allowed for several countries or a region.
  * R26: direct personal identifiers (first/last name, e-mail, phone, birth
    date, ssn, passport, iban) are an error (variant `direct`); the token `name`
    alone (`school_name`, `dayofweek_name`) stays a warning. R27 (geography
    columns) was already an error; value-based ZIP/coordinate guesses stay
    warnings.
* Catalogued but not yet implemented: R28-R33 (content of a restricted
  geography file), R36 (Zenodo record metadata, needs network) and R37
  (silent-failure columns, currently covered by R05).
