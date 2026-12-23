# contactdataformat

Check whether a social contact survey dataset follows the
[SOCRATES data-formatting guidelines](https://socialcontactdata.org), the file
layout read by the [socialmixr](https://github.com/epiforecasts/socialmixr)
package and the SOCRATES tools.

> **Status: version 2.0, for guideline version 2.0 (22 December 2026).** The
> schema encodes that text; choices that are still open are listed by
> `open_decisions("open")`. The package is developed standalone and may later
> move into `contactsurveys` or `socialmixr`.

## Installation

```r
# install.packages("pak")
pak::pak("lwillem/contactdataformat")
```

## Usage

[Checking a dataset](vignettes/checking-a-dataset.Rmd) walks through a check
from start to finish, and the [rule catalogue](vignettes/rules.Rmd) says what
each rule checks and how to fix a finding. In short:

```r
library(contactdataformat)

run <- run_check("path/to/folder")   # one dataset folder, or a folder with one sub-folder per dataset:
                             # checks, writes a report per dataset + check_summary.csv, prints the summary
# example script for RStudio: system.file("examples", "run_check_example.R", package = "contactdataformat")

report <- check_contact_data("path/to/NAMETAG_dataset_folder")   # one dataset, nothing written
report                       # status PASS / PASS WITH WARNINGS / MANDATORY UPDATES NEEDED (errors must be fixed; a dataset with only warnings can be submitted)
summary(report)
as.data.frame(report)        # findings: rule_id, severity, file, column, ...
report_write(report, "report.md")   # or .csv / .json

list_rules()                 # the rules (classes A, X, H, M)
vignette("rules", package = "contactdataformat")   # what each rule checks and how to fix it
open_decisions("open")       # guideline choices that are still open
check_contact_data(path, waive = c(R21 = "group contacts are documented"))   # waive a rule, with a reason
check_contact_data(path, smoke_test = FALSE)  # do not load with socialmixr (on by default)
check_contact_data(path, existing = TRUE)     # softer rules, see below
```

`check_tables()` runs the same rules on data frames in memory;
`use_template()` writes an empty submission skeleton; a dataset carries no
study metadata file (the study information is in the Zenodo record and the
dictionary) and at most one `.json`, because socialmixr reads the first
`.json` file of a dataset as its citation; `example_survey()` and
`write_survey()` create a synthetic valid dataset.

Every check of a folder also loads it with `socialmixr` and computes a contact
matrix, when `socialmixr` is installed (rules R22 and R35). `socialmixr` merges an
extra CSV file only if it shares a column with the participant or contact table
and the merge does not duplicate rows. A guideline file that cannot be merged is
an error, another CSV file a note.

## Files in a dataset

One folder per dataset, with every file named `<NAMETAG>_<name>`, for example
`DOE_2012_BELGIUM_participant_common.csv`.

| File | Required |
|---|---|
| `participant_common.csv`, `contact_common.csv`, `hh_common.csv`, `sday.csv` | yes |
| `dictionary.xlsx` (or `.xls`) | yes |
| `participant_extra.csv`, `contact_extra.csv`, `hh_extra.csv` | no |
| `participant_location.csv` | no |

`use_template()` writes an empty skeleton with the required files.

## Reading the report

| Finding | Meaning |
|---|---|
| error | breaks a "must" or a required format of the guideline; fix it |
| warning | a recommendation, the dictionary layout, a privacy risk or an unlikely value; check it |
| note | information only |

A dataset with at least one error gets the status `MANDATORY UPDATES NEEDED`.
With only warnings it is `PASS WITH WARNINGS` and can be submitted, and without
either it is `PASS`. Findings give counts and row numbers.

## New submissions and existing datasets

By default the rules for a **new submission** apply: every "must" of the
guideline is an error. For a dataset that was **published before** version 2.0,
use `existing = TRUE` (also in `run_check()`). An error then remains only where
the data cannot be read, linked or loaded (missing participant or contact file,
missing or duplicated keys, broken links, a file that `socialmixr` cannot load or
merge). Every other error is a warning. The list is the `existing_datasets` block
of the schema.

## Writing the CSV files

Quote a field only when its value needs it (for example when it contains a
comma). `write.csv()` quotes all text by default, which the checker reports as an
error. `write_survey(tables, path, nametag)` writes a list of data frames in the
expected format, with missing values as `NA`; `example_survey()` shows the
structure of that list.

## What is checked

| Class | Meaning | Examples |
|---|---|---|
| A | automatic, schema driven | file names, columns, types (booleans are `TRUE`/`FALSE` only, `0/1` is an error), allowed values (`country` is required and never `NA`; text for several countries or a region is a warning), age encoding (0-120), quoting, booleans, dates and ages in extra columns, codes and statements the dictionary must give, yes/no variables documented as 0/1 or yes/no, categories not typed `code`, location logic, survey-day dates, key uniqueness, privacy scan, socialmixr smoke test and merge simulation |
| X | automatic, cross-table | extra files vs common files, foreign keys, dictionary coverage, household size, panel ids (one individual per `panel_id`: same gender, plausible exact age), common-file variables in extra files, other CSV files that socialmixr would merge |
| H | heuristic, mostly warnings | contact counts, share of missing ages and of missing survey dates, implausible household size (above 20), columns that are entirely `NA`, personal-identifier column names (e-mail, phone, names) |
| H | plausibility of values, warnings | survey dates in the future or very old, `dayofweek` and `holiday` filled when the date is known, work contacts of young children, identical contact diaries |
| M | manual checklist | documented conventions, Zenodo dataset content |

The checker also reads a dictionary with a deviating file name (for example
`NAMETAG_data_dictionary.xlsx`), reports the name as an error and still checks
its content, and names near-miss column names (`Cnt_Gender`) in its messages.

Rule R37 (covered by R05) is in the catalogue but not implemented. Rule R36 (Zenodo metadata) gives no finding for a local folder; it checks the `NAMETAG_reference.json` of a folder downloaded with contactsurveys, and `check_zenodo_record()` (optional) checks a published dataset by DOI. **Rule R27 warns about postal codes,
addresses, coordinates and municipalities** in a public dataset, because of the
risk of reidentification. It also warns about a file named `restricted` inside
the dataset folder, because `socialmixr` merges every CSV that shares a column
name with the main tables.

## Privacy

The package ships no real survey data. Tests use synthetic fixtures. Report
messages do not quote participant, household or panel identifiers or geography
values, so a report can be shared with the data provider. To test against a
local export of real data, point to it with an environment variable (the
relevant tests are skipped when it is unset):

```sh
CONTACTDATAFORMAT_FLANDERS_DIR=/path/to/export Rscript -e 'devtools::test()'
```

## Smoke tests

The tests that load synthetic data with `socialmixr` run with
`devtools::test()` and on GitHub. Two further tests run on your own machine
only, because they depend on CRAN and Zenodo. One fails when `socialmixr` or
`contactsurveys` is older than the CRAN release. The other downloads a published
survey with `contactsurveys` and checks it, and runs only on request:

```sh
CONTACTDATAFORMAT_SMOKE_DOI=10.5281/zenodo.3874557 Rscript -e 'devtools::test(filter = "smoke")'
```

## Versioning

The package `MAJOR.MINOR` equals the guideline version it implements
(`2.0.z` implements guideline `2.0`); the third number counts checker fixes.
`guideline_versions()` lists the bundled schemas, and every report notes
the package version, guideline version and schema hash.

## Licence and contributing

MIT. See [CONTRIBUTING.md](CONTRIBUTING.md).
