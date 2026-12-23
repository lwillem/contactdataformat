# contactdataformat: checker for the SOCRATES contact data guidelines

R package with `check_contact_data()` (one dataset folder) and `run_check()` (one or many folders, reports plus `check_summary.csv`). It checks a social contact survey dataset against the guidelines, which live in a separate Overleaf clone, `../contact_data_guidelines/main.tex`. The schema `inst/schema/socrates-guidelines-2.0.yaml` is the machine-readable form of those guidelines and is the single source for variables, options, rule thresholds and `decisions:`; `open_decisions()` lists what is still undecided.

This repository is **public**. Keep this file, code, tests and commit messages free of real survey data, participant identifiers, geography values and local paths to restricted data.

## Important rule
**Working here means updating the checker code in this repository, and nothing else.** Do not change any file outside it: not `main.tex` or other guideline documents, not datasets, not data-cleaning scripts, not other repositories. Reading them is fine. Put output of test runs in the session's temporary folder. When something outside needs a change (guideline wording, a dataset fix), describe it in the chat or in the plan and leave it to the user.

## Start here
- Where it stands (23 December 2026): 2.0.0 is on `main` (pull requests up to 6), not released. The rule catalogue vignette (`vignettes/rules.Rmd`) is in pull request 7, still open. The closed age bounds rule is on branch `closed-age-bounds`, stacked on that branch. Next: merge both, then release.
- State, open decisions and next steps (guideline 2.0): `dev/PLAN_checker_261222.docx` (source: `dev/PLAN_checker_261222.md`, git-ignored), then `NEWS.md`.
- Rule table, appendix and wording of every rule are in `main.tex`; the checker and the text must stay aligned (thresholds, messages, `guideline_ref` pointing to `main.tex` sections).

## Layout
- `R/rules_files.R`, `rules_record.R`, `rules_values.R`, `rules_cross.R`, `rules_heuristic.R`, `rules_content.R`, `rules_zenodo.R`: one file per rule family (content rules R46-R48 check plausibility of values, on common-file columns only). `rules_dictionary.R` holds the dictionary and extra-column helpers (R08, R14, R15, including the type warnings on `values`), `smoke.R` the `socialmixr` rules R22 and R35.
- `R/schema.R` loads the schema, `read.R` reads files and dictionaries, `check.R` runs the rules, `report.R` and `run_check.R` write reports, `example.R` builds the synthetic example dataset, `catalogue.R` fills the rule catalogue (`vignettes/rules.Rmd`), `utils.R` holds shared helpers.
- `tests/testthat/`: tests use synthetic fixtures only (`helper-fixtures.R`, `fixtures/`). `dev/` (git-ignored) is an archive of old data-cleaning scripts, runners and runs: apart from the current plan, do not use it and add nothing to it, unless the user points to a folder there (e.g. a local dataset to check: read it, print counts only). Real datasets may be read for testing; reports from such runs go to the session's temporary folder.

## Format decisions to keep (do not re-derive)
- Guideline 2.0 text wins (aligned with commit `e65d89b`). "Must" and required formats = error; recommendations and dictionary layout = warning. `existing = TRUE` (published datasets) keeps errors only for unreadable or unlinkable data (`existing_datasets` in the schema).
- Report status `MANDATORY UPDATES NEEDED` replaces FAIL.
- Files: one participant and one contact common file; `contacts_common`, `household_common` are read and their name is a warning. The survey-day file has no extra file. Location columns in `participant_extra` or `NAMETAG_participant_location.csv`; geography is a warning (R27).
- Ages 0-120. An age interval needs both bounds (R10 error); the checker cannot tell which categories were open-ended, so the dictionary statement on them is a manual item (R25b). Booleans TRUE/FALSE only; dates YYYYMMDD; fields quoted only when needed; `country` never NA; `dayofweek` 0 = Sunday. `hh_size` is a count, `5+` or `nursing home`.
- Dictionary: sheet per file, header `variable | description | type | values`, types `integer, numeric, string, boolean, code`.
- Messages never quote identifier or geography values (schema types with `sensitive: true`); for extra columns they give counts only.
- A yes/no variable documented with codes 0/1 is a warning (R15 `boolean_coding`): codes exactly 0 and 1, and a boolean type or yes/no-like labels. Values given as `Yes, No`, `y/n` or `t/f` get the same warning.
- An extra column typed `string`, `integer` or `numeric` whose `values` lists most of the categories in the data is a warning to use `code` (R15 `code_type`); numbers need `code = label`.
- Extra columns the guideline appendix gives as boolean (`boolean_columns` in the schema, e.g. `is_facemask`) are asked to be `boolean` (R15 `boolean_name`, warning), not `code`. The list follows the appendix of `main.tex`.
- These type warnings read `values`: a column with an empty cell, or with labels spelled differently from the data, is not flagged.
- The `socialmixr` smoke test is on by default (`smoke_test = TRUE`). A guideline file that cannot be merged is an error, another CSV file a note. Text from other packages goes through `hide_sensitive_values()`.
- Every kind of finding has a `catalogue` entry (`check`, `fix`) under its rule in the schema, with option thresholds written as `{option_name}`. A finding without an entry fails the tests (`tests/testthat/setup-catalogue.R`). Age, duration and code ranges and the `hh_size` placeholder are typed into these texts: change them together with the schema.
- No rule is stricter than the text: identifier column names (R26), a `restricted` file (R27) and other table names (R01) are warnings.

## Open and not built
- Before the release: the user reads the catalogue `check` and `fix` texts. A report shows the rule id and no variant name, so an entry is matched by its message.
- Not decided: reserved names for derived contact counts (`n_contacts`, `n_contacts_<location>`), see the plan.
- Not run: live `check_zenodo_record()` call, and the download test in `test-smoke.R`.

## Workflow
- Smoke tests: the `socialmixr` tests on synthetic data also run on CI; the version and download tests (`test-smoke.R`) are local only. The download test needs `CONTACTDATAFORMAT_SMOKE_DOI` and the user's go-ahead for the download.
- After a rule change, count what it does on the test datasets: run a copy of `../contact_data_guidelines/test/regression.R` that writes to the session's temporary folder, and print counts only.
- Before committing: `devtools::test()` (last known: 898 expectations pass, 2 skips: `CONTACTDATAFORMAT_FLANDERS_DIR` and `CONTACTDATAFORMAT_SMOKE_DOI` are not set; verify), `devtools::document()`, `lintr::lint_package()`; `devtools::check()` before a release. Add a `NEWS.md` entry for every user-visible change and a test for every new rule or fix.
- Real data never goes in this repo; local data paths stay outside the package. Messages hold counts and row numbers, never identifiers or geography values.
- Do not commit or push unless the user asks. On `main`, branch first; merge through a pull request.
- CI (`R-CMD-check`, `lint`) runs on pull requests into `main` and on `main`. Lint the way CI does, with the package installed: `R CMD INSTALL --library=<temp> .`, then `lintr::lint_package()` with that library first in `.libPaths()`; `load_all()` alone hides findings.
- One outcome per session, no model change inside a session, no polling. Notes for the user are Word (.docx) with markdown only as hidden source. Write a handover when the context passes about 150k.
