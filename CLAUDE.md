# contactdataformat: checker for the SOCRATES contact data guidelines

R package with `check_contact_data()` (one dataset folder) and `run_check()` (one or many folders, reports plus `check_summary.csv`). It checks a social contact survey dataset against the guidelines, which live in a separate Overleaf clone, `../contact_data_guidelines/main.tex`. The schema `inst/schema/socrates-guidelines-1.0.yaml` is the machine-readable form of those guidelines and is the single source for variables, options, rule thresholds and `decisions:`; `open_decisions()` lists what is still undecided.

This repository is **public**. Keep this file, code, tests and commit messages free of real survey data, participant identifiers, geography values and local paths to restricted data.

## Start here
- State, open decisions and next steps (guideline 2.0): `../contact_data_guidelines/PLAN_checker_261222.docx` (source: `../contact_data_guidelines/_md_source/PLAN_checker_261222.md`), then `NEWS.md`.
- Rule table, appendix and wording of every rule are in `main.tex`; the checker and the text must stay aligned (thresholds, messages, `guideline_ref` pointing to `main.tex` sections).

## Layout
- `R/rules_files.R`, `rules_record.R`, `rules_values.R`, `rules_cross.R`, `rules_heuristic.R`, `rules_content.R`, `rules_zenodo.R`: one file per rule family (content rules R46-R48 check plausibility of values, on common-file columns only).
- `R/schema.R` loads the schema, `read.R` reads files and dictionaries, `check.R` runs the rules, `report.R` and `run_check.R` write reports, `example.R` builds the synthetic example dataset.
- `tests/testthat/`: tests use synthetic fixtures only (`helper-fixtures.R`, `fixtures/`). `dev/` (git-ignored) is an archive of old data-cleaning scripts, runners and runs: do not use it and add nothing to it. Runs on real datasets and their reports go to `../contact_data_guidelines/test/`.

## Format decisions to keep (do not re-derive)
- Report status `MANDATORY UPDATES NEEDED` replaces FAIL; `passed` is unchanged.
- Files: one participant common file and one contact common file (R01 error on more than one; socialmixr row-binds every `_participants?_common*.csv`). The survey-day file has no extra file; extra day variables go in `participant_extra`.
- `cnt_age_multi` is dropped (a dataset that still has it gets an R05 message, variant `retired`).
- Booleans TRUE/FALSE only; dates YYYYMMDD; `country` never NA; `dayofweek` 0 = Sunday, 1 = Monday.
- `hh_size` may be a count, `5+` or `nursing home`; other text is an error.
- Dictionary: sheet per file named like the suffix, header `variable | description | type | values` in row 1, types `integer, numeric, string, boolean, date, code`, values as `code = label`. Other layouts are still read and reported as R15 notes (variants `layout`, `type_word`). A `.csv` dictionary is still accepted (A11, decided not built). Office lock files `~$...` are ignored.
- NAMETAG recommended `NAME_YEAR[_SUFFIX]`. R36 (Zenodo metadata) gives no finding for a local folder, checks a downloaded `NAMETAG_reference.json`, and `check_zenodo_record()` is optional (only the record number goes to the network; no live call has been run).
- R05 messages say the fix (rename, remove, or move to the extra file). R03 is removed.

## Open and not built
- Reports in `dev/test_runs_latest/` and the Word `REPORT_*` files predate the current rules: re-run `run_check()` before quoting numbers.
- Not built: check of the city file (A12), `holiday` consistency beyond R47, A10 (tables generated from the schema plus CI), rules R28-R33 and R37, `upgrade_legacy()`. The R01 message for a stray `validation_report_*.csv` should say it is checker output.
- Undecided: location rule for partly-NA patterns, dictionary template file, `part_age` note to warning.

## Workflow
- Before committing: `devtools::test()` (last known: 528 pass, 1 skip because `CONTACTDATAFORMAT_FLANDERS_DIR` is not set; verify), `devtools::document()`, `lintr::lint_package()`; `devtools::check()` before a release. Add a `NEWS.md` entry for every user-visible change and a test for every new rule or fix.
- Real data never goes in this repo; local data paths belong in `dev/`. Messages hold counts and row numbers, never identifiers or geography values.
- Do not commit or push unless the user asks. Guidelines text (`main.tex`) may be edited when the user asks; fetch first because the user also edits it in Overleaf. Never edit `email_structure.tex`.
- One outcome per session, no model change inside a session, no polling. Notes for the user are Word (.docx) with markdown only as hidden source. Write a handover when the context passes about 150k.
