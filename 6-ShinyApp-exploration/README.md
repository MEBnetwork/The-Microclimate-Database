# MDB fixed report workflow

Keep `App.R`, `summary_report.Rmd`, and `submission_report.Rmd` in the same working directory. Start R from that directory.

## PostgreSQL configuration

The original script included a database password in plaintext. Rotate that password and set environment variables (preferably in a private `.Renviron` file, not in source control):

```
MDB_HOST=your_database_host
MDB_PORT=5432
MDB_USER=your_database_user
MDB_PASSWORD=your_new_database_password
```

Restart R after editing `.Renviron`. Do not commit the file.

## Requirements

Install the R packages already used by the app, plus `rmarkdown`, `knitr`, `openxlsx`, and a LaTeX distribution supporting `xelatex` (e.g. TinyTeX). If necessary, in R: `tinytex::install_tinytex()`.

Run `shiny::runApp(".")` from this folder, or open `App.R` and run it with this folder as working directory.

## Changes

- Repaired malformed submission YAML.
- Replaced undefined `params$DF`, `params$report`, and `params$hash` references with actual filter/table summaries.
- Fixed Shiny button ID collision (`ask_data` action versus `submissionreport` download).
- Replaced obsolete/missing report input names with current UI input names.
- Rendered directly to PDF, without hard-coded Windows MiKTeX paths.
- Removed unnecessary `collect()` calls from in-memory data frames.
- Moved credentials to environment variables.

**Limitations:** The app's other existing filters and reactive behavior have not been comprehensively repaired. Report PDFs have not been run against the live database or LaTeX installation in this environment. Some UI controls are displayed but not enforced in `filtered_sites()`; the reports explicitly disclose this.
