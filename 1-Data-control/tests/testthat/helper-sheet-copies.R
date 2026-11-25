# Fixtures for the tests of a sheet given twice (test-sheet-copies.R,
# test-app-sheet-copies.R, test-ts-conflict-sheets.R): ExamplePass cut and
# edited so that a sheet is given twice, e.g., as a second sheet in the workbook
# (.wb) or as a separate CSV file next to it (.csv).

.ex <- function() testthat::test_path("fixtures", "ExamplePass.xlsx")
.ex_sheet <- function(s) as.data.frame(readxl::read_excel(.ex(), sheet = s))
.ex_sheets <- function() {
  sh <- readxl::excel_sheets(.ex())
  stats::setNames(lapply(sh, .ex_sheet), sh)
}
.write_xlsx <- function(path, sheets) {
  wb <- openxlsx::createWorkbook()
  for (s in names(sheets)) {
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, sheets[[s]])
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  path
}
# ExamplePass as <id>.xlsx in `dir`, with sheets replaced or added from `set`.
.wb <- function(dir, id = "Demo", set = list(), drop = character(0)) {
  sh <- .ex_sheets()
  for (s in names(set)) sh[[s]] <- set[[s]]
  sh <- sh[setdiff(names(sh), drop)]
  .write_xlsx(file.path(dir, paste0(id, ".xlsx")), sh)
}
.csv <- function(dir, name, df) {
  p <- file.path(dir, name)
  utils::write.csv(df, p, row.names = FALSE, na = "")
  p
}
# A second logger: Metadata with a second row, its readings on their own.
.two_loggers <- function() {
  md <- .ex_sheet("Metadata")
  row2 <- md[1, , drop = FALSE]
  row2$meta_id <- 2
  row2$Raw_data_identifier <- "DemoPlot1B_Temperature"
  ts2 <- .ex_sheet("Raw time series data")
  ts2$Raw_data_identifier <- "DemoPlot1B_Temperature"
  list(md = rbind(md, row2), ts2 = ts2)
}
# A People copy that cannot pass: no last name (a Critical), and a meta_id that
# tells it apart from the workbook's copy.
.people_bad <- function() { p <- .ex_sheet("People"); p$meta_id <- "99"; p$Lastname <- NA; p }
.norm <- function(paths, copies = NULL)
  suppressMessages(normalise_structure(load_files(paths), paths = paths,
                                       copies = .mdb_check_sheet_copies(copies)))
.ts_names <- function(sheets)
  names(sheets)[vapply(names(sheets), function(s)
    identical(.copy_role(s, sheets[[s]]), "TIMESERIES"), logical(1))]

