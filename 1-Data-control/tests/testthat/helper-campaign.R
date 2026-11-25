# A two-campaign submission for the campaign question's end-to-end tests
# (test-repeated-identifiers.R, test-app-campaign.R): ExamplePass with its one
# logger on two Metadata rows, 2023-06-01 to 06-02 and 2024-06-01 to 06-02, and
# the example readings on each first day. Returns the file's path; the logger's
# identifier is attr(, "logger").
#
# `touching = TRUE`: the logger read out and set out again the same day, so the
# campaigns are 2023-06-01 to 06-02 and 2023-06-02 to 06-03, with the example
# readings on each of the three days; attr(, "n_shared") is how many fall on
# 06-02, the day both campaigns claim.
.two_campaign_xlsx <- function(dir, name = "Camp.xlsx", touching = FALSE) {
  sh <- .ex_sheets()
  md <- sh$Metadata
  dated <- function(r, s, e) {
    s <- as.Date(s); e <- as.Date(e)
    r$Start_date_year <- as.integer(format(s, "%Y")); r$Start_date_month <- as.integer(format(s, "%m"))
    r$Start_date_day <- as.integer(format(s, "%d")); r$End_date_year <- as.integer(format(e, "%Y"))
    r$End_date_month <- as.integer(format(e, "%m")); r$End_date_day <- as.integer(format(e, "%d"))
    r
  }
  day <- function(d, shift = 0) {
    t <- .ex_sheet("Raw time series data"); d <- as.Date(d)
    t$Year <- as.integer(format(d, "%Y")); t$Month <- as.integer(format(d, "%m"))
    t$Day <- as.integer(format(d, "%d")); t$clim_ts_values <- t$clim_ts_values + shift
    t
  }
  if (touching) {
    r2 <- dated(md[1, , drop = FALSE], "2023-06-02", "2023-06-03"); r2$meta_id <- 2
    sh$Metadata <- rbind(dated(md[1, , drop = FALSE], "2023-06-01", "2023-06-02"), r2)
    sh$`Raw time series data` <- rbind(day("2023-06-01"), day("2023-06-02", 0.15), day("2023-06-03", 0.3))
    p <- .write_xlsx(file.path(dir, name), sh)
    n <- nrow(day("2023-06-01"))
    return(structure(p, logger = md$Raw_data_identifier[1], n_later = n, n_shared = n))
  }
  r2 <- dated(md[1, , drop = FALSE], "2024-06-01", "2024-06-02"); r2$meta_id <- 2
  sh$Metadata <- rbind(dated(md[1, , drop = FALSE], "2023-06-01", "2023-06-02"), r2)
  sh$`Raw time series data` <- rbind(day("2023-06-01"), day("2024-06-01", 0.3))
  p <- .write_xlsx(file.path(dir, name), sh)
  structure(p, logger = md$Raw_data_identifier[1], n_later = nrow(day("2024-06-01")))
}
