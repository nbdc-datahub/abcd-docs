# Load the table tools and build a small, fixed table_info sample, so the
# tests don't depend on the real (release-specific) table_info.csv.
source(file.path("..", "..", "R", "table_info_tools.R"))

events <- c("00S", "00A", "00M", "01A", "01M", "02A", "02M", "03A", "03M",
            "04A", "04M", "05A", "05M", "06A", "07A", "07M", "REC")

make_row <- function(table_name, domain_abbr = "xx", type = "dynamic", on = character(0)) {
  row <- data.frame(
    study = "core", domain = "Example", domain_abbr = domain_abbr,
    table_name = table_name, table_label = table_name,
    url_deap = NA_character_, type = type,
    stringsAsFactors = FALSE
  )
  for (e in events) row[[e]] <- if (e %in% on) TRUE else NA
  row
}

annual <- sprintf("%02dA", 0:7)
mid_years <- c(sprintf("%02dM", 0:5), "07M") # no 06M, as in the study

sample_table_info <- rbind(
  make_row("xx_y_annual", on = annual),
  make_row("xx_y_screen", on = c("00S", "00A")),
  make_row("xx_y_mixed", on = c("00A", "02A", mid_years)),
  make_row("xx_y_midonly", on = c("01M", "03M")),
  make_row("xx_g_stc", type = "static"),
  make_row("xx_y_genrel", type = "static"),
  make_row("xx_y_noevents"),
  make_row("rc_y_rec", domain_abbr = "rc", on = "REC")
)
