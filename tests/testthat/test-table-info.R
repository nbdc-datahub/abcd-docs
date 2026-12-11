# Tests for R/table_info_tools.R. Data comes from helper-table-info.R.

test_that("static tables: names ending in stc, or type static with no events", {
  expect_equal(
    setNames(table_info_is_static(sample_table_info), sample_table_info$table_name),
    c(xx_y_annual = FALSE, xx_y_screen = FALSE, xx_y_mixed = FALSE,
      xx_y_midonly = FALSE, xx_g_stc = TRUE, xx_y_genrel = TRUE,
      xx_y_noevents = FALSE, rc_y_rec = FALSE)
  )
  # type static but with events is not static
  expect_false(table_info_is_static(make_row("xx_y_static_ev", type = "static", on = "00A")))
})

test_that("overview split: annual (with screener and static) vs mid-year", {
  expect_setequal(
    table_info_rows_for(sample_table_info, "annual")$table_name,
    c("xx_y_annual", "xx_y_screen", "xx_y_mixed", "xx_g_stc", "xx_y_genrel")
  )
  expect_setequal(
    table_info_rows_for(sample_table_info, "midyear")$table_name,
    c("xx_y_mixed", "xx_y_midonly")
  )
})

test_that("timeline: static table gets the static note", {
  html <- table_presence_html(sample_table_info, "xx_g_stc")
  expect_match(html, "This is a static table")
  expect_no_match(html, "ev-grid")
})

test_that("timeline: a single non-study event gets the single-event note", {
  html <- table_presence_html(sample_table_info, "rc_y_rec")
  expect_match(html, "single event \\(ses-REC\\)")
  expect_match(html, "its own administration structure")
  expect_no_match(html, "ev-grid")
})

test_that("timeline: no Mid-year row for a table without mid-year data", {
  html <- table_presence_html(sample_table_info, "xx_y_annual")
  expect_match(html, ">Annual<")
  expect_no_match(html, ">Mid-year<")
  expect_match(html, 'class="ev-cell ev-on"[^>]*>ses-07A<')
})

test_that("timeline: mid-year row with a blank gap at 06M", {
  html <- table_presence_html(sample_table_info, "xx_y_mixed")
  expect_match(html, ">Mid-year<")
  expect_match(html, ">ses-05M<")
  expect_match(html, ">ses-07M<")
  expect_no_match(html, ">ses-06M<") # left as a gap, no cell
  expect_match(html, "blank gap in the Mid-year row marks ses-06M")
})

test_that("timeline: screener row when the domain has 00S", {
  expect_match(table_presence_html(sample_table_info, "xx_y_screen"), ">Screener<")
})

test_that("timeline: mid-year cells stop after table_info_mid_year_last", {
  late <- make_row("xx_y_late", on = c("00A", "08M", "09M", "10M"))
  for (e in c("08M", "09M", "10M", "08A", "09A", "10A")) {
    sample_table_info[[e]] <- NA
    late[[e]] <- if (e %in% c("08M", "09M", "10M")) TRUE else NA
  }
  html <- table_presence_html(rbind(sample_table_info, late), "xx_y_late")
  expect_match(html, ">ses-09M<")
  expect_no_match(html, ">ses-10M<")
})

test_that("release badge: major.minor, or dev before a release", {
  write_vars <- function(value) {
    dir <- tempfile()
    dir.create(dir)
    writeLines(paste0("version_current: \"", value, "\""), file.path(dir, "_variables.yml"))
    dir
  }
  expect_equal(table_info_release(write_vars("7.1.0")), "7.1")
  expect_equal(table_info_release(write_vars("8.0.2")), "8.0")
  expect_equal(table_info_release(write_vars("{Version will be updated on release}")), "dev")
})

test_that("Events buttons list every study event of the kinds a table has", {
  study <- table_info_study_events(sample_table_info)
  expect_equal(study, c("00S", "00A", "00M", "01A", "01M", "02A", "02M", "03A", "03M",
                        "04A", "04M", "05A", "05M", "06A", "07A", "07M"))
  # annual only (e.g. Genetics with data at 00A-02A): all annual events, no mid-years
  expect_equal(table_info_button_events(c("00A", "01A", "02A"), study), sprintf("%02dA", 0:7))
  # any mid-year (e.g. Mental Health without 07M): all mid-years, including 07M
  mh <- table_info_button_events(c("00A", "01A", "00M", "05M"), study)
  expect_true(all(c("06A", "07A", "07M") %in% mh))
  expect_false("00S" %in% mh)
  # substudy events are kept as they are; without study_events nothing changes
  expect_equal(table_info_button_events(c("C01", "C02"), study), c("C01", "C02"))
  expect_equal(table_info_button_events(c("00A", "02A"), NULL), c("00A", "02A"))
})
