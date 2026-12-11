# table_info table tools -------------------------------------------------------
#
# Shared additions for every table_info reactable (render_table_info,
# create_table_info, render_table_info_imaging):
#
# - Filter buttons above the table: one row for events and, on the overview,
#   one for domains. Buttons in a row combine with OR; rows and the column
#   search boxes combine with AND.
# - Live totals in the headers: tables collected at each event, and summed
#   variable counts, both for the rows currently shown.
# - Table name frozen next to the table label, with a shadow on the edge.
# - A "Download CSV" bar under the table with the full table_info.csv row of
#   every table shown, stamped with the data release.
#
# The browser side lives in content/assets/table_info/.

.table_info_tools_env <- new.env()

table_info_event_pattern <- "^[C|S]\\d{2}$|^\\d{2}[A|M|S]$|^REC$|^SIP$"

# Release number from _variables.yml. The publish workflow replaces the
# placeholder with the latest GitHub release name; any other build (local, dev
# sites) still has the placeholder and is stamped "dev".
table_info_release <- function(path = stringr::str_extract(getwd(), ".*?/content")) {
  # readLines(warn = FALSE) so a missing final newline never prints a warning
  # into the page
  release <- readLines(file.path(path, "_variables.yml"), warn = FALSE) |>
    paste(collapse = "\n") |>
    yaml::yaml.load() |>
    getElement("version_current")
  if (is.null(release) || grepl("^\\{.*\\}$", release)) {
    return("dev")
  }
  # Docs releases are named like "7.1.0" or "7.0.4"; the badge and filename show
  # the data release, i.e. major.minor ("7.1").
  sub("^(\\d+\\.\\d+)\\..*$", "\\1", as.character(release))
}

# Short name of the page, used in the CSV filename (e.g. "fc", "non-imaging").
table_info_scope <- function() {
  input <- knitr::current_input()
  page <- if (is.null(input)) "table-info" else tools::file_path_sans_ext(basename(input))
  if (page == "index") {
    page <- basename(getwd())
  }
  gsub("_", "-", page)
}

# Unique elementId for each table on a page; reactable's JS API needs one.
table_info_element_id <- function() {
  scope <- table_info_scope()
  n <- if (is.null(.table_info_tools_env[[scope]])) 1 else .table_info_tools_env[[scope]] + 1
  .table_info_tools_env[[scope]] <- n
  paste0("table-info-", scope, "-", n)
}

table_info_dependency <- function() {
  path <- stringr::str_extract(getwd(), ".*?/content")
  htmltools::htmlDependency(
    name = "table-info-tools",
    version = "1.1.0",
    src = c(file = file.path(path, "assets", "table_info")),
    script = "table_info.js",
    stylesheet = "table_info.css"
  )
}

# Every screener / annual / mid-year event in the study, in table_info column
# order. Mid-year visits stop after table_info_mid_year_last (09M).
table_info_study_events <- function(table_info) {
  table_info <- as.data.frame(table_info)
  cols <- grep("^\\d{2}[ASM]$", names(table_info), value = TRUE)
  used <- cols[vapply(cols, function(e) any(!is.na(table_info[[e]]) & as.logical(table_info[[e]])), logical(1))]
  is_mid <- grepl("M$", used)
  used[!is_mid | as.integer(substr(used, 1, 2)) <= table_info_mid_year_last]
}

# The Events buttons for a table: with study_events, all study events of each
# kind (annual A, mid-year M, screener S) the table has, then any substudy
# events (C01, S01, REC, ...) the table has.
table_info_button_events <- function(cols_events, study_events = NULL) {
  if (is.null(study_events)) return(cols_events)
  kind <- function(x) ifelse(grepl("^\\d{2}[ASM]$", x), substr(x, 3, 3), NA)
  kinds <- unique(stats::na.omit(kind(cols_events)))
  c(
    study_events[kind(study_events) %in% kinds],
    cols_events[is.na(kind(cols_events))]
  )
}

# Overview split: the rows for the Annual table (screener / annual events, plus
# static tables) or the Mid-year table (any mid-year event).
table_info_rows_for <- function(rows, events = c("annual", "midyear")) {
  events <- match.arg(events)
  rows <- as.data.frame(rows)
  pattern <- if (events == "annual") "^\\d{2}[AS]$" else "^\\d{2}M$"
  cols <- grep(pattern, names(rows), value = TRUE)
  keep <- if (length(cols) > 0) {
    apply(rows[, cols, drop = FALSE], 1, function(x) any(!is.na(x) & as.logical(x)))
  } else {
    rep(FALSE, nrow(rows))
  }
  if (events == "annual") keep <- keep | table_info_is_static(rows)
  rows[keep, , drop = FALSE]
}

# Static tables: names ending in "stc" (ab_g_stc, su_y_stc), or type "static"
# with no events (gn_y_popstruct, gn_y_genrel, mh_y_ppsss). Their variables
# are not tied to any event. Used for the Static filter button / matrix column
# and for the note that replaces the event grid. `rows`: table_info rows.
table_info_is_static <- function(rows) {
  rows <- as.data.frame(rows)
  ev <- grep(table_info_event_pattern, names(rows), value = TRUE)
  has_event <- if (length(ev) > 0) {
    apply(rows[, ev, drop = FALSE], 1, function(x) any(!is.na(x) & as.logical(x)))
  } else {
    rep(FALSE, nrow(rows))
  }
  grepl("stc$", rows$table_name) | (rows$type %in% "static" & !has_event)
}

# ---- Youth / Parent source notes (single source) -----------------------------
# This text is the only copy. It is used in three places:
#   - the callout on the naming page (#sec-source), via table_info_source_callout()
#   - the hover on every "Youth" / "Parent" label in the tables
#   - the hover on the Source column header (both notes)
# No double quotes: tooltip_header() puts the text inside a quoted HTML attribute.

# Mid-year visits were discontinued after this year (ses-09M). Used by the
# timelines and in the notes below.
table_info_mid_year_last <- 9

table_info_youth_tip <- paste0(
  "The <code>y</code> (youth) source always refers to the original ABCD participant (youth at enrollment): ",
  "the child in the original youth and parent/guardian (informant) pair. ",
  "From <code>ses-07A</code> through <code>ses-", sprintf("%02d", table_info_mid_year_last), "M</code>, ",
  "participants began turning 18, so <code>y</code> data from these events may come from participants who are now adults. ",
  "The <code>y</code> reflects their original role as the youth in the youth&ndash;informant/guardian pair, not their current age."
)

table_info_parent_tip <- paste0(
  "The <code>p</code> (parent) source refers to the adult informant in that pair, ",
  "who is not necessarily the participant&#39;s parent: it can also be another caregiver or guardian. ",
  "The informant&#39;s relationship to the participant is recorded for each visit day in ",
  "<code>ab_g_dyn__visit__day1_inform</code> through <code>ab_g_dyn__visit__day4_inform</code>."
)

# The naming page callout. Call from a chunk with `#| output: asis`.
table_info_source_callout <- function() {
  cat(
    '::: {.callout-important collapse="false" title="Youth (`y`) and parent (`p`) sources"}',
    paste0("<p>", table_info_youth_tip, "</p>"),
    paste0("<p>", table_info_parent_tip, "</p>"),
    ":::",
    sep = "\n\n"
  )
}
table_info_source_tip <- paste0(table_info_youth_tip, "<br><br>", table_info_parent_tip)

# Hidden column the filter buttons act on. Its value is a space-separated list
# of keys. The filter value is "any:k1 k2" or "all:k1 k2": keep rows that have
# any (OR) or all (AND) of the selected keys.
table_info_key_col <- function(id) {
  list(
    id = id,
    name = id,
    type = "character",
    show = FALSE,
    filterMethod = htmlwidgets::JS(
      "function(rows, columnId, filterValue) {
        var value = String(filterValue);
        // overview grid cells: 'cells:any:mh|02A ph|05A'. A table matches when
        // its domain has a selected cell and it has any (or all) of the
        // events selected for that domain.
        var c = value.match(/^cells:(any|all):(.*)$/);
        if (c) {
          var byDomain = {};
          c[2].split(' ').filter(Boolean).forEach(function(pair) {
            var p = pair.split('|');
            (byDomain[p[0]] = byDomain[p[0]] || []).push(p[1]);
          });
          return rows.filter(function(row) {
            var evs = byDomain[row.values.ti_domain];
            if (!evs) return false;
            var have = String(row.values.ti_events || '').split(' ');
            var hit = function(v) { return have.indexOf(v) !== -1; };
            return c[1] === 'all' ? evs.every(hit) : evs.some(hit);
          });
        }
        var mode = 'any';
        var m = value.match(/^(any|all):(.*)$/);
        if (m) { mode = m[1]; value = m[2]; }
        var wanted = value.split(' ').filter(Boolean);
        return rows.filter(function(row) {
          var have = String(row.values[columnId] || '').split(' ');
          var hit = function(v) { return have.indexOf(v) !== -1; };
          return mode === 'all' ? wanted.every(hit) : wanted.some(hit);
        });
      }"
    )
  )
}

# Wrap a column header so it also shows a live total for the rows shown.
table_info_count_header <- function(col, kind) {
  base <- if (inherits(col$header, "JS_EVAL")) {
    sprintf("(%s)(column, state)", col$header)
  } else {
    jsonlite::toJSON(if (is.null(col$name)) col$id else col$name, auto_unbox = TRUE)
  }
  htmlwidgets::JS(sprintf(
    "function(column, state) { return %s + window.tableInfoHeaderCount(state, column.id, '%s'); }",
    base, kind
  ))
}

# empty: values with no tables on the page (shown muted, with a hover)
table_info_buttons <- function(label, column, values, labels = values, match_toggle = FALSE,
                               empty = character(0)) {
  filter_btn <- function(value, text) {
    is_empty <- value %in% empty
    htmltools::tags$button(
      type = "button",
      class = paste0("ti-filter-btn", if (is_empty) " ti-filter-empty"),
      `data-value` = value,
      `aria-pressed` = "false",
      title = if (is_empty) {
        if (value == "static") "There are no static tables in this domain." else paste0("No tables on this page have data at ses-", value)
      },
      text
    )
  }
  # Any / All switch: match tables with any (OR) or all (AND) selected buttons
  plural <- tolower(if (grepl("s$", label)) label else paste0(label, "s"))
  toggle <- if (match_toggle) {
    htmltools::span(
      class = "ti-match",
      role = "group",
      `aria-label` = paste(label, "match"),
      htmltools::tags$button(
        type = "button", class = "ti-match-btn", `data-mode` = "any", `aria-pressed` = "true",
        title = paste0("Show tables matching any of the selected ", plural), "Any"
      ),
      htmltools::tags$button(
        type = "button", class = "ti-match-btn", `data-mode` = "all", `aria-pressed` = "false",
        title = paste0("Show only tables matching all of the selected ", plural), "All"
      )
    )
  }
  htmltools::div(
    class = "ti-filter-row",
    `data-filter-col` = column,
    role = "group",
    `aria-label` = label,
    htmltools::span(class = "ti-filter-label", label),
    toggle,
    # Static sits before the events; the rest wrap in their own block, so a
    # second line starts under the first event (00A), not under the label
    purrr::map2(values[values == "static"], labels[values == "static"], filter_btn),
    htmltools::span(
      class = "ti-filter-btns",
      purrr::map2(values[values != "static"], labels[values != "static"], filter_btn),
      htmltools::tags$button(type = "button", class = "ti-filter-clear", hidden = NA, "Clear")
    )
  )
}

# `rows`: the filtered table_info rows before any display changes.
# study_events: every event in the study (table_info_study_events()). When
# given, the Events buttons list all of the study's annual / mid-year events of
# the kinds the table has, even ones with no tables on the page.
add_table_info_tools <- function(widget, rows, element_id, domain_buttons = FALSE, file_suffix = NULL,
                                 study_events = NULL) {
  rows <- as.data.frame(rows)
  attribs <- widget$x$tag$attribs
  col_ids <- vapply(attribs$columns, `[[`, character(1), "id")
  cols_events <- grep(table_info_event_pattern, col_ids, value = TRUE)

  # hidden key columns, in the same row order as the table's data
  shown_names <- jsonlite::fromJSON(attribs$data)$table_name
  matched <- rows[match(shown_names, rows$table_name), , drop = FALSE]
  event_keys <- apply(
    matched[, cols_events, drop = FALSE], 1,
    function(x) paste(cols_events[!is.na(x) & as.logical(x)], collapse = " ")
  )
  # static tables get a "static" key, so a Static button can filter them
  static_rows <- table_info_is_static(matched)
  event_keys[static_rows] <- trimws(paste(event_keys[static_rows], "static"))
  extra <- paste0(',"ti_events":', jsonlite::toJSON(unname(event_keys)))
  attribs$columns <- c(attribs$columns, list(table_info_key_col("ti_events")))
  if (domain_buttons) {
    extra <- paste0(extra, ',"ti_domain":', jsonlite::toJSON(matched$domain_abbr))
    attribs$columns <- c(attribs$columns, list(table_info_key_col("ti_domain")))
    # the overview grid filters on this one when cells are picked (see the
    # "cells:" branch of the filter method)
    extra <- paste0(extra, ',"ti_cells":', jsonlite::toJSON(matched$domain_abbr))
    attribs$columns <- c(attribs$columns, list(table_info_key_col("ti_cells")))
  }
  data <- as.character(attribs$data)
  attribs$data <- structure(
    paste0(substr(data, 1, nchar(data) - 1), extra, "}"),
    class = "json"
  )

  # live totals in the headers, and the frozen table name
  shadow <- "6px 0 8px -4px rgba(0, 0, 0, 0.3)"
  attribs$columns <- lapply(attribs$columns, function(col) {
    if (col$id %in% cols_events) {
      col$header <- table_info_count_header(col, "events")
    } else if (grepl("^n_", col$id)) {
      col$header <- table_info_count_header(col, "sum")
    } else if (col$id == "source") {
      # fit the widest source label in this table (label pill + 16px padding)
      widths <- c(
        Youth = 80, Parent = 84, Teacher = 90, General = 90,
        Experimenter = 124, `Linked Dataset` = 130
      )
      present <- widths[intersect(unique(rows$source), names(widths))]
      col$width <- if (length(present) > 0) max(present) else 130
      # same explanation as the callout on the naming page (#sec-source), on
      # the header and on every "Youth" and "Parent" label (tippy is attached by
      # table_info.js on first hover/focus)
      col$header <- tooltip_header(value = "Source", tooltip = table_info_source_tip)
      label_tips <- list(Youth = table_info_youth_tip, Parent = table_info_parent_tip)
      if (is.list(col$cell)) {
        col$cell <- lapply(col$cell, function(cell) {
          label <- if (inherits(cell, "shiny.tag")) unlist(cell$children) else NULL
          if (length(label) == 1 && label %in% names(label_tips)) {
            cell$attribs$className <- paste(cell$attribs$className, "ti-source-tip")
            cell$attribs$`data-tippy-content` <- label_tips[[label]]
            cell$attribs$tabIndex <- "0"
          }
          cell
        })
      }
    } else if (col$id == "table_label") {
      col$style$borderRight <- NULL
      col$headerStyle$borderRight <- NULL
    } else if (col$id == "table_name") {
      col$sticky <- "left"
      col$style <- c(col$style, list(borderRight = "1px solid #ccc", boxShadow = shadow))
      col$headerStyle <- c(col$headerStyle, list(borderRight = "1px solid #ccc", boxShadow = shadow))
    }
    col
  })
  attribs$columnGroups <- lapply(attribs$columnGroups, function(group) {
    cols <- unlist(group$columns)
    if ("table_label" %in% cols) {
      group$columns <- as.list(union(cols, "table_name"))
    } else {
      group$columns <- as.list(setdiff(cols, "table_name"))
    }
    group
  })
  attribs$columnGroups <- Filter(function(g) length(g$columns) > 0, attribs$columnGroups)
  widget$x$tag$attribs <- attribs

  # filter buttons above the table
  domain_row <- NULL
  if (domain_buttons) {
    domains <- unique(rows[order(rows$domain_abbr), c("domain_abbr", "domain")])
    domain_row <- table_info_buttons(
      "Domain", "ti_domain", domains$domain_abbr, domains$domain,
      match_toggle = TRUE
    )
  }
  filters <- htmltools::div(
    class = "ti-filters",
    `data-table-id` = element_id,
    # the overview also gets the domain x event matrix (table_info.js)
    `data-matrix` = if (domain_buttons) "true",
    `data-matrix-events` = if (!is.null(file_suffix)) switch(file_suffix, annual = "annual event", midyear = "mid-year event", NULL),
    domain_row,
    # some substudy tables (e.g. RECOVER, SIPS) have no event columns
    if (length(cols_events) > 0) {
      has_static <- any(table_info_is_static(rows))
      button_events <- table_info_button_events(cols_events, study_events)
      # with the full study event list (domain pages, overview), tables with
      # annual events always get a Static button, muted when there are none
      show_static <- has_static || (!is.null(study_events) && any(grepl("^\\d{2}A$", cols_events)))
      table_info_buttons(
        "Events", "ti_events",
        c(if (show_static) "static", button_events),
        c(if (show_static) "Static", button_events),
        match_toggle = TRUE,
        empty = c(if (show_static && !has_static) "static", setdiff(button_events, cols_events))
      )
    },
    htmltools::div(
      class = "ti-filter-hint",
      # the bold word follows the Any / All switch (table_info.js)
      if (domain_buttons) {
        htmltools::HTML(paste0(
          'Select one or more domains and events. Tables in <b class="ti-match-word" data-col="ti_domain">any</b>',
          ' of the selected domains that were collected at <b class="ti-match-word" data-col="ti_events">any</b>',
          " of the selected events are shown (switch each with Any / All).",
          " Domain and event selections, and the column search boxes, are combined."
        ))
      } else if (length(cols_events) > 0) {
        htmltools::HTML(paste0(
          'Select one or more events to show tables collected at <b class="ti-match-word">any</b>',
          " of them (switch with Any / All)."
        ))
      },
      if (domain_buttons || length(cols_events) > 0) {
        " You can also sort by clicking on the column headings."
      } else {
        "Sort by clicking on the column headings."
      }
    ),
    table_info_dependency()
  )
  widget <- htmlwidgets::prependContent(widget, filters)

  add_table_info_download(widget, rows, element_id, file_suffix)
}

add_table_info_download <- function(widget, rows, element_id, file_suffix = NULL) {
  rows <- as.data.frame(rows)
  json <- paste0(
    '{"columns":', jsonlite::toJSON(names(rows)),
    ',"rows":', jsonlite::toJSON(rows, dataframe = "values", na = "null", digits = NA),
    "}"
  )
  # keep "</script>" inside a value from closing the tag
  json <- gsub("</", "<\\/", json, fixed = TRUE)
  release <- table_info_release()

  # Extra tables on a page (e.g. the KSADS tables on the MH page) get their
  # domain in the filename so downloads don't share a name.
  scope <- table_info_scope()
  domains <- unique(rows$domain_abbr)
  if (!endsWith(element_id, "-1") && length(domains) == 1) {
    scope <- paste0(scope, "_", gsub("_", "-", domains))
  }
  # e.g. the overview's annual and mid-year tables
  if (!is.null(file_suffix)) scope <- paste0(scope, "_", file_suffix)

  bar <- htmltools::div(
    class = "ti-download",
    `data-table-id` = element_id,
    `data-release` = release,
    `data-scope` = scope,
    htmltools::span(
      class = "ti-meta",
      htmltools::span(class = "ti-count"),
      htmltools::span(
        class = "ti-release",
        title = "Table counts and events reflect this data release",
        paste("Release", release)
      )
    ),
    htmltools::tags$button(
      type = "button",
      class = "ti-download-btn",
      htmltools::tags$i(class = "fa fa-download", `aria-hidden` = "true"),
      " Download CSV"
    ),
    htmltools::tags$script(
      type = "application/json",
      class = "ti-rows",
      htmltools::HTML(json)
    ),
    table_info_dependency()
  )

  htmlwidgets::appendContent(widget, bar)
}

# Event presence grid under each table heading --------------------------------
#
# Called from table_header(). Shows which events any variable in the table has
# data at. Each cell is labelled with its event (ses-02A):
#
# - Annual row: one cell per year. Mid-year row: shifted half a cell right, so
#   each mid-year event sits between the annual events around it.
# - Year columns come from the events in table_info.csv, so each release that
#   adds a year adds a column and the full-width grid shrinks the cells.
# - A mid-year event missing from the sequence (e.g. 06M) did not take place
#   and gets a grey cell.
# - Substudy events (C01, S01, ...) get their own row. Domains whose only event
#   is outside the main structure (RECOVER, SIPS) get a sentence instead.
# - Static tables (names ending in "stc", or type "static" with no events) get
#   a sentence instead of a grid.

table_info_event_label <- function(event) {
  fixed <- c("00S" = "Screener", "00A" = "Baseline", REC = "RECOVER", SIP = "SIPS")
  if (event %in% names(fixed)) return(fixed[[event]])
  year <- suppressWarnings(as.integer(substr(event, 1, 2)))
  if (grepl("^\\d{2}A$", event)) return(paste0("Year ", year, " follow-up"))
  if (grepl("^\\d{2}M$", event)) return(paste0("Year ", year, ".5 mid-year follow-up"))
  if (grepl("^C\\d{2}$", event)) return(paste0("COVID survey ", as.integer(substr(event, 2, 3))))
  if (grepl("^S\\d{2}$", event)) return(paste0("Substudy event ", as.integer(substr(event, 2, 3))))
  event
}

# state: "on" (administered), "off" (not administered), "none" (did not take place)
table_info_event_cell <- function(event, state, column = NULL, row = NULL) {
  text <- switch(state,
    on = "administered",
    off = "not administered",
    none = "this event did not take place"
  )
  style <- if (!is.null(column)) sprintf(' style="grid-column: %s; grid-row: %d;"', column, row) else ""
  if (state == "none") {
    # styled hover (and keyboard focus) explaining the missing event
    tip <- sprintf("ses-%s (%s) did not take place.", event, table_info_event_label(event))
    return(sprintf(
      '<span class="ev-cell ev-none"%s tabindex="0" aria-label="%s">ses-%s<span class="ev-cell-tip" role="tooltip">%s</span></span>',
      style, tip, event, tip
    ))
  }
  sprintf(
    '<span class="ev-cell ev-%s"%s title="ses-%s (%s): %s">ses-%s</span>',
    state, style, event, table_info_event_label(event), text, event
  )
}

table_info_event_tip <- function(row, table, skipped = character(0), subject = NULL) {
  url_deap <- row$url_deap[[1]]
  deap <- if (!is.na(url_deap) && nchar(url_deap) > 0) {
    sprintf('<a href="%s" target="_blank" rel="noopener noreferrer">open this table in DEAP</a>', htmltools::htmlEscape(url_deap, attribute = TRUE))
  } else {
    "open this table in DEAP"
  }
  tip_id <- paste0("ev-tip-", table)
  key <- paste0(
    '<span><span class="ev-swatch ev-on"></span>administered</span>',
    '<span><span class="ev-swatch ev-off"></span>not administered</span>'
  )
  gap_note <- if (length(skipped) > 0) {
    paste0(
      " The blank gap in the Mid-year row marks ",
      paste0("ses-", skipped, collapse = ", "),
      if (length(skipped) == 1) ", a visit that" else ", visits that",
      " did not take place."
    )
  } else {
    ""
  }
  paste0(
    '<span class="ev-info" tabindex="0" aria-describedby="', tip_id, '">',
    '<i class="fa fa-info-circle" aria-hidden="true"></i><span class="visually-hidden">About this summary</span>',
    '<span class="ev-tip" role="tooltip" id="', tip_id, '">',
    if (is.null(subject)) {
      paste0(
        "This shows the events where <b>any</b> variable in this table has data. ",
        "Not every variable is collected at every event. ",
        "To see when a specific variable is available, ", deap, " and look at its variable details."
      )
    } else {
      # a group of tables (imaging pages): see table_group_presence_html()
      paste0(
        "This shows the events where <b>any</b> ", subject, " has data. ",
        "Not every table or variable is collected at every event. ",
        "To see when a specific variable is available, open it in ",
        '<a href="https://abcd.deapscience.com" target="_blank" rel="noopener noreferrer">DEAP</a>',
        " and look at its variable details."
      )
    },
    gap_note,
    '<span class="ev-key">', key, "</span></span></span>"
  )
}

table_presence_html <- function(table_info, table, subject = NULL, title = "Data available at") {
  row <- table_info[table_info$table_name == table, , drop = FALSE]
  if (nrow(row) == 0) return("")
  event_cols <- grep(table_info_event_pattern, names(table_info), value = TRUE)
  is_on <- function(df, e) !is.na(df[[e]]) & as.logical(df[[e]])
  used_by <- function(df) event_cols[vapply(event_cols, function(e) any(is_on(df, e)), logical(1))]

  domain_rows <- table_info[table_info$domain_abbr == row$domain_abbr, , drop = FALSE]
  domain_events <- used_by(domain_rows)
  study_events <- used_by(table_info)
  have <- used_by(row)
  regular <- "^\\d{2}[ASM]$"

  # static tables: names ending in "stc" (ab_g_stc, su_y_stc), or type
  # "static" with no events (gn_y_popstruct, gn_y_genrel, mh_y_ppsss). No
  # timeline, since none of their variables belong to an event.
  if (isTRUE(table_info_is_static(row))) {
    return(paste0(
      '<div class="ev-presence ev-single">',
      "This is a static table: its variables are not associated with any event (timepoint).",
      "</div>"
    ))
  }

  # a single event outside the main study structure (RECOVER, SIPS)
  if (length(domain_events) == 1 && !grepl(regular, domain_events)) {
    return(paste0(
      '<div class="ev-presence ev-single">',
      "All data is available under a single event (ses-", domain_events, "). ",
      "This event has its own administration structure that does not necessarily ",
      "correspond with the main study's event structure (ses-00A, ses-00M, ses-01A, etc.). ",
      "This is primarily the case for substudies.",
      "</div>"
    ))
  }

  domain_yearly <- grep(regular, domain_events, value = TRUE)
  other <- grep(regular, domain_events, value = TRUE, invert = TRUE)
  annual_years <- as.integer(substr(grep("^\\d{2}A$", study_events, value = TRUE), 1, 2))
  mid_years_done <- as.integer(substr(grep("^\\d{2}M$", study_events, value = TRUE), 1, 2))
  years <- sort(unique(c(annual_years, mid_years_done)))
  # mid-year row only when this table itself has data at a mid-year event
  has_mid <- any(grepl("^\\d{2}M$", have))
  skipped <- character(0)
  state <- function(e) if (e %in% have) "on" else "off"

  blocks <- character(0)
  if (length(domain_yearly) > 0 && length(years) > 0) {
    first <- min(years)
    # Mid-year visits were discontinued after 09M: no mid-year cells past it,
    # and a gap before it (e.g. 06M) means that visit did not take place.
    mid_year_last <- table_info_mid_year_last
    mid_years_done <- mid_years_done[mid_years_done <= mid_year_last]
    has_mid <- has_mid && length(mid_years_done) > 0
    # two sub-columns per year; mid-year cells start one sub-column later
    col_of <- function(y, offset) sprintf("%d / span 2", 2 + 2 * (y - first) + offset)
    # an extra half column only when a mid-year cell follows the last year
    n_sub <- 2 * length(years) + if (has_mid && max(mid_years_done) >= max(years)) 1 else 0
    rows <- character(0)
    r <- 0
    add_row <- function(label, cells) {
      force(cells) # cells are built for row r + 1; build them before r moves
      r <<- r + 1
      rows <<- c(rows, sprintf('<span class="ev-row-label" style="grid-row: %d;">%s</span>', r, label), cells)
    }
    if ("00S" %in% domain_events) {
      add_row("Screener", table_info_event_cell("00S", state("00S"), col_of(first, 0), r + 1))
    }
    add_row("Annual", vapply(years, function(y) {
      table_info_event_cell(sprintf("%02dA", y), state(sprintf("%02dA", y)), col_of(y, 0), r + 1)
    }, character(1)))
    if (has_mid) {
      mid_span <- seq(min(mid_years_done), max(mid_years_done))
      add_row("Mid-year", vapply(mid_span, function(y) {
        e <- sprintf("%02dM", y)
        if (!y %in% mid_years_done) {
          # a visit that did not take place (06M) is left as a blank gap
          skipped <<- c(skipped, e)
          return("")
        }
        table_info_event_cell(e, state(e), col_of(y, 1), r + 1)
      }, character(1)))
    }
    blocks <- c(blocks, sprintf(
      '<div class="ev-grid" style="grid-template-columns: max-content repeat(%d, minmax(0, 1fr));">%s</div>',
      n_sub, paste(rows, collapse = "")
    ))
  }

  if (length(other) > 0) {
    cells <- paste(vapply(other, function(e) table_info_event_cell(e, state(e)), character(1)), collapse = "")
    blocks <- c(blocks, sprintf(
      '<div class="ev-grid" style="grid-template-columns: max-content repeat(%d, minmax(0, 1fr));"><span class="ev-row-label">Substudy</span>%s</div>',
      length(other), cells
    ))
    # substudy events (C01, S01, ...) follow their own schedule
    blocks <- c(blocks, sprintf(
      paste0(
        '<p class="ev-note">These events (%s) have their own administration structure that does not ',
        "necessarily correspond with the main study's event structure (ses-00A, ses-00M, ses-01A, etc.). ",
        "This is primarily the case for substudies.</p>"
      ),
      if (length(other) > 2) paste0("ses-", other[1], " to ses-", other[length(other)]) else paste0("ses-", other, collapse = ", ")
    ))
  }

  if (length(blocks) == 0) return("")

  paste0(
    '<div class="ev-presence">',
    '<div class="ev-presence-head"><span class="ev-title">', title, '</span>',
    table_info_event_tip(row, table, skipped, subject), "</div>",
    paste(blocks, collapse = ""),
    "</div>"
  )
}

# Timeline for a group of tables: the events where any of them has data. Used
# on the imaging pages, whose sections cover groups of tables (e.g. every
# mr_y_dti__* table) rather than single tables, and for a whole page.
#   rows:    the tables in the group (rows of table_info)
#   id:      a unique id for the group (used for the hover's element id)
#   subject: what the hover says has data, e.g. "table on this page"
table_group_presence_html <- function(table_info, rows, id, subject, title = "Data available at") {
  rows <- as.data.frame(rows)
  if (nrow(rows) == 0) return("")
  event_cols <- grep(table_info_event_pattern, names(table_info), value = TRUE)
  group <- rows[1, , drop = FALSE]
  for (e in event_cols) group[[e]] <- any(!is.na(rows[[e]]) & as.logical(rows[[e]]))
  group$table_name <- id
  group$type <- if (all(table_info_is_static(rows))) "static" else "dynamic"
  group$url_deap <- NA
  table_presence_html(
    rbind(as.data.frame(table_info), group), id,
    subject = subject, title = title
  )
}

# Inline helper for a .qmd: `r table_group_events("mr_y_dti")` shows the
# timeline for every table whose name starts with that prefix.
table_group_events <- function(prefix, subject = NULL) {
  path <- stringr::str_extract(getwd(), ".*?/content")
  table_info <- readr::read_csv(
    file.path(path, "assets/tbl/documentation/table_info.csv"),
    show_col_types = FALSE
  )
  rows <- table_info[startsWith(table_info$table_name, prefix), , drop = FALSE]
  if (is.null(subject)) subject <- paste0("<code>", prefix, "</code> table")
  htmltools::HTML(table_group_presence_html(table_info, rows, prefix, subject))
}
