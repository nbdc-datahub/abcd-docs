# ABCD Study® data documentation
[![](https://zenodo.org/badge/DOI/10.5281/zenodo.15800725.svg)](https://doi.org/10.5281/zenodo.15800725)

This repository contains the codebase to create the data documentation website for the [Adolescent Brain Cognitive Development℠ (ABCD) Study](https://abcdstudy.org).

The static website is built using [Quarto](https://quarto.org/) and hosted via [GitHub Pages](https://pages.github.com/).

## Building locally

The site needs R (with the packages in `renv.lock`) and Quarto. From the repository root:

```bash
cd content
quarto render
```

The rendered site is written to `docs/`. Pages with R code are cached in `content/_freeze` (`freeze: auto`); delete that folder to force a full rebuild after changing anything in `R/`.

## Table tools (`table_info`)

The table overviews on the documentation pages are built from `content/assets/tbl/documentation/table_info.csv`, one row per table, with a `TRUE` column for each event (`00S`, `00A`, `00M`, ..., substudy events such as `C01`, `S01`, `REC`, `SIP`) at which the table has data.

| What | Where |
|---|---|
| The table widgets (domain pages, overview, imaging) | `R/table.R`: `render_table_info()`, `create_table_info()`, `render_table_info_imaging()` |
| Filter buttons, header totals, CSV download, overview grid | `R/table_info_tools.R` (`add_table_info_tools()`), with `content/assets/table_info/table_info.js` and `table_info.css` |
| "Data available at" timeline under each table heading | `table_presence_html()` in `R/table_info_tools.R`, called by `table_header()` in `R/utils.R`; group/page timelines on the imaging pages use `table_group_presence_html()` / `table_group_events()` |
| Timeline styles | `.ev-*` rules in `content/assets/css/styles-abcd.scss` |
| Youth / Parent source text (naming page callout and table hovers) | `table_info_youth_tip` and `table_info_parent_tip` in `R/table_info_tools.R` (the only copy) |

How the pieces fit together:

- **Filtering.** Each table gets hidden columns: `ti_events` (the event keys a table has, plus `static`), and on the overview `ti_domain` and `ti_cells`. The buttons and the grid call `Reactable.setFilter()` on them. The filter value is `any:k1 k2` or `all:k1 k2` (Any / All), or `cells:any|all:dm|00A ...` for cells picked in the overview grid.
- **Static tables.** Table names ending in `stc`, or `type` `static` with no events (`table_info_is_static()`), get a Static button and grid column and a "static table" note instead of a timeline.
- **Release badge.** The CSV download is stamped with `version_current` from `content/_variables.yml` (shortened to major.minor). The production publish workflow fills that in; local and dev builds show "Release dev".
- **New events.** New event columns in `table_info.csv` appear automatically in the buttons, grid and timelines. Mid-year visits stop after `ses-09M` (`table_info_mid_year_last`); a missing mid-year (`ses-06M`) is left as a gap.

## Tests

Tests for the table tools live in `tests/testthat/` and run on a small fixed sample, not the real `table_info.csv`, so they stay valid between releases. They need the `testthat` package (`install.packages("testthat")`). From the repository root:

```bash
Rscript tests/testthat.R
```

Run them after changing `R/table_info_tools.R`, and before a release that adds new events.
