# The General

The General is a Shiny application for exploring CSV datasets without writing code. Review suggested column roles, filter your data, create tables and plots, and pin useful results to a dashboard. Download commented R scripts or editable Quarto reports to reproduce your analyses.

**[Try the live demo on Posit Connect Cloud](https://01a0d419-4104-c4d7-a2c5-aa9e1cd23e70.share.connect.posit.cloud/)**

## Run from a checkout

Clone this repository, then open its root in Positron, RStudio or a terminal. The lockfile records R 4.5.2 and renv 1.1.4. Access to this GitHub repository is required while it is private.

In R, with the repository root as the working directory:

```r
renv::restore(prompt = FALSE)
dir.create("tmp", showWarnings = FALSE)
options(the_general.log_file = "tmp/app.log")
shiny::runApp(".", launch.browser = TRUE)
```

This checkout-based workflow includes the example datasets. The developer manual describes the current limitations of installed-package and Docker deployment.

## Use the app

1. Upload a CSV or choose an example dataset.
2. Open **Review columns**, review the suggested dates, numeric and categorical columns, move any misplaced columns, and confirm. Suggestions are editable and can be wrong.
3. Explore the analysis tabs and apply filters.
4. Pin results to **My Dashboard**, then preview or download them, their R scripts or their Quarto reports.
5. Open **Documentation** on Home for the user, statistics and developer guides.

The guides also work offline from [inst/app/www/docs/index.html](inst/app/www/docs/index.html).

**Export Quarto** downloads a ZIP with one `.qmd` per pin, mapped CSVs and a portable report style. Extract it, then run `quarto render` in that folder with R, the Quarto CLI and the packages listed in `RUN_QUARTO.txt`. HTML is rendered on your machine; the app downloads editable sources. R scripts remain available. Packs containing line charts also include the full mapped data for their comparison series.

## Develop and test

- `R/chart_rules.R` owns chart calculations and drawings shared with portable exports; `R/chart_view.R` applies those rules to selected columns.
- `R/dashboard_pin.R` owns saved-view meaning and validation. `R/column_review.R` owns draft and confirmed column choices; their Shiny adapters handle interaction.
- [CONTEXT.md](CONTEXT.md) defines the app's domain terms. Other `R/` files contain table calculations, shared formatting and Shiny pages.
- `inst/app/www/` contains CSS, JavaScript and documentation.
- `tests/testthat/` contains the regression tests and synthetic fixtures.
- `renv.lock` records the dependency versions.

Run the same test entry point as CI:

```r
dir.create("tmp", showWarnings = FALSE)
options(the_general.log_file = "tmp/test.log")
testthat::test_local(stop_on_failure = TRUE)
```

Install the Quarto CLI to include standalone document-render regressions; CI installs it before running the suite. Wider export scenarios also execute the downloaded documents through knitr in fresh R processes.

Create feature branches from `main` and open pull requests back to `main`. Use descriptive commits, for example `fix: preserve column choices after reopening`. R CI runs on pull requests, pushes to `main`, and manual workflow dispatches. A local commit alone does not start CI.

This is an independent repository: [tomh1988-8/the-general](https://github.com/tomh1988-8/the-general). It has no mirroring workflow. Keep credentials, deployment metadata and temporary reports out of Git. Use `tmp/` for local diagnostics.

For support or questions, open an issue in this repository.
