# Statistic Assignments

Standalone RStudio project containing the regional sales summary and `mtcars` multiple linear regression analysis.

## Project Structure

- `statisticAssignments.Rproj` — RStudio project file (open this in RStudio Desktop)
- `R/sales_metrics.R` — Reusable summary and growth rate helper functions
- `scripts/analysis.R` — Runs the regional sales summary and `mtcars` linear regression (`mpg ~ wt + hp`)
- `scripts/generate_plots.R` — Generates summary statistics and `ggplot2` PNG charts under `reports/`
- `tests/testthat/test-sales_metrics.R` — Unit tests for `R/sales_metrics.R`
- `reports/sales_report.qmd` — Quarto report source
- `reports/sales_report.html` — Self-contained HTML report (open in any web browser)

## How to Run

1. Open `statisticAssignments.Rproj` in RStudio Desktop.
2. Run the analysis or plot generation scripts from the project root:
   - `source("scripts/analysis.R")`
   - `source("scripts/generate_plots.R")`
3. Run unit tests:
   - `testthat::test_dir("tests/testthat")`
4. Open `reports/sales_report.html` directly in any browser to view the rendered report and charts.
