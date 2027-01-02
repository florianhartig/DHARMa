# Code outside the package

Scripts and material that are not part of the package. Except for `DHARMaTests/`, `DHARMaUserTests/`, `DHARMaPackageSupport/`, `DHARMaCRAN/`, and `calibrationCheck.R` and `comparePower.R` in `DHARMaPerformance/`, they are not updated when the package changes, so older scripts may not run with the current version.

| Folder | Content |
|---|---|
| `DHARMaCRAN/` | CRAN submission checklist and dependency check (`dependencies.R`) |
| `DHARMaData/` | creation of the package dataset `hurricanes`, with raw data |
| `DHARMaDevelopment/` | prototypes and notes for new or changed functionality |
| `DHARMaExamples/` | worked examples of specific modelling problems |
| `DHARMaIssues/` | reprexes and simulations for GitHub issues |
| `DHARMaPackageSupport/` | supported packages: limits and the checks behind them, one subfolder per package, see the [README](DHARMaPackageSupport/README.md) there |
| `DHARMaPerformance/` | simulations of calibration and power of residuals and tests; `calibrationCheck.R` compares them between package versions, `comparePower.R` compares the power at equal error rates |
| `DHARMaTeaching/` | course and workshop material |
| `DHARMaTests/` | extended tests run with testthat, see the [README](DHARMaTests/README.md) there |
| `DHARMaUserTests/` | user-perspective tests to run by hand before a release, see the [README](DHARMaUserTests/README.md) there |
| `Reports/` | readable reports on the design and performance of residuals and tests, see the [README](Reports/README.md) there |
| `Visualization/` | script for a figure in the vignette |

## Adding files

Code for an issue (except tests) goes to `DHARMaIssues/<issue number>.R`, with data files under the same number (e.g., `392.R`, `392.csv`), and starts with a comment that says what it shows. Other code goes to the matching folder above; figures of the help pages are drawn by `DHARMa/data-raw/helpFigures.R` (run from `DHARMa/`). Older files do not all follow these rules.
