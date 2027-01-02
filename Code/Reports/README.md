# Reports

Short, readable reports on how DHARMa's residuals and tests work, how well they perform, and why they were designed this way. Notes and simulations for single issues stay in `../DHARMaIssues/`.

| Report | Content |
|---|---|
| `dispersionTests.qmd` | the dispersion tests in DHARMa, now and in earlier versions: idea, false positives, power, known problems, recommendations. Also reads `../DHARMaIssues/663_standardError_*.csv` |

Each report is one Quarto file, with its simulation scripts (`<report>.R` and `<report>_*.R`, with seeds and package versions) and small summary tables (`<report>_*.csv`, at most about 50 kB) next to it. Committed are these sources; raw results (`*.rds`) and rendered reports are not. To render a report: `quarto render <report>.qmd`.
