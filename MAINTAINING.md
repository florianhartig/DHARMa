# Maintaining DHARMa

This page is for the DHARMa team (the maintainer and the collaborators with write access to this repository, see [CONTRIBUTING.md](CONTRIBUTING.md)). The [contributing guidelines](CONTRIBUTING.md) apply to the team as well; this page only adds the tasks that require write access.

## Issues and pull requests

- Set the target release as the milestone of the issue or pull request.
- Give every new issue at least one type label (`bug`, `enhancement`, `question` or `Statistical question`) and, where it applies, labels for the package or topic (e.g. `glmmTMB`, `mgcv`, `covariance`, `dispersion test`).
- When a pull request or commit closes an issue automatically, add a short comment to the issue for its reporter: what users see now, the pull request or commit, and the release that will contain it.
- Team members may merge their own pull requests. If in doubt, request a review from another team member first. Changes to residuals, test results, defaults or exported functions and arguments need the maintainer's approval. Exported functions and arguments are deprecated with a warning before they are removed.
- When squash merging a pull request, keep the `(#n)` that GitHub adds to the title, and also end the commit message with the line `Individual commits: see PR #n.`, so that the original commits can be found from the history.
- When a decision on defaults, thresholds or test design rests on simulations, record the question, the options, the key numbers and the reason in the issue or in `Code/DHARMaIssues/<issue>.md` next to the script (with seed and package versions), at the time of the decision.
- Decisions about residuals, tests and plots follow the [statistical principles of DHARMa](STATISTICAL_PRINCIPLES.md).
- Changes to the DHARMa tests, to how models are simulated or to how residuals are calculated need a calibration check in addition to the unit tests: `Code/DHARMaPerformance/calibrationCheck.R` compares how often correct and misspecified models are flagged, and mean test statistics, with the last CRAN release and `master` (see its header for interpretation, run time and coverage). For the pull request, use the default number of data sets; during the development, fewer data sets or selected settings are enough. In the pull request, list what changes for the worse or is unclear, grouped by cause, and affected model types that the script does not cover.
- Follow up unexpected results of such checks before merging: repeat the settings concerned with at least 1000 data sets, check the most extreme plausible case, and assess who is affected and how strongly. If they matter, find the cause; if correct models are flagged, repeat the check with the true values of all parameters, including latent variables (e.g. random effects). List what remains unexplained under "Open problems".
- If a problem is caused by a bug in another package, report it there first, with a reproducible example, and track it in a DHARMa issue that links to the report. Add a workaround in DHARMa only if users are seriously affected and no fix is in sight; mark it with a comment that links both issues, so that it can be removed later.
- As an exception to the pull request workflow, trivial changes and small changes outside the package folder `DHARMa/` (e.g., in `Code/`, `Publications/`; in `DHARMa/` only `NEWS.md` and the version bump after a release, not while a CRAN submission is pending) can be committed directly to `master`; larger ones (e.g., new folders, changes to many files or substantial new content) need a pull request. CRAN submissions are prepared on a branch, see the [CRAN submission checklist](Code/DHARMaCRAN/Checklist.md).

## Preparing a CRAN release

Follow the [CRAN submission checklist](Code/DHARMaCRAN/Checklist.md). It includes cleaning up stale branches.
