# Maintaining DHARMa

This page is for the DHARMa team (maintainers and collaborators with write access to this repository). The [contributing guidelines](CONTRIBUTING.md) apply to the team as well; this page only adds the tasks that require write access.

## Issues and pull requests

- Set the target release as the milestone of the issue or pull request.
- Give every new issue at least one type label (`bug`, `enhancement`, `question` or `Statistical question`) and, where it applies, labels for the package or topic (e.g. `glmmTMB`, `mgcv`, `covariance`, `dispersion test`).
- When a pull request or commit closes an issue automatically, add a short comment to the issue for its reporter: what users see now, the pull request or commit, and the release that will contain it.
- Team members may merge their own pull requests. If in doubt, request a review from another team member first.
- When squash merging a pull request, keep the `(#n)` that GitHub adds to the title, and also end the commit message with the line `Individual commits: see PR #n.` (followed by the AI disclosure sentence "This contribution was supported by AI assistance and reviewed by the author before posting." where AI assistance was used), so that the original commits can be found from the history.
- Team members can mention `@claude` in a pull request comment or review to get a review or an answer from Claude Code (`.github/workflows/claude.yml`, secret `ANTHROPIC_API_KEY`). It can comment but not push; whoever asked checks its replies.
- When a decision on defaults, thresholds or test design rests on simulations, record the question, the options, the key numbers and the reason in the issue or in `Code/DHARMaIssues/<issue>.md` next to the script (with seed and package versions), at the time of the decision.
- As an exception to the pull request workflow, trivial changes and small changes outside the package folder `DHARMa/` (e.g., in `Code/`, `Publications/`; in `DHARMa/` only `NEWS.md` and the version bump after a release) can be committed directly to `master`; larger ones (e.g., new folders, changes to many files or substantial new content) need a pull request. CRAN submissions are prepared on a branch, see the [CRAN submission checklist](Code/DHARMaCRAN/Checklist.md).

## Branches

- Existing branches created before the [naming convention](CONTRIBUTING.md#pull-request-workflow) keep their names.
- A branch deleted after a merge can be restored with "Restore branch" on the pull request page.

## Preparing a CRAN release

Follow the [CRAN submission checklist](Code/DHARMaCRAN/Checklist.md). It includes cleaning up stale branches.
