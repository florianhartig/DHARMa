# Submission Checklist

Steps marked [maintainer] need e-mails sent to the maintainer; all other steps can be done by any team member.

## Prepare release

* Run the GitHub Actions workflow "Reverse dependency check" (`.github/workflows/recheck.yml`) early (Actions tab, "Run workflow"; input `which`: `most` also checks packages that have DHARMa in Suggests, `strong` only Depends/Imports/LinkingTo)
  * If an intended change breaks packages: inform their maintainers with suggested changes at least 2 weeks before submitting
* Check current CRAN issues at <https://cran.r-project.org/web/checks/check_results_DHARMa.html>
* CRAN asks for updates of established packages no more often than every 1-2 months ([CRAN Repository Policy](https://cran.r-project.org/web/packages/policies.html)); for an earlier update, explain why in DHARMa/cran-comments.md
* Run `Code/DHARMaCRAN/dependencies.R`: for each package in Imports it lists the packages installed only because of it. Check whether an Import pulls in many packages
* Before a minor release (x.y.0), if not done in the last year: run [pkgcheck](https://docs.ropensci.org/pkgcheck/) and the review skills of [ropensci-skills](https://github.com/ropensci-review-tools/ropensci-skills) (results and false positives in #566); take useful ideas into our own tests and checklists
* All GitHub issues and pull requests in the release milestone resolved, or postponed to the next release?
  * All new features / changes have help files, examples and appropriate unit tests? 
  * Is the NEWS.md file updated? Read the section of the new version as a whole: merge related entries, put the most important user-visible changes first, group them by kind (new features, changed behavior, bug fixes)
  * Are all documentation files, including README.md, vignettes, updated? Does the startup message (`DHARMa/R/startup.R`) mention the changes users most need to know?
* Prepare the submission (the steps below up to the upload, and fixes requested by CRAN) on a branch `v<version>-cranSubmission` with a pull request. Do not change `DHARMa/` on `master` (pull requests or direct commits) until the submission is accepted, so that the tagged version equals the submitted one
* Run the user-perspective tests in Code/DHARMaUserTests (see the README there) and fix or file the problems found
* Run `Rscript Code/DHARMaPerformance/calibrationCheck.R cran,. 1000 11` and explain in the submission pull request what changes for the worse or is unclear compared with the last CRAN version (4 hours on a fast computer with at least 11 cores, see the header of the script)
* Update DESCRIPTION files -> date, version number, etc.
* Make sure a local `R CMD check --as-cran` on the tarball from `R CMD build DHARMa` (needs pandoc for the vignettes) produces no errors, warnings or notes
  * `devtools::document("DHARMa")` produces no new changes (check with `git status`)
* Run `spelling::spell_check_package("DHARMa")` and `urlchecker::url_check("DHARMa")`; fix real typos and broken or redirected links
* Check the repository collaborators (Settings > Collaborators): the DHARMa team in CONTRIBUTING.md is everyone with write access
* Go through stale branches (GitHub branches page, "Stale" view = no commits in the last three months), except `master` and `archive/` branches: for each branch without an open pull request, open a draft pull request, or archive it with a tag and delete it (see code below)

## Test release

* Make sure that help files / tests don't take too long (5s on slow computer max for CRAN)
* Make sure CI via GitHub Actions (all OS) on the final submission branch produces no errors, warnings or notes
* Re-run the reverse dependency check on the final submission branch
* Check package in <https://win-builder.r-project.org/upload.aspx> (all R versions; or from R: `devtools::check_win_devel("DHARMa")`, `devtools::check_win_release("DHARMa")`, `devtools::check_win_oldrelease("DHARMa")`)
  * [maintainer] Read the results
* Update DHARMa/cran-comments.md with text for submission (reverse dependency results, including affected packages whose maintainers were informed; explain any remaining notes)
  
## CRAN upload

* Build the tarball from the final submission branch and upload it at <https://cran.r-project.org/submit.html>, with the new section of DHARMa/cran-comments.md in "Optional comment" (if not uploaded by the maintainer, explain this there)
  * [maintainer] Confirm the upload via the link in CRAN's e-mail
  * [maintainer] Forward CRAN's reply to the team
  * If changes are requested: fix them, add a "Submission n" section to DHARMa/cran-comments.md that says how they were addressed, and upload again as above

## Package accepted

* Squash-merge the submission branch into `master` (commit text as in [MAINTAINING.md](../../MAINTAINING.md))
* Only before the first release with the pkgdown website (0.6.0): in Settings > Pages set Source to "GitHub Actions", check in Settings > Environments > github-pages that tags `v*` are allowed, and delete `_config.yml` (Jekyll site)
* On GitHub: create a release with tag `v<version>` on `master` and close the release milestone. The release text starts with a short overview of the release (one to three sentences, based on DHARMa/cran-comments.md), followed by the NEWS section of the version
* Publishing the release builds and deploys the website <https://florianhartig.github.io/DHARMa/> (workflow `pkgdown` under Actions); check that it ran and that the site shows the new version
* Set the version in DESCRIPTION to the next planned release and add a matching heading at the top of DHARMa/NEWS.md



### Code for archiving a stale branch

```bash
git fetch origin --prune
git tag archive/<branch> origin/<branch>
git push origin archive/<branch>
git push origin --delete refs/heads/<branch>
```
