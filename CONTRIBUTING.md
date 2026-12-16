# Contributing to DHARMa

Contributions to DHARMa are welcome! This document describes how to contribute effectively and what to expect from the process. Tasks of the DHARMa team (the maintainer, i.e., the person listed as `cre` in `DHARMa/DESCRIPTION`, and the collaborators with write access to this repository), such as preparing a CRAN release, are described in [Maintaining DHARMa](MAINTAINING.md).

## Ways to contribute

### Asking for help and reporting issues

DHARMa is open-source software, and in the spirit of open source, questions and answers should be public, so that other people can profit from them as well. Please ask questions, report problems and suggest features on the [DHARMa issue tracker](https://github.com/florianhartig/DHARMa/issues), after searching the existing issues. Alternatively, you can post on [Cross Validated](https://stats.stackexchange.com) and e-mail the link to the maintainer, who can then comment there. If you have concerns posting to a public forum, you can also write to the maintainer by e-mail (run `maintainer("DHARMa")` in R to get the address).

It is easier to help you if your question is well structured. Typically, it contains:

1. the motivation of the study,
2. your model and DHARMa code as you execute it,
3. DHARMa results / error messages, and the output of `sessionInfo()`,
4. your question.

For problems and errors, please always include a minimal reproducible example: code that runs as is in a fresh R session and shows the problem. See [How to make a great R reproducible example](https://stackoverflow.com/questions/5963269/how-to-make-a-great-r-reproducible-example) and the [reprex](https://cran.r-project.org/package=reprex) package. Use data that everyone can access, if possible: a dataset that comes with R or a package (e.g., `data(mtcars)`), simulated data (e.g., with `DHARMa::createData()`), or a small or randomized part of your data pasted into the example with `dput(head(myData, 30))`. If you do not want to share your data in public, create the example in public and send the data privately by e-mail. Problem reports without a reproducible example may be closed.

Please write issues so that they are understandable without earlier discussions. If you have already diagnosed the problem or have ideas for a fix, including that analysis is very helpful. You are also welcome to comment on existing issues, for example by adding examples or proposing solutions.

### Submitting pull requests

Please open or comment on an issue before you start working on a pull request, so that the approach can be discussed before you invest time in an implementation. This avoids situations where a pull request cannot be merged because of design conflicts that could have been resolved earlier. Only trivial fixes (e.g., typos or a factual error in the documentation) can go directly to a pull request. Other pull requests from contributors outside the DHARMa team may be closed without detailed review if they were not discussed in an issue first, or if reviewing them would take more effort than they are likely to add, whether or not AI was used. The team decides which contributions fit the package and may decline them, usually with a short reason; there is no guaranteed response time. See [Pull request workflow](#pull-request-workflow) below.

When working on changes, note that there is extensive code for tests and development purposes outside the package in the folder `Code/` of this repository (see the [README](Code/README.md) there for its structure). You may find useful context there. Changes to `Code/` follow the same workflow.

If you would like DHARMa to support a further R package or model class, see [Adding support for new R packages](ADDING_PACKAGES.md).

## Policy on AI-generated contributions

This policy applies to contributors outside the DHARMa team; only the disclosure of AI use (last paragraph) applies to everyone.

**Issues, pull requests and comments that AI agents or automated tools create autonomously are not accepted.** We may close, hide or lock them without review, also if they are posted in bulk or if their author cannot answer questions about them; accounts that do this repeatedly may be blocked.

The maintainer must be able to understand, evaluate, and take long-term responsibility for every change integrated into DHARMa. AI-generated code can look correct but contain subtle errors, and reviewing it burdens the maintainer disproportionately; for a scientific package where correctness is critical, this risk is not acceptable.

This policy covers issues, pull requests and comments submitted autonomously by AI agents, as well as contributions where the submitter does not have a full, independent understanding of the proposed changes. Having a tool post a contribution at your explicit request, after you have checked its content, does not count as autonomous.

Using AI tools as a personal aid during development is a matter of individual choice. However, any contribution must be authored and understood by a human who can explain, defend, and iterate on the proposed changes.

If you are unsure whether your contribution complies with this policy, ask yourself: can you explain every line of your proposed change and its consequences for the rest of the codebase? If not, please open an issue describing the problem or idea instead of a pull request.

For everyone, including the DHARMa team: if AI tools wrote substantial parts of your code or text, you must say so briefly at the end of your issue or pull request description (one sentence is enough, e.g., "Code drafted with an AI assistant, checked and tested by me."; naming the tool is not required); comments and commits need no such note. Instructions for AI coding agents, including those used by the DHARMa team, are in [AGENTS.md](AGENTS.md).

## Pull request workflow

`master` is the development branch; CRAN releases are tagged on `master` (e.g., `v0.5.0`). There are no separate development or release branches, except a short-lived branch `v<version>-cranSubmission` for each CRAN submission (see the [CRAN submission checklist](Code/DHARMaCRAN/Checklist.md)).

- Members of the DHARMa team create branches in this repository; other contributors work in a fork, where the branch name is up to them.
- Every branch in this repository addresses at least one issue (except trivial fixes, see [Submitting pull requests](#submitting-pull-requests)). Create it from `master` and name it as follows, with `-` as separator and `<shortName>` in lowerCamelCase:
  - one issue: `i<issue number>-<shortName>`, e.g., `i562-jitterPoints`.
  - several closely related issues for the same release: `v<release>-<shortName>`, e.g., `v0.5.1-docFixes`.
  - trivial fixes without an issue: `<shortName>`, e.g., `fixTypoVignette`.
  - Do not name a branch exactly like a release tag (e.g., `v0.5.1`).
- Keep each pull request focused on one issue, or on several closely related issues for the same release, and open it against `master`. Do not split one issue across several pull requests; follow-up work gets a new issue.
- Keep the diff small: no unrelated reformatting or refactoring, and reuse existing helper functions instead of duplicating logic.
- Once the approach is agreed in the issue, open the pull request early, as a draft if the work is not finished yet, so that work in progress is visible and linked to its issues. If the work is abandoned, close the pull request with a short explanation. Issues and pull requests that wait for the contributor's reply for more than three months may be closed (they can be reopened when you reply); the team may finish the work in a new pull request, and the NEWS credit stays with the original contributor.
- A pull request or commit that resolves an issue should contain `Fixes #351` or `Closes #351` (with your issue number) in its description or commit message, so that GitHub closes the issue automatically when it is merged into `master`. For several issues, repeat the keyword for each, e.g., `Fixes #567, fixes #568`.
- Fill in the sections of the pull request template and go through the checklist in its comment before submitting. Pull requests from contributors outside the DHARMa team are reviewed before they are merged. If we decide to merge a pull request, we ask for changes only where something is wrong; smaller adjustments and follow-up work are done by the team after the merge, and the NEWS credit stays with the contributor.
- Titles of issues and commit subject lines are short plain text (ideally under 70 characters, no backticks) naming the function or area and the problem or change, so that a list of titles is understandable without opening them; avoid vague titles such as "Small fixes" or "Revisions to X". The issue templates show examples.
- In commit messages, separate the body (if any) from the subject line by an empty line.
- Pull request titles are short plain text stating the general idea, without issue numbers, e.g., "Fixes to grouping calculations". Keep pull request descriptions and commit messages short, but make each change understandable without the issue: one bullet per change naming the function and argument, what it did before (what users saw) and what it does now, e.g., "testCategorical(): failed for factors with unused levels; these levels are now ignored". Background and discussion belong in the issues.
- After the merge, branches in this repository are deleted automatically.

## Code and documentation standards

- DHARMa is an R package; the package itself is in the subfolder `DHARMa/`. Please follow the existing code style and conventions:
  - Use meaningful names; function and variable names in lowerCamelCase. Accessor functions start with `get` (e.g., `getSimulations`, `getResiduals`).
  - Help files are written in American English; parameter descriptions start in lower case.
  - Code that addresses a specific problem described in an issue and is not self-explanatory (e.g., a workaround for another package) gets a short comment with the issue number and, if it fits in a few words, the problem it solves, e.g., `# fixes #538 (restore simcodes of model object)`. Use such comments sparingly, typically in one or two places per issue.
- Do not copy code from other sources unless its license is compatible with GPL (>= 3); this includes code produced by AI tools. Name the source and its license in a code comment and in the pull request description.
- New or changed functions should include roxygen2 documentation. The help files in `DHARMa/man/` are generated from it; do not edit them by hand, but run `devtools::document("DHARMa")` from the repository root. If a change alters behavior, update all documentation that describes it (help pages, examples, vignettes, README), also for functions the change does not touch. New exported functions must also be listed in the reference index in `DHARMa/_pkgdown.yml`; the pkgdown check on pull requests fails otherwise.
- If your contribution changes or adds functionality, please include or update tests in the matching `test*.R` file in `DHARMa/tests/testthat/`. Tests should check behavior that matters, not cosmetic details. Tests that expect an error or warning should check its message, e.g., `expect_warning(simulateResiduals(m), "Model was fit with prior weights")`; without it, the test also passes when the call fails for another reason. Tests that use random numbers should call `set.seed()` at the start of each `test_that()` block. Tests of specific cases that are not part of `R CMD check` go into `Code/DHARMaTests/` (see the README there).
- Add a short (ideally one-line) entry to `DHARMa/NEWS.md` under the topmost version heading for every user-visible change (no entry for bugs introduced after the last release), ending with the issue or pull request number(s) if there are any, e.g., `` * Small output fixes in `testCategorical()`, `testOutliers()` and `print.DHARMa` (#569). ``. For substantial contributions from outside the DHARMa team (see [Attribution and authorship](#attribution-and-authorship)), add the author's GitHub username first, e.g., `(@BertvanderVeen, #535)`.
- `R CMD check` runs on pull requests to `master` (GitHub Actions; for first-time contributors after approval by the DHARMa team) and must pass. Locally, it is usually sufficient to run the tests related to your change, e.g., `testthat::test_file("DHARMa/tests/testthat/testTests.R")` after `devtools::load_all("DHARMa")`.

## Attribution and authorship

Substantial contributions from outside the DHARMa team are credited in `DHARMa/NEWS.md` with the contributor's GitHub username (see [Code and documentation standards](#code-and-documentation-standards)). Substantial contributions include, but are not limited to: implementing support for a new model class, adding a meaningful new function or test, identifying and fixing a non-trivial bug, or making significant improvements to the documentation or vignette. The same credit applies to a diagnosis in an issue (a minimal example and the cause of a problem) when the fix is made by the team.

The maintainer decides on a listing as contributor (`ctb`) in the DESCRIPTION file or a mention in the README acknowledgements, typically for substantial or ongoing contributions, and on authorship (`aut`), which is reserved for people who take long-term responsibility for parts of the package.

By submitting a contribution, you agree that it is licensed under the license of the package (see [README](README.md#copyright-and-license)). The copyright of a contribution stays with its author, but does not extend to the package as a whole.

Minor corrections such as fixing typos, correcting punctuation, or making small formatting adjustments do not typically result in named acknowledgement, as is standard in open-source scientific software. If you are uncertain whether a planned contribution would qualify, you are welcome to ask in the relevant issue.
