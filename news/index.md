# Changelog

## RKazam 0.0.0.9063 (2026-11-28)

### Chore

- Tidy DESCRIPTION with usethis::use_tidy_description()
  ([\#128](https://github.com/r-dbi/RKazam/issues/128)).

### Continuous integration

- Sync the workflows with cynkra/cynkratemplate
  ([\#127](https://github.com/r-dbi/RKazam/issues/127)).

## RKazam 0.0.0.9062 (2026-11-27)

### Continuous integration

- Sync the workflows with cynkra/cynkratemplate
  ([\#125](https://github.com/r-dbi/RKazam/issues/125)).

## RKazam 0.0.0.9061 (2026-10-11)

### Chore

- Auto-update from GitHub Actions
  ([\#123](https://github.com/r-dbi/RKazam/issues/123)).

## RKazam 0.0.0.9060 (2026-09-27)

### Chore

- Auto-update from GitHub Actions
  ([\#118](https://github.com/r-dbi/RKazam/issues/118)).

### Continuous integration

- Run coverage checks after pkgdown push.

## RKazam 0.0.0.9059 (2026-09-26)

- Refactor(ci): Serve the revdep scripts with the actions instead of
  copying them (cynkra/cynkratemplate#149).

- Feat(ci): Run R-hub checks on every `cran-*` push, through
  `rhub-setup` and `rhub-check` actions (cynkra/cynkratemplate#145).

- Feat(ci): Report coverage on pull requests from this repository
  (cynkra/cynkratemplate#146).

- Ci: Bound every job with `timeout-minutes`
  (cynkra/cynkratemplate#144).

- Fix(revdep2): Let a slice with no packages check nothing instead of
  failing (cynkra/cynkratemplate#150).

- Feat: Build a binary package in every check job and share it as an
  artifact (cynkra/cynkratemplate#141).

- Fix(ci): Collect the fleet’s workflow fixes after the move to central
  actions (cynkra/cynkratemplate#139).

## RKazam 0.0.0.9058 (2026-09-15)

### Documentation

- Point the coverage badge at the branch that exists
  ([\#112](https://github.com/r-dbi/RKazam/issues/112)).

## RKazam 0.0.0.9057 (2026-09-13)

### Chore

- Auto-update from GitHub Actions
  ([\#118](https://github.com/r-dbi/RKazam/issues/118)).

- Remove Copilot setup steps.

### Continuous integration

- Align with cynkratemplate.

### Documentation

- Derive `README.md` from a `README.Rmd`
  ([\#115](https://github.com/r-dbi/RKazam/issues/115)).

- State the goals and non-goals
  ([\#114](https://github.com/r-dbi/RKazam/issues/114)).

### Uncategorized

- Refactor(ci): Serve the actions from this repository instead of
  copying them (cynkra/cynkratemplate#121).

- Refactor(ci): Move every script out of the workflows and into a named
  action (cynkra/cynkratemplate#120).

- Refactor(ci): Make an action of what the workflows say more than once.

- Refactor(ci): Move every script that could change out of the
  workflows.

- Refactor(ci): Extract the last three scripts, which only a named
  action can hold.

- Fix(ci): Keep the raw name expression out of the running job’s step
  list (cynkra/cynkratemplate#119).

- Fix(fledge): Push the bump to the default branch wherever that is
  allowed (cynkra/cynkratemplate#117).

## RKazam 0.0.0.9056 (2026-09-13)

### Features

#### ci

- Align the `revdep2`, `revdep4` and `revdepx` subsystems with
  `rigraph`.

### Uncategorized

- Ci: Fail the roxygenize step on roxygen2 warnings
  ([\#111](https://github.com/r-dbi/RKazam/issues/111)).

## RKazam 0.0.0.9055 (2026-09-05)

### Bug fixes

#### ci

- Backport kit fixes from `rigraph`, `duckdb-r` and `dm`.

## RKazam 0.0.0.9054 (2026-08-08)

### Continuous integration

- Wrap the commit status update into an action.

- Route ccache through one-word compiler wrappers on Unix.

- Name every step and restore the log entry `setup-pandoc` swallows.

## RKazam 0.0.0.9053 (2026-08-06)

### Chore

- Auto-update from GitHub Actions
  ([\#106](https://github.com/r-dbi/RKazam/issues/106)).

### Continuous integration

- Add sharded `revdep2` workflow.

### fledge

- Bump version to 0.0.0.9051
  ([\#105](https://github.com/r-dbi/RKazam/issues/105)).

## RKazam 0.0.0.9052 (2026-08-05)

### Chore

- Auto-update from GitHub Actions
  ([\#99](https://github.com/r-dbi/RKazam/issues/99)).

- Auto-update from GitHub Actions
  ([\#106](https://github.com/r-dbi/RKazam/issues/106)).

### Continuous integration

- Remove unused pr-commands workflow.

### fledge

- Bump version to 0.0.0.9049
  ([\#103](https://github.com/r-dbi/RKazam/issues/103)).

- Bump version to 0.0.0.9048
  ([\#102](https://github.com/r-dbi/RKazam/issues/102)).

## RKazam 0.0.0.9051 (2026-07-28)

### fledge

- Bump version to 0.0.0.9045
  ([\#97](https://github.com/r-dbi/RKazam/issues/97)).

- Bump version to 0.0.0.9044
  ([\#95](https://github.com/r-dbi/RKazam/issues/95)).

- Bump version to 0.0.0.9044
  ([\#96](https://github.com/r-dbi/RKazam/issues/96)).

## RKazam 0.0.0.9050 (2026-07-25)

### Continuous integration

- Lock down `format-suggest` egress (audit → block).

## RKazam 0.0.0.9049 (2026-07-24)

### Bug fixes

#### ci

- Emit empty package matrix when there are no (rev)deps.

### fledge

- Bump version to 0.0.0.9044
  ([\#93](https://github.com/r-dbi/RKazam/issues/93)).

## RKazam 0.0.0.9048 (2026-07-22)

### Continuous integration

- Run on Ubuntu 26.04.

- Align workflows with template.

## RKazam 0.0.0.9047 (2026-07-02)

### Chore

- Auto-update from GitHub Actions
  ([\#99](https://github.com/r-dbi/RKazam/issues/99)).

## RKazam 0.0.0.9046 (2026-05-24)

### Continuous integration

- Update ccache-action reference.

- Bump action version.

## RKazam 0.0.0.9045 (2026-05-16)

### fledge

- Bump version to 0.0.0.9040
  ([\#86](https://github.com/r-dbi/RKazam/issues/86)).

## RKazam 0.0.0.9044 (2026-05-13)

### Chore

- Add ccache to `.gitignore` and `.Rbuildignore`.

### Continuous integration

- Create snapshot update PR against correct branch.

- Add reference to `/apply-patch` workflow in commit message.

- Clarify rationale for not deploying on schedule.

- Only run fledge on pushes to main.

- Tweak fledge workflow and ccache action.

## RKazam 0.0.0.9043 (2026-05-06)

### Continuous integration

- Cosmetics.

- Bump action versions.

- Install clang-format-21.

- Align fledge workflow.

- Harmonize.

## RKazam 0.0.0.9042 (2026-05-04)

### Chore

- Auto-update from GitHub Actions
  ([\#89](https://github.com/r-dbi/RKazam/issues/89)).

## RKazam 0.0.0.9041 (2026-03-19)

### Chore

- Auto-update from GitHub Actions
  ([\#87](https://github.com/r-dbi/RKazam/issues/87)).

## RKazam 0.0.0.9040 (2026-03-13)

### Chore

- Auto-update from GitHub Actions
  ([\#82](https://github.com/r-dbi/RKazam/issues/82)).

## RKazam 0.0.0.9039 (2026-03-08)

### Chore

- Auto-update from GitHub Actions
  ([\#80](https://github.com/r-dbi/RKazam/issues/80)).

## RKazam 0.0.0.9038 (2026-01-14)

### Continuous integration

- Fix comment ([\#78](https://github.com/r-dbi/RKazam/issues/78)).

- Tweaks ([\#77](https://github.com/r-dbi/RKazam/issues/77)).

- Test all R versions on branches that start with cran-
  ([\#76](https://github.com/r-dbi/RKazam/issues/76)).

## RKazam 0.0.0.9037 (2025-11-17)

### Continuous integration

- Install binaries from r-universe for dev workflow
  ([\#74](https://github.com/r-dbi/RKazam/issues/74)).

## RKazam 0.0.0.9036 (2025-11-12)

### Continuous integration

- Fix reviewdog and add commenting workflow
  ([\#72](https://github.com/r-dbi/RKazam/issues/72)).

## RKazam 0.0.0.9035 (2025-11-11)

### Chore

- Auto-update from GitHub Actions
  ([\#67](https://github.com/r-dbi/RKazam/issues/67)).

### Continuous integration

- Use workflows for fledge
  ([\#70](https://github.com/r-dbi/RKazam/issues/70)).

- Sync ([\#69](https://github.com/r-dbi/RKazam/issues/69)).

- Use reviewdog for external PRs
  ([\#68](https://github.com/r-dbi/RKazam/issues/68)).

- Cleanup and fix macOS
  ([\#66](https://github.com/r-dbi/RKazam/issues/66)).

- Format with air, check detritus, better handling of `extra-packages`
  ([\#65](https://github.com/r-dbi/RKazam/issues/65)).

## RKazam 0.0.0.9034 (2025-05-04)

### Continuous integration

- Enhance permissions for workflow
  ([\#63](https://github.com/r-dbi/RKazam/issues/63)).

## RKazam 0.0.0.9033 (2025-04-30)

### Continuous integration

- Permissions, better tests for missing suggests, lints
  ([\#61](https://github.com/r-dbi/RKazam/issues/61)).

- Only fail covr builds if token is given
  ([\#58](https://github.com/r-dbi/RKazam/issues/58)).

- Always use `_R_CHECK_FORCE_SUGGESTS_=false`
  ([\#57](https://github.com/r-dbi/RKazam/issues/57)).

- Correct installation of xml2
  ([\#54](https://github.com/r-dbi/RKazam/issues/54)).

- Explain ([\#52](https://github.com/r-dbi/RKazam/issues/52)).

- Add xml2 for covr, print testthat results
  ([\#51](https://github.com/r-dbi/RKazam/issues/51)).

- Avoid failure in fledge workflow if no changes
  ([\#44](https://github.com/r-dbi/RKazam/issues/44)).

## RKazam 0.0.0.9032 (2024-12-14)

### Bug fixes

- Reexport all generics as expected by DBItest.

### Chore

- Qualify
  [`packageVersion()`](https://rdrr.io/r/utils/packageDescription.html).

- Bump versions.

### Documentation

- Document.

## RKazam 0.0.0.9031 (2024-12-08)

### Continuous integration

- Fetch tags for fledge workflow to avoid unnecessary NEWS entries
  ([\#42](https://github.com/r-dbi/RKazam/issues/42)).

## RKazam 0.0.0.9030 (2024-12-07)

### Continuous integration

- Use larger retry count for lock-threads workflow
  ([\#40](https://github.com/r-dbi/RKazam/issues/40)).

## RKazam 0.0.0.9029 (2024-12-02)

### Documentation

- Use qualified `\link{}` in favor of `\linkS4class{}`.

## RKazam 0.0.0.9028 (2024-12-01)

### Continuous integration

- Remove Aviator.

### Documentation

- Convert `\linkS4class{}` to `\link[]{}`
  ([\#35](https://github.com/r-dbi/RKazam/issues/35)).

## RKazam 0.0.0.9027 (2024-11-30)

### Continuous integration

- Remove Aviator.

### Documentation

- Convert `\linkS4class{}` to `\link[]{}`
  ([\#35](https://github.com/r-dbi/RKazam/issues/35)).

## RKazam 0.0.0.9026 (2024-11-29)

### Continuous integration

- Remove Aviator.

### Documentation

- Convert `\linkS4class{}` to `\link[]{}`
  ([\#35](https://github.com/r-dbi/RKazam/issues/35)).

## RKazam 0.0.0.9025 (2024-11-28)

### Continuous integration

- Ignore errors when removing pkg-config on macOS
  ([\#34](https://github.com/r-dbi/RKazam/issues/34)).

## RKazam 0.0.0.9024 (2024-11-27)

### Continuous integration

- Explicit permissions
  ([\#33](https://github.com/r-dbi/RKazam/issues/33)).

## RKazam 0.0.0.9023 (2024-11-26)

### Continuous integration

- Use styler from main branch
  ([\#32](https://github.com/r-dbi/RKazam/issues/32)).

## RKazam 0.0.0.9022 (2024-11-25)

### Continuous integration

- Need to install R on Ubuntu 24.04
  ([\#31](https://github.com/r-dbi/RKazam/issues/31)).

- Use Ubuntu 24.04 and styler PR
  ([\#29](https://github.com/r-dbi/RKazam/issues/29)).

## RKazam 0.0.0.9021 (2024-11-22)

### Continuous integration

- Correctly detect branch protection
  ([\#28](https://github.com/r-dbi/RKazam/issues/28)).

## RKazam 0.0.0.9020 (2024-11-18)

### Continuous integration

- Use stable pak ([\#27](https://github.com/r-dbi/RKazam/issues/27)).

## RKazam 0.0.0.9019 (2024-11-11)

### Continuous integration

- Trigger run ([\#26](https://github.com/r-dbi/RKazam/issues/26)).

  - ci: Trigger run

  - ci: Latest changes

## RKazam 0.0.0.9018 (2024-10-28)

### Continuous integration

- Use pkgdown branch
  ([\#25](https://github.com/r-dbi/RKazam/issues/25)).

  - ci: Use pkgdown branch

  - ci: Updates from duckdb

  - ci: Trigger run

## RKazam 0.0.0.9017 (2024-09-15)

### Continuous integration

- Install via R CMD INSTALL ., not pak
  ([\#24](https://github.com/r-dbi/RKazam/issues/24)).

  - ci: Install via R CMD INSTALL ., not pak

  - ci: Bump version of upload-artifact action

## RKazam 0.0.0.9016 (2024-08-31)

### Chore

- Auto-update from GitHub Actions.

  Run: <https://github.com/r-dbi/RKazam/actions/runs/10425482924>

- Auto-update from GitHub Actions.

  Run: <https://github.com/r-dbi/RKazam/actions/runs/10200160548>

- Auto-update from GitHub Actions.

  Run: <https://github.com/r-dbi/RKazam/actions/runs/9728443838>

- Auto-update from GitHub Actions.

  Run: <https://github.com/r-dbi/RKazam/actions/runs/9691616931>

### Continuous integration

- Install local package for pkgdown builds.

- Improve support for protected branches with fledge.

- Improve support for protected branches, without fledge.

- Sync with latest developments.

- Use v2 instead of master.

- Inline action.

- Use dev roxygen2 and decor.

- Fix on Windows, tweak lock workflow.

- Avoid checking bashisms on Windows.

- Better commit message.

- Bump versions, better default, consume custom matrix.

- Recent updates.

## RKazam 0.0.0.9015 (2024-01-24)

- Internal changes only.

## RKazam 0.0.0.9014 (2024-01-15)

- Internal changes only.

## RKazam 0.0.0.9013 (2023-12-26)

- Internal changes only.

## RKazam 0.0.0.9012 (2023-12-23)

### Chore

- Bump dependencies.

- Add Aviator configuration.

### Documentation

- Use dbitemplate ([@maelle](https://github.com/maelle),
  [\#22](https://github.com/r-dbi/RKazam/issues/22)).

## RKazam 0.0.0.9011 (2023-12-18)

- Internal changes only.

## RKazam 0.0.0.9010 (2023-11-10)

### Testing

- Skip helper if DBItest is not installed
  ([\#21](https://github.com/r-dbi/RKazam/issues/21)).

## RKazam 0.0.0.9009 (2023-11-06)

### Chore

- Add Aviator configuration.

### Testing

- Only run if DBItest is installed
  ([\#20](https://github.com/r-dbi/RKazam/issues/20)).

## RKazam 0.0.0.9008 (2023-10-09)

### Features

- Bring back improvements from adbc package
  ([\#19](https://github.com/r-dbi/RKazam/issues/19)).

## RKazam 0.0.0.9007 (2023-03-24)

- Internal changes only.

## RKazam 0.0.0.9006 (2023-02-17)

- Internal changes only.

## RKazam 0.0.0.9005 (2022-12-30)

- Internal changes only.

## RKazam 0.0.0.9004 (2022-12-24)

- Harmonize yaml formatting.

- Revert changes to matrix section.

## RKazam 0.0.0.9003 (2021-12-18)

- Make method definition more similar to S3
  ([\#14](https://github.com/r-dbi/RKazam/issues/14)).
- Compatibility with DBItest 1.7.2
  ([\#13](https://github.com/r-dbi/RKazam/issues/13)).
- Switch to CC0 license
  ([\#7](https://github.com/r-dbi/RKazam/issues/7)).
- Prepare for CII badge
  ([\#6](https://github.com/r-dbi/RKazam/issues/6)).
- Add comment pointing to implementations that help grow a data frame
  ([\#3](https://github.com/r-dbi/RKazam/issues/3)).

## RKazam 0.0.0.9002 (2020-12-22)

- Converted to template repository on GitHub
  ([\#8](https://github.com/r-dbi/RKazam/issues/8)).

## RKazam 0.0.0.9001 (2020-12-05)

- Switch to GitHub Actions
  ([\#9](https://github.com/r-dbi/RKazam/issues/9)).
- Prefer
  [`testthat::skip()`](https://testthat.r-lib.org/reference/skip.html)
  over `skip()` so that tests run cleanly
  ([\#5](https://github.com/r-dbi/RKazam/issues/5)).
- Add ellipsis `...` to the signature of all DBI methods.
- Travis tests pass.
- Enable Travis CI.
- Compatibility with current DBI: Use default method for
  `dbGetInfo(DBIResult)`.
