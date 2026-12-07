<!-- NEWS.md is maintained by https://fledge.cynkra.com, contributors should not edit this file -->

# profile 1.0.4.9026

## Chore

- Auto-update from GitHub Actions (#103).


# profile 1.0.4.9025

## Chore

- Tidy DESCRIPTION with usethis::use_tidy_description() (#101).

## Continuous integration

- Sync the workflows with cynkra/cynkratemplate (#100).


# profile 1.0.4.9024

## Continuous integration

- Sync the workflows with cynkra/cynkratemplate (#98).


# profile 1.0.4.9023

## Chore

- Auto-update from GitHub Actions (#96).


# profile 1.0.4.9022

## Bug fixes

### ci

- Restore the custom `before-install` action (#93).

## Chore

- Auto-update from GitHub Actions (#95).

## Continuous integration

- Run coverage checks after pkgdown push.

## Uncategorized

- Feat(ci): Render `README.md` and `index.md` in CI (cynkra/cynkratemplate#118).


# profile 1.0.4.9021

## Documentation

- Break lines at meaning boundaries (#86).

- Drop the branch from the coverage badge (#85).

- Harmonize README and pkgdown front page rendering (#84).

- Use `pak::pak()` for the development install (#82).

## Uncategorized

- Refactor(ci): Serve the revdep scripts with the actions instead of copying them (cynkra/cynkratemplate#149).

- Feat(ci): Run R-hub checks on every `cran-*` push, through `rhub-setup` and `rhub-check` actions (cynkra/cynkratemplate#145).

- Feat(ci): Report coverage on pull requests from this repository (cynkra/cynkratemplate#146).

- Ci: Bound every job with `timeout-minutes` (cynkra/cynkratemplate#144).

- Fix(revdep2): Let a slice with no packages check nothing instead of failing (cynkra/cynkratemplate#150).

- Feat: Build a binary package in every check job and share it as an artifact (cynkra/cynkratemplate#141).

- Fix(ci): Collect the fleet's workflow fixes after the move to central actions (cynkra/cynkratemplate#139).


# profile 1.0.4.9020

## Chore

- Remove Copilot setup steps.

## Uncategorized

- Refactor(ci): Serve the actions from this repository instead of copying them (cynkra/cynkratemplate#121).

- Refactor(ci): Move every script out of the workflows and into a named action (cynkra/cynkratemplate#120).

- Refactor(ci): Make an action of what the workflows say more than once.

- Refactor(ci): Move every script that could change out of the workflows.

- Refactor(ci): Extract the last three scripts, which only a named action can hold.

- Fix(ci): Keep the raw name expression out of the running job's step list (cynkra/cynkratemplate#119).

- Fix(fledge): Push the bump to the default branch wherever that is allowed (cynkra/cynkratemplate#117).

- Fix(ci): Make a failing `rcc` run say what failed, and link to it (cynkra/cynkratemplate#115).

- Fix(ci): Exempt deprecation warnings from the roxygenize warning gate (cynkra/cynkratemplate#114).


# profile 1.0.4.9019

## Features

### ci

- Align the `revdep2`, `revdep4` and `revdepx` subsystems with `rigraph`.

## Uncategorized

- Perf(revdepx): Compile the revdeps' checks through ccache.

- Fix(ci): Survive an archived CRAN package, and install it from where it still lives.

- Ci: Fail the roxygenize step on roxygen2 warnings (#111).


# profile 1.0.4.9018

## Bug fixes

### ci

- Backport kit fixes from `rigraph`, `duckdb-r` and `dm`.


# profile 1.0.4.9017

## Continuous integration

- Wrap the commit status update into an action.

- Route ccache through one-word compiler wrappers on Unix.

- Name every step and restore the log entry `setup-pandoc` swallows.


# profile 1.0.4.9016

## Continuous integration

- Add sharded `revdep2` workflow.

## Uncategorized

- Ci: Harden `workflow_run` workflows against untrusted pull requests (#106).

- Ci: Pin third-party actions to commits and let Renovate keep them pinned (#105).


# profile 1.0.4.9015

## Chore

- Auto-update from GitHub Actions (#77).

## Continuous integration

- Remove unused pr-commands workflow.

## Uncategorized

- Ci: Give every workflow and job an explicit `permissions` block (#103).

- Ci: Pass workflow context through the environment, not into script text (#102).

- Ci: Add a Windows arm64 (`windows-11-arm`) check on R-release (#99).


# profile 1.0.4.9014

- Ci: Run all smoke-test checks even when one fails (#97).

- Ci: Apply matrix `env` vars in the workflow, not in custom actions (#95).

- Ci: Link the responsible workflow run in snapshot update PRs (#96).


# profile 1.0.4.9013

## Continuous integration

- Lock down `format-suggest` egress (audit → block).


# profile 1.0.4.9012

## Bug fixes

### ci

- Emit empty package matrix when there are no (rev)deps.

## Uncategorized

- Ci: Harden `format-suggest` against `pull_request_target` pwn requests (#93).


# profile 1.0.4.9011

## Continuous integration

- Run on Ubuntu 26.04.

- Align workflows with template.


# profile 1.0.4.9010

## Continuous integration

- Update ccache-action reference.

- Bump action version.


# profile 1.0.4.9009

- Ci: Unify fledge.yaml across cynkratemplate and fledge (#86).


# profile 1.0.4.9008

## Chore

- Add ccache to `.gitignore` and `.Rbuildignore`.

## Continuous integration

- Create snapshot update PR against correct branch.

- Add reference to `/apply-patch` workflow in commit message.

- Clarify rationale for not deploying on schedule.

- Only run fledge on pushes to main.

- Tweak fledge workflow and ccache action.


# profile 1.0.4.9007

## Continuous integration

- Cosmetics.

- Bump action versions.

- Install clang-format-21.

- Align fledge workflow.

- Harmonize.


# profile 1.0.4.9006

## Chore

- Auto-update from GitHub Actions (#63).


# profile 1.0.4.9005

## Chore

- Auto-update from GitHub Actions (#61).


# profile 1.0.4.9004

## Continuous integration

- Ignore RProtoBuf for R \< 4.3, cannot be installed.


# profile 1.0.4.9003

## Continuous integration

- Fix comment (#56).

- Tweaks (#55).

- Test all R versions on branches that start with cran- (#54).


# profile 1.0.4.9002

## Continuous integration

- Install binaries from r-universe for dev workflow (#52).


# profile 1.0.4.9001

## Continuous integration

- Fix reviewdog and add commenting workflow (#50).


# profile 1.0.4.9000

## Chore

- Use `check_installed()` (#18).

## Continuous integration

- Use workflows for fledge (#48).

- Sync (#47).

## fledge

- CRAN release v1.0.4 (#46).


# profile 1.0.4 (2025-09-29)

## Chore

- Fix test (#17).

- Fix `dm_from_profile()`.

- Use testthat edition 3.


# profile 1.0.3 (2022-08-22)

## Chore

- Adapt to rlang >= 1.0.0.

- Switch to GitHub Actions (#12).

- Require tibble 3.0.0 (#11).


# profile 1.0.2 (2020-05-11)

- New `dm_from_profile()` (#10).


# profile 1.0.1 (2020-05-01)

- `?read_pprof` uses example conditional on availability of RProtoBuf.

# profile 1.0 (2018-01-05)

Initial release. Exported functions:

- `read_rprof(path, ..., version = "1.0")` and `write_rprof(x, path)` for reading files generated by `Rprof()` and writing compatible files.

- `read_pprof(path, ..., version = "1.0")` and `write_pprof(x, path)` for reading and writing files understood by `pprof`.

- `validate_profile(x)` for validating profile data, called by the readers and writers.
