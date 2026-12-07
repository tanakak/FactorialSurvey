# cran-comments

## Submission summary

This is an update of FactorialSurvey from 0.3.0 (published on CRAN on
2026-11-20) to 0.4.0. It adds functions and arguments only; code written for
0.3.0 runs unchanged. The main additions are:

- `fs_responses()` and `fs_check_responses()` for bringing survey exports
  into long format and screening them;
- `predict()`, `tidy()` and `glance()` methods;
- a `by` argument to `fs_mwtp()` and `fs_ewtp()` for comparisons between
  groups of respondents;
- an optional respondent random intercept in `fs_betareg()` and
  `fs_logit()`, fitted with the suggested packages 'glmmTMB' and 'lme4';
- an `upper` argument to `fs_ewtp()`.

## Test environments

- local: macOS, R 4.6.2
- local: Ubuntu 24.04, R 4.3.3
- GitHub Actions: ubuntu-latest (devel, release, oldrel-1), macos-latest
  (release), windows-latest (release)
- win-builder: R-devel (2026-11-17 r90926 ucrt), Status: OK

## R CMD check results

0 errors | 0 warnings | 0 notes

## Notes for the reviewers

- The new suggested packages 'generics', 'glmmTMB', 'lme4' and 'numDeriv'
  (like the existing 'margins' and 'openxlsx') are used conditionally, guarded
  by `requireNamespace()`; tests that need them use `skip_if_not_installed()`
  and vignette chunks that need them are evaluated only when they are
  available. The package checks cleanly with `_R_CHECK_DEPENDS_ONLY_=true`.
- `tidy()` and `glance()` methods are registered for the 'generics' generics
  with delayed S3 registration (`S3method(generics::tidy, ...)`), so
  'generics' is not imported.
- Functions with a `seed` argument save `.Random.seed` on entry and restore it
  with `on.exit()`, so the caller's random number stream is left as it was.
- `fs_export()` writes only to the file path given by the user. Examples,
  tests and the vignette write to `tempdir()` or not at all. No function
  writes to the user's home directory or changes options or the working
  directory.
- Every example runs in under four seconds.
- The documentation uses British spelling, declared with `Language: en-GB`.

## Downstream dependencies

There are no reverse dependencies.
