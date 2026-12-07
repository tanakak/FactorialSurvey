# FactorialSurvey (development version)

Everything written for 0.3.0 still runs unchanged: this version only adds
arguments, functions and methods.

## New features

### Bringing responses in

* `fs_responses()` turns a survey export with one row per respondent and one
  column per rating into one row per rating, matched to the vignette that was
  rated. It works from a schedule made by `fs_assign()` (columns in
  presentation order) or from a design when the survey platform allocated
  blocks and orders itself (`by = "vignette"`, as in a Qualtrics Loop & Merge
  export). Character attributes become factors with the levels in design
  order, so the reference category is the first level given to
  `fs_defficient()`.

* `fs_check_responses()` reports, for each respondent, the number of ratings
  given and missing, their spread, straight-lining and, when completion times
  are supplied, speeding. It flags; it does not remove anyone.

### Predictions and reporting

* `predict()` methods for `fs_betareg` and `fs_logit` fits give the expected
  rating on the original scale (or the probability of a "yes") for any
  combination of attribute levels, with delta-method confidence intervals
  formed on the logit scale.

* `tidy()` and `glance()` methods (for the generics used by 'broom' and
  'modelsummary') return coefficients, fit statistics, MWTP and EWTP as plain
  data frames. 'generics' is a suggested package.

### Differences between respondents

* `fs_mwtp()` gains `by`, which computes MWTP for each group of a respondent
  characteristic from a model with attribute-by-characteristic interactions,
  together with differences from the first group and their tests. Numeric
  characteristics are compared at given values, `by = list(age = c(30, 50))`.
  `fs_ewtp()` gains the same argument. `plot()` draws groups side by side with
  different point shapes.

* `fs_betareg()` and `fs_logit()` gain `random`, which adds a normally
  distributed random intercept for each respondent. Ratings are fitted with
  'glmmTMB' and yes/no answers with 'lme4' using adaptive Gauss-Hermite
  quadrature (20 points by default), which estimates the spread of the
  intercepts more accurately than the Laplace approximation when respondents
  give few answers. Both are suggested packages. `predict()`, `fs_ewtp()` and
  the average marginal effects average over the random intercept by
  Gauss-Hermite quadrature and refer to the population of respondents
  (`re = "conditional"` gives the respondent at the centre instead); their
  intervals include the uncertainty of the random-intercept standard
  deviation. MWTP needs no adjustment. Random slopes are not supported.

### Expected willingness to pay

* `fs_ewtp()` gains `upper`, which truncates the willingness-to-pay
  distribution from above: at a given amount or, with `upper = "max"`, at the
  highest price in the data. The default, `Inf`, keeps the mean truncated at
  zero only (Hanemann 1989).

* `fs_ewtp()` now reports `share_below` and `share_within`: the shares of the
  untruncated EWTP that come from prices below the lowest price shown and
  from prices within the range shown. They make visible how much of an EWTP
  rests on extrapolation.

### Less repetition

* `fs_betareg()` and `fs_logit()` gain `price`. The name is stored with the
  fit, so `fs_mwtp()`, `fs_ewtp()` and `predict()` no longer need it.

* Data made by `fs_responses()`, `fs_assign()` and `fs_simulate_ratings()`, and
  the `bento` data, record which column identifies respondents and the rating
  scale. `fs_betareg()` and `fs_logit()` then cluster standard errors by
  respondent when `cluster` is not given, and `fs_betareg()` uses the recorded
  scale when `scale` is not given. Other data behave as before.

## Minor changes

* `fs_ewtp()` estimates gain the columns `share_below` and `share_within`,
  and, with `by`, `group`; `fs_mwtp()` estimates gain `group` with `by`.

# FactorialSurvey 0.3.0

First release submitted to CRAN.

## Bug fixes

* `fs_defficient()` produced wrong designs when attribute levels were given
  as numbers, such as `1:3` or `c(400, 600, 800)`. Numeric levels were passed
  to the search as a continuous variable, so the design was optimised for a
  linear slope and intermediate levels were rarely or never selected: with
  three-level attributes the middle level could disappear altogether, leaving
  its effect impossible to estimate. Every attribute is now treated as
  categorical during the search. The returned columns keep the type of the
  levels supplied.

* The D-efficiency reported by `fs_defficient()` was not a D-efficiency.
  Version 0.1.0 printed the criterion `D` of `AlgDesign::optFederov()`, which
  is computed on treatment-coded dummies and is about 0.2 to 0.3 even for an
  orthogonal array; version 0.2.0 reported `Dea`, a lower bound that applies
  to approximate designs. Both are replaced by the D-efficiency of Kuhfeld,
  Tobias and Garratt (1994), in percent, which equals 100 for an orthogonal
  array. The A-efficiency is reported alongside it. The `d_criterion`
  attribute has been removed.

* `fs_mwtp()` ignored any covariance matrix attached to an `fs_betareg`
  object and always used the model-based one. It now uses `vcov(object)`.

* `fs_defficient()` printed AlgDesign's progress notes, such as "No
  improvement over initial random design.", even with `verbose = FALSE`.
  They are now discarded.

* Printing a subset of an `fs_assignment` or `fs_design` object, such as
  `schedule[, c("respondent", "price")]`, failed with an error. Such subsets
  now print as plain data frames.

* `fs_betareg()` no longer passes on the warning from `betareg` that no valid
  starting value for the precision parameter was found. It is common with
  ratings piled up at the ends of the scale and does not affect the
  estimates.

## New features

* `fs_betareg()` gains `cluster`, for cluster-robust standard errors when
  each respondent rates several vignettes (`cluster = ~ id`). The clustered
  covariance matrix, from `sandwich::vcovCL()`, is used by `summary()`,
  `vcov()`, the average marginal effects and `fs_mwtp()`. Leaving `cluster`
  unspecified now issues a warning, because ordinary standard errors are not
  valid in this setting; they are much too small for the effects of
  respondent characteristics such as age or gender.
  `cluster = FALSE` treats ratings as independent without the warning.
  `sandwich` is a new import (it is already a dependency of `betareg`).

* `fs_ewtp()` computes the expected willingness to pay for complete policy
  scenarios, E(WTP) = ln(1 + exp(x'b)) / gamma, the mean of willingness to
  pay truncated at zero (Hanemann 1989) as applied to factorial surveys by
  Tanaka (2025) and Tanaka et al. (2027), with delta-method or Krinsky-Robb
  intervals. It accepts
  `fs_logit()` and `fs_betareg()` fits as well as logit-link `glm` and
  `betareg` models, and can average over rows to give a sample mean of
  individual EWTP.

* `fs_logit()` fits a binary logit model to yes/no responses, with
  cluster-robust standard errors, McFadden's pseudo R-squared and the share
  correctly predicted. `fs_mwtp()` and `fs_ewtp()` accept its fits.

* `fs_simulate_ratings()` generates ratings or yes/no responses to a design
  from coefficients you choose, with a respondent-specific shift, for
  checking analyses, teaching and power calculations.

* `plot()` methods for `fs_mwtp`, `fs_ewtp`, `fs_betareg` and `fs_logit`
  objects draw forest plots of willingness to pay, marginal effects or
  coefficients, and return `ggplot` objects that can be modified with `+`.
  `theme_fs()` exposes the theme they use. `ggplot2` is a new import.

* `fs_power()` estimates, by simulation, the power to detect each attribute
  effect and the precision of marginal willingness to pay for several sample
  sizes, analysing each simulated survey with clustered standard errors as
  the real data would be. `plot()` draws the power curves.

* New dataset `bento`: ratings of eight take-away lunch box vignettes by 48
  students, used in the examples and the new vignette.

* New vignette, `vignette("FactorialSurvey")`, walking through design, power,
  estimation and willingness to pay.

* `fs_efficiency()` computes the D- and A-efficiency of any design, including
  one built outside the package, and lists levels that never appear. Use it
  to check designs fielded in earlier surveys.

* `fs_defficient()` gains `linear`, for numeric attributes where only a slope
  is wanted. This reproduces the old behaviour deliberately, for the
  attributes named.

* `fs_design_eval()` reports the D- and A-efficiency and any missing levels,
  and gains `factors`, `model` and `linear` arguments.

## Documentation

* The author of *Theory of Optimal Experiments* (1972), on which the exchange
  algorithm in 'AlgDesign' is based, is now spelt correctly as Fedorov.
  The 'AlgDesign' function keeps its own name, `optFederov()`.

* DESCRIPTION declares `Language: en-GB`, matching the British spelling used
  throughout the documentation.


# FactorialSurvey 0.2.0

The design side of the workflow is now complete: a design can be built,
allocated to respondents in a balanced order, rendered as prose, and written
out for a survey platform without leaving R.

## New features

* `fs_defficient()` gains a `blocking` argument. The new default,
  `"optimal"`, allocates vignettes to blocks with `AlgDesign::optBlock()`, so
  each block is as informative as it can be on its own; `"random"` keeps the
  previous deal-them-out behaviour. The method used and the blocked
  D-criterion are recorded on the returned object. When the search fails the
  function falls back to random allocation and says so rather than erroring.

* `fs_williams()` constructs a Williams design: a set of presentation orders
  in which every vignette appears equally often in every position **and**
  every ordered pair of neighbours occurs equally often. The second property
  is what an ordinary Latin square lacks, and it is what keeps a
  carryover effect from confounding an attribute.

* `fs_assign()` turns a design into a respondent schedule, one row per
  respondent per vignette, dealing blocks out evenly and cycling through
  Williams orders. Returns an `fs_assignment` object with a `print()` method.

* `fs_vignette_text()` fills a `{{attribute}}` template with each row's levels
  to produce the sentence shown to respondents. Per-attribute formatting
  functions allow numbers to be rendered as currency and the like without
  touching the design columns.

* `fs_export()` writes a design or schedule out as CSV, TSV, a Qualtrics
  Loop & Merge table, or an Excel workbook with one sheet per block. A UTF-8
  byte order mark is written by default so that non-ASCII text opens
  correctly in Excel on Windows.

## Bug fixes

* Text export no longer depends on the session locale. The previous approach
  went through `utils::write.table(fileEncoding = "UTF-8")`, which converts
  strings to the native encoding first: in a C locale, or on a Windows
  session whose code page cannot represent the text, that emitted
  `<U+XXXX>` escapes or silently dropped fields with a conversion warning.
  Rows are now assembled as UTF-8 and written as raw bytes, so the output is
  byte-identical in every locale.

* Column names outside the native encoding no longer trigger an "unable to
  translate to native encoding" warning during export.

## Notes

* `openxlsx` is a new optional dependency, in `Suggests`, needed only for
  `format = "xlsx"`.

* Non-ASCII text in the test suite is written with `\uxxxx` escapes so the
  tests mean the same thing under any locale. The suite passes identically
  under `C` and `en_US.UTF-8`.


# FactorialSurvey 0.1.0

First release with a stable public interface. Everything below is relative to
the unreleased development code.

## Bug fixes

* `fs_betareg()` reported a broken pseudo R-squared. It read a
  `loglik.null` component that `betareg` objects do not have, so the value was
  `numeric(0)` and nothing was printed -- silently, with no error. The null
  log-likelihood now comes from an intercept-only model that the function fits
  for the purpose.

* The reported pseudo R-squared is no longer McFadden's. McFadden's
  \eqn{1 - \ell / \ell_0} assumes negative log-likelihoods, which holds for
  discrete outcomes but not for a continuous density like the beta. The
  measure of Cox and Snell is reported instead, alongside the squared
  correlation that `betareg` itself reports, and a likelihood-ratio test
  against the intercept-only model.

* `fs_defficient()` called `set.seed()` and left the caller's random number
  stream altered. The previous state of `.Random.seed` is now restored when
  the function returns, as CRAN policy requires. The same applies to the new
  simulation-based interval in `fs_mwtp()`.

* A stray duplicate of `fs_betareg()` under a second file name defined the
  function twice. It has been removed.

* `tests/testthat/test-fs_defficient.R` contained an old copy of the function
  source rather than any tests, so running the suite silently redefined
  `fs_defficient()`. It has been replaced with real tests.

## Renamed

* `set_lavels()` is now `set_labels()`. The old name was a typo. Because the
  package has not been released, no deprecated alias is provided.

## New features

* `fs_defficient()` gains `model`, for making a design efficient for
  interactions as well as main effects; `restrictions`, for excluding
  combinations that would not make sense to a respondent; and
  `max_candidates`, which stops an accidentally enormous factorial from
  exhausting memory. It returns an object of class `fs_design` with a `print()`
  method and the D-efficiency attached.

* `fs_design_eval()` reports level balance, level balance by block, and the
  correlation matrix of the attributes, with a note when correlations are
  large enough to make effects hard to separate.

* `fs_betareg()` gains a `scale` argument, so rating scales other than 0--10
  are supported, including 1--7 Likert items and 0--100 sliders. It returns an
  object of class `fs_betareg` with `print()`, `summary()`, `coef()`,
  `vcov()`, `logLik()`, `nobs()` and `fitted()` methods, and no longer prints
  to the console as a side effect of fitting.

* `fs_mwtp()` computes willingness to pay for every attribute at once when
  `variable` is left unspecified, adds Krinsky-Robb and Fieller intervals
  alongside the delta method, gains a `level` argument, and accepts a plain
  `betareg` fit as well as an `fs_betareg` object. It returns an object of
  class `fs_mwtp` with `print()` and `as.data.frame()` methods.

* `set_labels()` gains `levels_list`, for level codes that do not start at
  one, and `strict`, controlling whether values outside the supplied levels
  are an error or a warning. Factor and character columns are handled as well
  as numeric codes.

## Other changes

* The `margins` and `msm` packages moved from `Imports` to `Suggests`.
  `margins` is used conditionally;
  `msm::deltamethod` was replaced by a direct calculation of the gradient,
  which removes the dependency altogether.

* Neither `fs_defficient()` nor any other function writes files. Pass the
  design to `utils::write.csv()` yourself if you want it on disk.

* Package documentation, a README, and a test suite covering all exported
  functions were added.
