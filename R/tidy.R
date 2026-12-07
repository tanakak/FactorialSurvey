#' @title Tidy and glance methods for tables of results
#'
#' @description
#' Methods for the [generics::tidy()] and [generics::glance()] generics, which
#' the \pkg{broom} package and table makers such as \pkg{modelsummary} use.
#' They return results as plain data frames with the column names those
#' packages expect, so a fitted model or a set of willingness-to-pay
#' estimates can go straight into a regression table. Standard errors are the
#' ones the package uses for inference, which are cluster-robust when the
#' model was fitted with `cluster`.
#'
#' The methods are available once \pkg{generics} (or \pkg{broom}, which
#' loads it) is loaded, for example with `broom::tidy(fit)`.
#'
#' @param x An object of class `fs_betareg`, `fs_logit`, `fs_mwtp` or
#'   `fs_ewtp`.
#' @param conf.int A logical value. If `TRUE`, confidence limits are added for
#'   model coefficients. Willingness-to-pay estimates always include them.
#' @param conf.level The confidence level for `conf.int`.
#' @param ... Ignored.
#'
#' @return A data frame. `tidy()` gives one row per coefficient or estimate,
#'   with columns `term`, `estimate`, `std.error`, `statistic`, `p.value`
#'   and, when requested, `conf.low` and `conf.high`; for `fs_mwtp` and
#'   `fs_ewtp` objects a `group` column is added when the estimates were
#'   computed with `by`. `glance()` gives a single row of model-level
#'   statistics: `nobs`, `n_respondents`, `logLik`, `AIC`, `BIC`, a pseudo
#'   R-squared, and, where they apply, the precision `phi` and the standard
#'   deviation of the respondent random intercept `sd_respondent`.
#'
#' @name fs_tidy
#' @examples
#' fit <- fs_betareg(rating ~ main + side + info + price, data = bento,
#'                   compute_me = FALSE)
#' if (requireNamespace("generics", quietly = TRUE)) {
#'   generics::tidy(fit, conf.int = TRUE)
#'   generics::glance(fit)
#'   generics::tidy(fs_mwtp(fit, price = "price"))
#' }
NULL

#' @rdname fs_tidy
#' @exportS3Method generics::tidy
tidy.fs_betareg <- function(x, conf.int = FALSE, conf.level = 0.95, ...) {
  info <- model_info(x)
  tidy_coef(info$beta, info$vcov, conf.int, conf.level)
}

#' @rdname fs_tidy
#' @exportS3Method generics::tidy
tidy.fs_logit <- function(x, conf.int = FALSE, conf.level = 0.95, ...) {
  info <- model_info(x)
  tidy_coef(info$beta, info$vcov, conf.int, conf.level)
}

#' @rdname fs_tidy
#' @exportS3Method generics::glance
glance.fs_betareg <- function(x, ...) {
  g <- x$gof
  data.frame(
    nobs          = g$nobs,
    n_respondents = n_respondents(x),
    logLik        = g$logLik,
    AIC           = g$AIC,
    BIC           = g$BIC,
    pseudo_r2     = g$pseudo_r2_cox_snell,
    phi           = precision_phi(x),
    sd_respondent = if (is.null(x$random)) NA_real_ else x$random$sd
  )
}

#' @rdname fs_tidy
#' @exportS3Method generics::glance
glance.fs_logit <- function(x, ...) {
  g <- x$gof
  data.frame(
    nobs          = g$nobs,
    n_respondents = n_respondents(x),
    logLik        = g$logLik,
    AIC           = g$AIC,
    BIC           = g$BIC,
    pseudo_r2     = g$pseudo_r2_mcfadden,
    sd_respondent = if (is.null(x$random)) NA_real_ else x$random$sd
  )
}

#' @rdname fs_tidy
#' @exportS3Method generics::tidy
tidy.fs_mwtp <- function(x, ...) {
  e <- x$estimates
  out <- data.frame(term = e$variable, stringsAsFactors = FALSE)
  if (!is.null(e$group)) out$group <- e$group
  out$estimate  <- e$mwtp
  out$std.error <- e$std_error
  out$conf.low  <- e$conf_low
  out$conf.high <- e$conf_high
  out
}

#' @rdname fs_tidy
#' @exportS3Method generics::tidy
tidy.fs_ewtp <- function(x, ...) {
  e <- x$estimates
  out <- data.frame(term = e$scenario, stringsAsFactors = FALSE)
  if (!is.null(e$group)) out$group <- e$group
  out$estimate  <- e$ewtp
  out$std.error <- e$std_error
  out$conf.low  <- e$conf_low
  out$conf.high <- e$conf_high
  out
}


#' Coefficient table in tidy form
#' @noRd
tidy_coef <- function(beta, vc, conf.int, conf.level) {
  check_flag(conf.int, "conf.int")
  se <- sqrt(diag(vc))[names(beta)]
  out <- data.frame(
    term      = names(beta),
    estimate  = unname(beta),
    std.error = unname(se),
    statistic = unname(beta / se),
    p.value   = unname(2 * stats::pnorm(-abs(beta / se))),
    stringsAsFactors = FALSE
  )
  if (conf.int) {
    if (!is.numeric(conf.level) || length(conf.level) != 1L ||
        conf.level <= 0 || conf.level >= 1) {
      stop("`conf.level` must be a single number strictly between 0 and 1.",
           call. = FALSE)
    }
    z <- stats::qnorm(1 - (1 - conf.level) / 2)
    out$conf.low <- out$estimate - z * out$std.error
    out$conf.high <- out$estimate + z * out$std.error
  }
  out
}

#' Number of respondents behind a fit, when known
#' @noRd
n_respondents <- function(x) {
  if (!is.null(x$random)) return(x$random$n_groups)
  if (!is.null(x$cluster)) return(x$cluster$n_clusters)
  NA_integer_
}

#' Precision parameter of a beta regression with a constant precision
#' @noRd
precision_phi <- function(x) {
  if (!is.null(x$random)) {
    return(x$random$phi)
  }
  cf <- stats::coef(x$model)
  if (identical(x$model$link$precision$name, "identity") &&
      "(phi)" %in% names(cf)) {
    return(unname(cf["(phi)"]))
  }
  NA_real_
}
