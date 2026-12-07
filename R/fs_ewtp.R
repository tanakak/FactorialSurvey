#' @title Expected willingness to pay for a policy scenario
#'
#' @description
#' Computes the expected willingness to pay (EWTP) for one or more policy
#' scenarios -- complete bundles of attribute levels -- from a model with a
#' logit link and a cost attribute. Where [fs_mwtp()] values a change in a
#' single attribute, `fs_ewtp()` values a whole scenario.
#'
#' @param object A fitted model with a logit link: an `fs_logit` object from
#'   [fs_logit()], an `fs_betareg` object from [fs_betareg()], or a plain
#'   binomial-logit [stats::glm()] or logit-link [betareg::betareg()] fit.
#'   The covariance matrix returned by `vcov(object)` is used, so a model
#'   fitted with `cluster` gives cluster-robust intervals.
#' @param newdata A data frame with one row per scenario, giving the level of
#'   every attribute (and any respondent covariate) in the model. The price
#'   column, if present, is ignored: EWTP is the payment the scenario is
#'   worth, not the response at a given price. Row names, when set, are used
#'   to label the scenarios.
#' @param price The name of the price (cost) variable. It must enter the model
#'   as a single numeric term with a negative coefficient. May be omitted when
#'   it was given to [fs_betareg()] or [fs_logit()].
#' @param method How the confidence interval is obtained: `"delta"` (the
#'   default) or `"krinsky-robb"` (simulation from the estimated sampling
#'   distribution of the coefficients).
#' @param average A logical value. If `TRUE`, the EWTP is averaged over the
#'   rows of `newdata` and a single estimate is returned (one per group with
#'   `by`). Use it with one row per respondent to obtain a sample mean of
#'   individual EWTP.
#' @param level The confidence level of the interval.
#' @param n_sim The number of draws used by `method = "krinsky-robb"`.
#' @param seed A single number making the Krinsky-Robb draws reproducible, or
#'   `NULL`. The caller's random number state is restored on exit.
#' @param upper The upper limit of the willingness-to-pay distribution. `Inf`
#'   (the default) gives the mean of the distribution truncated at zero, as in
#'   Hanemann (1989). A number truncates it from above as well, and `"max"`
#'   uses the highest price in the estimation data. See Details.
#' @param by The name of a respondent characteristic in the model, such as
#'   `"gender"`, to compute EWTP separately for each of its groups; or a named
#'   list giving values of a numeric characteristic, such as
#'   `list(age = c(30, 50))`. The column of that name in `newdata`, if any,
#'   is overwritten. Differences from the first group are reported.
#' @param re For models fitted with `random`: `"marginal"` (the default)
#'   averages the EWTP over the random intercept, giving the mean for the
#'   population of respondents; `"conditional"` gives it for a respondent
#'   whose random intercept is zero. Ignored for other models.
#'
#' @return An object of class `fs_ewtp`, a list with components:
#'   \describe{
#'     \item{`estimates`}{A data frame with one row per scenario (or a single
#'       row when `average = TRUE`) and columns `scenario`, `group` (with
#'       `by`), `index` (the utility index \eqn{x'\beta} at zero cost),
#'       `ewtp`, `std_error`, `conf_low`, `conf_high`, `share_below` and
#'       `share_within`: the shares of the untruncated EWTP that come from
#'       prices below the lowest price in the estimation data and from prices
#'       between the lowest and the highest. The remainder comes from prices
#'       above the highest.}
#'     \item{`differences`}{With `by`, a data frame of differences in EWTP
#'       between each group and the first, with standard errors, confidence
#'       limits and p-values; otherwise `NULL`.}
#'     \item{`price`}{The name of the price variable.}
#'     \item{`method`}{The interval method used.}
#'     \item{`level`}{The confidence level.}
#'     \item{`upper`}{The upper limit of integration.}
#'     \item{`price_range`}{The lowest and highest price in the estimation
#'       data.}
#'     \item{`random`}{`"marginal"` when the EWTP was averaged over a random
#'       intercept, otherwise `NULL`.}
#'     \item{`draws`}{The simulated EWTP values, for
#'       `method = "krinsky-robb"`; otherwise `NULL`.}
#'     \item{`n_invalid`}{The number of Krinsky-Robb draws discarded because
#'       the simulated price coefficient was not negative.}
#'   }
#'
#' @details
#' Write the model's linear predictor for a scenario \eqn{x} offered at cost
#' \eqn{R} as \eqn{x'\beta - \gamma R}, where \eqn{\gamma > 0} is minus the
#' price coefficient. With a logit link the probability of support (for
#' [fs_logit()]) or the expected rating on the unit interval (for
#' [fs_betareg()]) is \eqn{\Lambda(x'\beta - \gamma R)}. Treating this, as in
#' the utility-difference model of Hanemann (1984), as the probability that
#' willingness to pay exceeds \eqn{R}, and willingness to pay as
#' non-negative, the expected willingness to pay is
#' \deqn{E(\mathrm{WTP}) = \int_0^\infty \Lambda(x'\beta - \gamma R)\, dR =
#'   \frac{1}{\gamma} \ln\{1 + \exp(x'\beta)\},}
#' the mean of the distribution truncated at zero (Hanemann 1989). Tanaka
#' (2025) and Tanaka et al. (2027, Eq. 6) apply it to complete policy
#' scenarios in factorial surveys, including ratings analysed by beta
#' regression. It is expressed in the units of the price variable.
#'
#' The intercept and every attribute enter \eqn{x'\beta}, so EWTP depends on
#' the full scenario, not only on differences between scenarios, and it is
#' not additive: the EWTP of a bundle is not the sum of marginal WTPs. For a
#' beta regression the interpretation rests on reading the mean rating, after
#' mapping the scale to the unit interval, as a propensity to support the
#' scenario.
#'
#' The delta-method standard error uses the gradient
#' \eqn{\partial E / \partial \beta = \Lambda(x'\beta)\, x / \gamma} and
#' \eqn{\partial E / \partial \beta_{price} = E / \gamma}. Because EWTP is a
#' non-linear function with \eqn{\gamma} in the denominator, the
#' Krinsky-Robb interval is preferable when the price coefficient is
#' imprecise.
#'
#' @section Prices beyond those shown:
#' The integral runs over all prices from zero upwards, but respondents only
#' saw prices within the range of the design. Much of the EWTP can come from
#' prices below or above that range, where the logistic curve is an
#' extrapolation; `share_below` and `share_within` show how the EWTP divides
#' between the three regions. Truncating the integral at
#' `upper`,
#' \deqn{E_U(\mathrm{WTP}) = \int_0^U \Lambda(x'\beta - \gamma R)\, dR =
#'   \frac{1}{\gamma} \left[\ln\{1 + \exp(x'\beta)\} -
#'   \ln\{1 + \exp(x'\beta - \gamma U)\}\right],}
#' removes the part above `U`. Which figure to report is a substantive
#' choice; reporting both, with the shares, shows how much the result depends
#' on extrapolation.
#'
#' @section Random intercepts:
#' For a model fitted with `random`, each respondent has their own utility
#' index, shifted by a normally distributed random intercept. With
#' `re = "marginal"` the EWTP is averaged over that distribution by
#' Gauss-Hermite quadrature. Because the EWTP is a convex function of the
#' index, this average exceeds the EWTP of a respondent at the centre of the
#' distribution. Intervals include the uncertainty of the random-intercept
#' standard deviation.
#'
#' @references
#' Hanemann, W. M. (1984). Welfare evaluations in contingent valuation
#' experiments with discrete responses. *American Journal of Agricultural
#' Economics*, 66(3), 332--341. \doi{10.2307/1240800}
#'
#' Hanemann, W. M. (1989). Welfare evaluations in contingent valuation
#' experiments with discrete response data: Reply. *American Journal of
#' Agricultural Economics*, 71(4), 1057--1061. \doi{10.2307/1242685}
#'
#' Tanaka, K. (2025). A unified framework for estimating willingness to pay
#' using factorial survey experiments. SSRN Working Paper.
#' \doi{10.2139/ssrn.5238343}
#'
#' Tanaka, K., Dill, J., McNeil, N., Geller, R. and Kondo, N. (2027). What are
#' safer streets worth? Bridging resident preferences and policy design in
#' traffic calming. *Transportation Research Part A*, 215, 105293.
#' \doi{10.1016/j.tra.2026.105293}
#'
#' @seealso [fs_mwtp()] for the willingness to pay for a single attribute.
#'
#' @export
#' @examples
#' set.seed(42)
#' n_resp <- 80
#' d <- data.frame(
#'   id      = rep(seq_len(n_resp), each = 4),
#'   quality = sample(0:1, 4 * n_resp, replace = TRUE),
#'   speed   = sample(0:1, 4 * n_resp, replace = TRUE),
#'   cost    = sample(c(500, 1000, 2000), 4 * n_resp, replace = TRUE)
#' )
#' d$support <- rbinom(nrow(d), 1, plogis(0.5 + 0.8 * d$quality +
#'                                          0.4 * d$speed - 0.001 * d$cost))
#' fit <- fs_logit(support ~ quality + speed + cost, data = d,
#'                 cluster = ~ id, compute_me = FALSE)
#'
#' scenarios <- data.frame(quality = c(0, 1, 1), speed = c(0, 0, 1),
#'                         row.names = c("status quo", "quality", "both"))
#' fs_ewtp(fit, scenarios, price = "cost")
#'
#' # Only the part of the distribution within the prices shown
#' fs_ewtp(fit, scenarios, price = "cost", upper = "max")
fs_ewtp <- function(object,
                    newdata,
                    price = NULL,
                    method = c("delta", "krinsky-robb"),
                    average = FALSE,
                    level = 0.95,
                    n_sim = 5000,
                    seed = NULL,
                    upper = Inf,
                    by = NULL,
                    re = c("marginal", "conditional")) {
  method <- match.arg(method)
  re <- match.arg(re)
  if (missing(newdata) || !is.data.frame(newdata) || nrow(newdata) == 0L) {
    stop("`newdata` must be a data frame with one row per scenario.",
         call. = FALSE)
  }
  check_flag(average)
  if (!is.numeric(level) || length(level) != 1L || level <= 0 || level >= 1) {
    stop("`level` must be a single number strictly between 0 and 1.",
         call. = FALSE)
  }
  check_count(n_sim)

  info <- model_info(object)
  price <- resolve_price(price, info)
  if (!price %in% attr(info$terms, "term.labels")) {
    stop("Price variable '", price, "' is not a term of the model.",
         call. = FALSE)
  }
  newdata <- plain_data_frame(newdata)
  labels <- scenario_labels(newdata)

  ## ---- Groups ---------------------------------------------------------------
  groups <- NULL
  if (!is.null(by)) {
    spec <- resolve_by(by, info)
    groups <- spec$labels
    nd <- do.call(rbind, lapply(seq_along(spec$values), function(i) {
      part <- newdata
      part[[spec$var]] <- rep(spec$values[[i]], nrow(newdata))
      part
    }))
    group_of <- rep(groups, each = nrow(newdata))
    label_of <- rep(labels, times = length(groups))
  } else {
    nd <- newdata
    group_of <- rep(NA_character_, nrow(newdata))
    label_of <- labels
  }

  X <- new_model_matrix(info, nd, fill = stats::setNames(list(0), price))
  if (!price %in% colnames(X)) {
    stop("Price variable '", price, "' must enter the model as a single ",
         "numeric term.", call. = FALSE)
  }
  beta <- info$beta
  gamma <- -unname(beta[price])
  if (!(gamma > 0)) {
    stop("The price coefficient must be negative for EWTP to be defined; ",
         "it is ", fmt(-gamma), ".", call. = FALSE)
  }

  pr <- price_range(info, price)
  upper <- resolve_upper(upper, pr)
  sigma <- if (re == "marginal") info$sigma else 0
  use_sd <- sigma > 0 && !is.null(info$vcov_full)

  index <- drop(X %*% beta)
  core <- ewtp_core(index, gamma, upper, sigma)
  ewtp <- core$value
  e_min <- ewtp_core(index, gamma, pr[1L], sigma, derivatives = FALSE)$value
  e_max <- ewtp_core(index, gamma, pr[2L], sigma, derivatives = FALSE)$value
  e_inf <- ewtp_core(index, gamma, Inf, sigma, derivatives = FALSE)$value
  share <- (e_max - e_min) / e_inf
  share_below <- e_min / e_inf

  ## Gradient with respect to (beta[, log sd]); rows: scenarios.
  par_names <- c(names(beta), if (use_sd) ".log_sd")
  grad <- matrix(0, nrow = nrow(X), ncol = length(par_names),
                 dimnames = list(NULL, par_names))
  grad[, names(beta)] <- core$d_index * X
  grad[, price] <- -core$d_gamma
  if (use_sd) grad[, ".log_sd"] <- core$d_logsd
  V <- if (use_sd) info$vcov_full[par_names, par_names, drop = FALSE] else
    info$vcov

  ## ---- Averaging ------------------------------------------------------------
  keys <- if (average) {
    if (is.null(groups)) rep("all", nrow(X)) else group_of
  } else {
    seq_len(nrow(X))
  }
  keys <- factor(keys, levels = unique(keys))
  avg <- function(v) as.numeric(tapply(v, keys, mean))
  if (average) {
    ewtp <- avg(ewtp)
    index <- avg(index)
    share <- (avg(e_max) - avg(e_min)) / avg(e_inf)
    share_below <- avg(e_min) / avg(e_inf)
    grad <- apply(grad, 2L, avg)
    grad <- matrix(grad, ncol = length(par_names),
                   dimnames = list(NULL, par_names))
    label_of <- rep(paste0("mean of ", nrow(newdata), " rows"),
                    nlevels(keys))
    group_of <- if (is.null(groups)) NA_character_ else groups
  }
  std_error <- sqrt(pmax(rowSums((grad %*% V) * grad), 0))

  alpha <- 1 - level
  z <- stats::qnorm(1 - alpha / 2)
  draws <- NULL
  n_invalid <- 0L

  if (method == "delta") {
    lo <- ewtp - z * std_error
    hi <- ewtp + z * std_error
  } else {
    check_seed(seed)
    if (!is.null(seed)) {
      old_rng <- rng_state()
      on.exit(restore_rng(old_rng), add = TRUE)
      set.seed(seed)
    }
    centre <- c(beta, if (use_sd) c(.log_sd = log(sigma)))
    b <- rmvnorm_chol(n_sim, centre, V)
    g <- -b[, price]
    valid <- g > 0
    n_invalid <- sum(!valid)
    if (n_invalid / n_sim > 0.01) {
      warning(n_invalid, " of ", n_sim, " draws had a non-negative price ",
              "coefficient and were discarded; the price coefficient is ",
              "imprecise and the interval should be read with caution.",
              call. = FALSE)
    }
    idx <- tcrossprod(X, b[, names(beta), drop = FALSE])
    sim <- vapply(seq_len(n_sim), function(r) {
      if (!valid[r]) return(rep(NA_real_, nrow(X)))
      s_r <- if (use_sd) exp(b[r, ".log_sd"]) else sigma
      ewtp_core(idx[, r], g[r], upper, s_r, derivatives = FALSE)$value
    }, numeric(nrow(X)))
    sim <- matrix(sim, nrow = nrow(X))
    if (average) {
      sim <- apply(sim, 2L, function(col) as.numeric(tapply(col, keys, mean)))
      sim <- matrix(sim, nrow = nlevels(keys))
    }
    draws <- t(sim)
    colnames(draws) <- if (is.null(groups)) label_of else
      paste(label_of, group_of, sep = " | ")
    qs <- apply(draws, 2L, stats::quantile,
                probs = c(alpha / 2, 1 - alpha / 2), na.rm = TRUE,
                names = FALSE)
    lo <- qs[1L, ]
    hi <- qs[2L, ]
    std_error <- apply(draws, 2L, stats::sd, na.rm = TRUE)
  }

  estimates <- data.frame(scenario = label_of, stringsAsFactors = FALSE)
  if (!is.null(groups)) estimates$group <- group_of
  estimates$index <- unname(index)
  estimates$ewtp <- unname(ewtp)
  estimates$std_error <- unname(std_error)
  estimates$conf_low <- unname(lo)
  estimates$conf_high <- unname(hi)
  estimates$share_below <- unname(share_below)
  estimates$share_within <- unname(share)

  differences <- NULL
  if (!is.null(groups)) {
    differences <- group_differences(estimates, grad, V, draws, level,
                                     key = "scenario", value = "ewtp")
  }

  out <- list(
    estimates   = estimates,
    differences = differences,
    price       = price,
    method      = method,
    level       = level,
    upper       = upper,
    price_range = pr,
    random      = if (sigma > 0) "marginal" else NULL,
    draws       = draws,
    n_invalid   = n_invalid
  )
  class(out) <- "fs_ewtp"
  out
}


#' Expected willingness to pay and its derivatives
#'
#' E = (1 / gamma) * [S(a) - S(a - gamma U)], with S(x) = log(1 + exp(x)),
#' averaged over a normal random intercept added to `a` when `sigma > 0`.
#'
#' @param index Utility index a = x'beta at zero cost.
#' @param gamma Minus the price coefficient (positive).
#' @param upper Upper limit of integration over the price (may be Inf).
#' @param sigma Standard deviation of the random intercept (0 for none).
#' @return A list with `value` and, when requested, the derivatives
#'   `d_index`, `d_gamma` and `d_logsd`.
#' @noRd
ewtp_core <- function(index, gamma, upper, sigma, derivatives = TRUE) {
  if (sigma > 0) {
    gh <- gh_rule()
    A <- outer(index, sigma * gh$z, "+")
    w <- gh$w
    zs <- sigma * gh$z
  } else {
    A <- matrix(index, ncol = 1L)
    w <- 1
    zs <- 0
  }
  if (is.finite(upper)) {
    B <- A - gamma * upper
    val <- (softplus(A) - softplus(B)) / gamma
  } else {
    B <- NULL
    val <- softplus(A) / gamma
  }
  value <- drop(val %*% w)
  if (!derivatives) {
    return(list(value = value))
  }
  lam <- stats::plogis(A)
  lam_b <- if (is.null(B)) 0 * A else stats::plogis(B)
  d_a <- (lam - lam_b) / gamma
  d_index <- drop(d_a %*% w)
  tail_term <- if (is.null(B)) 0 else drop((upper * lam_b / gamma) %*% w)
  d_gamma <- -value / gamma + tail_term
  d_logsd <- if (sigma > 0) drop((d_a * rep(zs, each = nrow(A))) %*% w) else
    rep(0, length(index))
  list(value = value, d_index = d_index, d_gamma = d_gamma,
       d_logsd = d_logsd)
}


#' Interpret the `upper` argument of fs_ewtp()
#' @noRd
resolve_upper <- function(upper, pr) {
  if (identical(upper, "max")) {
    if (!is.finite(pr[2L])) {
      stop("The price range of the estimation data is not available; give ",
           "`upper` as a number.", call. = FALSE)
    }
    return(pr[2L])
  }
  if (!is.numeric(upper) || length(upper) != 1L || is.na(upper) ||
      upper <= 0) {
    stop("`upper` must be a positive number, Inf, or \"max\".", call. = FALSE)
  }
  upper
}


#' Interpret the `by` argument of fs_mwtp() and fs_ewtp()
#'
#' @return A list with `var`, `values` (a list) and `labels`.
#' @noRd
resolve_by <- function(by, info) {
  if (is.list(by)) {
    if (length(by) != 1L || is.null(names(by)) || !nzchar(names(by))) {
      stop("`by` must be a variable name, or a named list with one element ",
           "such as `list(age = c(30, 50))`.", call. = FALSE)
    }
    var <- names(by)
    values <- as.list(by[[1L]])
  } else {
    if (!is.character(by) || length(by) != 1L) {
      stop("`by` must be the name of a respondent characteristic in the ",
           "model.", call. = FALSE)
    }
    var <- by
    values <- NULL
  }
  if (!var %in% all.vars(info$terms)) {
    stop("`by` variable '", var, "' is not in the model.", call. = FALSE)
  }
  if (is.null(values)) {
    x <- info$frame[[var]]
    if (!is.null(info$xlevels[[var]])) {
      values <- as.list(info$xlevels[[var]])
    } else if (is.logical(x)) {
      values <- list(FALSE, TRUE)
    } else if (is.numeric(x) && all(x %in% c(0, 1))) {
      values <- list(0, 1)
    } else {
      stop("'", var, "' is numeric; give the values to compare, for ",
           "example `by = list(", var, " = c(30, 50))`.", call. = FALSE)
    }
  }
  if (length(values) < 2L) {
    stop("`by` needs at least two groups to compare.", call. = FALSE)
  }
  list(var = var, values = values,
       labels = paste0(var, " = ", vapply(values, as.character, "")))
}


#' Differences between groups and the first group, with Wald tests
#'
#' @param est Estimates with columns `group` and `key`.
#' @param grad Gradient rows matching `est` (delta method).
#' @param V Covariance matrix matching the columns of `grad`.
#' @param draws Simulation draws with columns matching `est`, or `NULL`.
#' @noRd
group_differences <- function(est, grad, V, draws, level, key, value) {
  z <- stats::qnorm(1 - (1 - level) / 2)
  groups <- unique(est$group)
  ref <- groups[1L]
  rows <- list()
  for (k in unique(est[[key]])) {
    i_ref <- which(est[[key]] == k & est$group == ref)
    for (gname in groups[-1L]) {
      i <- which(est[[key]] == k & est$group == gname)
      d <- est[[value]][i] - est[[value]][i_ref]
      if (is.null(draws)) {
        gd <- grad[i, ] - grad[i_ref, ]
        se <- sqrt(max(drop(t(gd) %*% V %*% gd), 0))
        lo <- d - z * se
        hi <- d + z * se
        p <- 2 * stats::pnorm(-abs(d / se))
      } else {
        dd <- draws[, i] - draws[, i_ref]
        qs <- stats::quantile(dd, c((1 - level) / 2, 1 - (1 - level) / 2),
                              na.rm = TRUE, names = FALSE)
        se <- stats::sd(dd, na.rm = TRUE)
        lo <- qs[1L]
        hi <- qs[2L]
        p <- 2 * min(mean(dd <= 0, na.rm = TRUE), mean(dd >= 0, na.rm = TRUE))
      }
      rows[[length(rows) + 1L]] <- data.frame(
        k, comparison = paste(gname, "vs", ref), difference = d,
        std_error = se, conf_low = lo, conf_high = hi, p_value = min(p, 1),
        stringsAsFactors = FALSE)
    }
  }
  out <- do.call(rbind, rows)
  names(out)[1L] <- key
  rownames(out) <- NULL
  out
}


#' Numerically stable log(1 + exp(x))
#' @noRd
softplus <- function(x) {
  ifelse(x > 30, x, log1p(exp(pmin(x, 30))))
}

#' Labels for the rows of newdata
#' @noRd
scenario_labels <- function(newdata) {
  rn <- rownames(newdata)
  if (is.null(rn) || identical(rn, as.character(seq_len(nrow(newdata))))) {
    as.character(seq_len(nrow(newdata)))
  } else {
    rn
  }
}

#' @title Print expected willingness to pay estimates
#'
#' @param x An object of class `fs_ewtp`, from [fs_ewtp()].
#' @param digits Number of significant digits.
#' @param ... Ignored.
#'
#' @return `x`, invisibly. Called for the side effect of printing.
#' @export
#' @examples
#' set.seed(1)
#' d <- data.frame(id = rep(1:40, each = 4), q = rbinom(160, 1, 0.5),
#'                 cost = sample(c(100, 300, 500), 160, replace = TRUE))
#' d$y <- rbinom(160, 1, plogis(0.5 + d$q - 0.004 * d$cost))
#' fit <- fs_logit(y ~ q + cost, data = d, cluster = ~ id, compute_me = FALSE)
#' print(fs_ewtp(fit, data.frame(q = 0:1), price = "cost"))
print.fs_ewtp <- function(x, digits = 4, ...) {
  label <- c(delta = "delta method",
             `krinsky-robb` = "Krinsky-Robb simulation")[x$method]
  cat("Expected willingness to pay\n")
  cat("  Price variable    :", x$price, "\n")
  cat("  Interval method   :", label, "\n")
  cat("  Confidence level  :", paste0(100 * x$level, "%"), "\n")
  if (!is.null(x$upper) && is.finite(x$upper)) {
    cat("  Integrated up to  :", fmt(x$upper), "\n")
  }
  if (!is.null(x$random)) {
    cat("  Random intercept  : averaged over respondents\n")
  }
  cat("\n")

  tbl <- x$estimates
  out <- data.frame(scenario = tbl$scenario, stringsAsFactors = FALSE)
  if (!is.null(tbl$group)) out$group <- tbl$group
  out$EWTP  <- signif(tbl$ewtp, digits)
  out$SE    <- signif(tbl$std_error, digits)
  out$lower <- signif(tbl$conf_low, digits)
  out$upper <- signif(tbl$conf_high, digits)
  pct <- function(v) paste0(formatC(100 * v, format = "f", digits = 0), "%")
  if (!is.null(tbl$share_within)) {
    out$below  <- pct(tbl$share_below)
    out$within <- pct(tbl$share_within)
  }
  print(out, row.names = FALSE)
  if (!is.null(tbl$share_within) && !is.null(x$price_range) &&
      all(is.finite(x$price_range))) {
    cat("\nShares of the untruncated EWTP: `below` the lowest price shown (",
        fmt(x$price_range[1L]), "), `within` the prices shown (",
        fmt(x$price_range[1L]), " to ", fmt(x$price_range[2L]),
        "); the rest lies above.\n", sep = "")
  }
  if (!is.null(x$differences)) {
    cat("\nDifferences between groups\n")
    d <- x$differences
    d$difference <- signif(d$difference, digits)
    d$std_error <- signif(d$std_error, digits)
    d$conf_low <- signif(d$conf_low, digits)
    d$conf_high <- signif(d$conf_high, digits)
    d$p_value <- format.pval(d$p_value, digits = 3)
    print(d, row.names = FALSE)
  }
  if (x$n_invalid > 0L) {
    cat("\n", x$n_invalid, " draw(s) with a non-negative price coefficient ",
        "were discarded.\n", sep = "")
  }
  invisible(x)
}


#' @title Coerce expected willingness to pay estimates to a data frame
#'
#' @param x An object of class `fs_ewtp`, from [fs_ewtp()].
#' @param row.names Passed to [as.data.frame()]; normally left as `NULL`.
#' @param optional Passed to [as.data.frame()]; normally left as `FALSE`.
#' @param ... Ignored.
#'
#' @return A data frame with columns `scenario`, `group` (when computed with
#'   `by`), `index`, `ewtp`, `std_error`, `conf_low`, `conf_high` and
#'   `share_below` and `share_within`.
#' @export
#' @examples
#' set.seed(1)
#' d <- data.frame(id = rep(1:40, each = 4), q = rbinom(160, 1, 0.5),
#'                 cost = sample(c(100, 300, 500), 160, replace = TRUE))
#' d$y <- rbinom(160, 1, plogis(0.5 + d$q - 0.004 * d$cost))
#' fit <- fs_logit(y ~ q + cost, data = d, cluster = ~ id, compute_me = FALSE)
#' as.data.frame(fs_ewtp(fit, data.frame(q = 0:1), price = "cost"))
as.data.frame.fs_ewtp <- function(x, row.names = NULL, optional = FALSE, ...) {
  x$estimates
}
