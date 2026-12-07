## Respondent random intercepts for fs_betareg() and fs_logit().
## Beta regression uses glmmTMB (Laplace approximation, the only option for
## a beta mixed model). Binary logit uses lme4::glmer() with adaptive
## Gauss-Hermite quadrature, which estimates the random-intercept variance
## more accurately than the Laplace approximation when each respondent gives
## only a few yes/no answers. Both packages are suggested, not imported.

#' Name of the grouping variable for a random intercept
#' @return A single column name, or `NULL` for no random intercept.
#' @noRd
resolve_random <- function(random, data) {
  if (is.null(random) || isFALSE(random)) {
    return(NULL)
  }
  if (inherits(random, "formula")) {
    vars <- all.vars(random)
    if (length(random) != 2L || length(vars) != 1L) {
      stop("`random` must be a one-sided formula naming one variable, such ",
           "as `~ id`.", call. = FALSE)
    }
    random <- vars
  }
  if (!is.character(random) || length(random) != 1L) {
    stop("`random` must be a one-sided formula such as `~ id`, or a column ",
         "name.", call. = FALSE)
  }
  if (!random %in% names(data)) {
    stop("Random-intercept variable '", random, "' not found in `data`.",
         call. = FALSE)
  }
  if (anyNA(data[[random]])) {
    stop("The random-intercept variable contains missing values.",
         call. = FALSE)
  }
  if (length(unique(data[[random]])) < 5L) {
    stop("A random intercept needs more than a handful of respondents; '",
         random, "' has ", length(unique(data[[random]])), " values.",
         call. = FALSE)
  }
  random
}

#' Add `(1 | var)` to the right-hand side of a formula
#' @noRd
add_random_term <- function(formula, var) {
  rhs <- formula[[3L]]
  term <- call("(", call("|", 1, as.name(var)))
  out <- formula
  out[[3L]] <- call("+", rhs, term)
  environment(out) <- environment(formula)
  out
}

#' Does a formula use the `y ~ x | z` precision notation of betareg?
#' @noRd
has_precision_part <- function(formula) {
  rhs <- formula[[3L]]
  is.call(rhs) && identical(rhs[[1L]], as.name("|"))
}

#' Require a suggested package
#' @noRd
need_package <- function(pkg, why) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Package '", pkg, "' is required ", why, ". Install it with ",
         "install.packages('", pkg, "').", call. = FALSE)
  }
}


#' Beta regression with a respondent random intercept (glmmTMB)
#' @noRd
fit_beta_random <- function(formula, work, var, ...) {
  need_package("glmmTMB", "for a beta regression with `random`")
  if (has_precision_part(formula)) {
    stop("A model for the precision parameter (`y ~ x | z`) cannot be ",
         "combined with `random` in this version.", call. = FALSE)
  }
  f <- add_random_term(formula, var)
  model <- tryCatch(
    muffle_warnings(
      glmmTMB::glmmTMB(f, data = work,
                       family = glmmTMB::beta_family(link = "logit"), ...),
      "NA/NaN function evaluation"),
    error = function(e) {
      stop("The beta regression with a random intercept failed: ",
           conditionMessage(e), call. = FALSE)
    }
  )
  conv <- model$fit$convergence
  if (!identical(conv, 0L) && !identical(conv, 0)) {
    warning("The random-intercept model did not converge.", call. = FALSE)
  }
  beta <- glmmTMB::fixef(model)$cond
  full <- stats::vcov(model, full = TRUE)
  nm <- colnames(full)
  p <- length(beta)
  theta_idx <- grep("^theta", nm)
  if (length(theta_idx) != 1L) {
    stop("Unexpected random-effect structure in the fitted model.",
         call. = FALSE)
  }
  keep <- c(seq_len(p), theta_idx)
  vf <- full[keep, keep, drop = FALSE]
  dimnames(vf) <- list(c(names(beta), ".log_sd"), c(names(beta), ".log_sd"))
  sd <- exp(unname(model$fit$par[names(model$fit$par) == "theta"][1L]))
  list(
    model     = model,
    vcov      = vf[names(beta), names(beta), drop = FALSE],
    vcov_full = if (all(is.finite(vf))) vf else NULL,
    random    = list(name = var, sd = sd,
                     n_groups = length(unique(work[[var]])),
                     phi = unname(stats::sigma(model)),
                     method = "Laplace approximation (glmmTMB)")
  )
}


#' Logit model with a respondent random intercept (lme4, adaptive quadrature)
#' @noRd
fit_logit_random <- function(formula, data, var, nAGQ = 20L, ...) {
  need_package("lme4", "for a logit model with `random`")
  f <- add_random_term(formula, var)
  model <- tryCatch(
    muffle_warnings(
      lme4::glmer(f, data = data, family = stats::binomial(link = "logit"),
                  nAGQ = nAGQ, ...),
      c("very large eigenvalue", "Rescale variables",
        "Model failed to converge with max|grad|")),
    error = function(e) {
      stop("The logit model with a random intercept failed: ",
           conditionMessage(e), call. = FALSE)
    }
  )
  ## lme4's check of the absolute gradient is easily tripped when a price is
  ## measured in hundreds; the scaled gradient recommended in
  ## ?lme4::convergence is checked instead.
  derivs <- model@optinfo$derivs
  if (!is.null(derivs$Hessian) && !is.null(derivs$gradient)) {
    rel <- tryCatch(solve(derivs$Hessian, derivs$gradient),
                    error = function(e) NA_real_)
    if (anyNA(rel) || max(abs(rel)) > 0.001) {
      warning("The logit model with a random intercept may not have ",
              "converged (largest scaled gradient ",
              fmt(max(abs(rel)), 3), ").", call. = FALSE)
    }
  }
  beta <- lme4::fixef(model)
  sd <- unname(lme4::getME(model, "theta"))
  vf <- NULL
  if (requireNamespace("numDeriv", quietly = TRUE) && sd > 1e-6) {
    devfun <- suppressWarnings(
      lme4::glmer(f, data = data, family = stats::binomial(link = "logit"),
                  nAGQ = nAGQ, devFunOnly = TRUE, ...)
    )
    par <- c(log(sd), beta)
    dev_log <- function(q) devfun(c(exp(q[1L]), q[-1L]))
    H <- tryCatch(numDeriv::hessian(dev_log, par), error = function(e) NULL)
    if (!is.null(H)) {
      inv <- tryCatch(2 * solve(H), error = function(e) NULL)
      if (!is.null(inv) && all(is.finite(inv)) && all(diag(inv) > 0)) {
        ord <- c(seq_along(beta) + 1L, 1L)
        vf <- inv[ord, ord, drop = FALSE]
        dimnames(vf) <- list(c(names(beta), ".log_sd"),
                             c(names(beta), ".log_sd"))
      }
    }
  }
  vc <- if (!is.null(vf)) {
    vf[names(beta), names(beta), drop = FALSE]
  } else {
    as.matrix(stats::vcov(model))
  }
  dimnames(vc) <- list(names(beta), names(beta))
  list(
    model     = model,
    vcov      = vc,
    vcov_full = vf,
    random    = list(name = var, sd = sd,
                     n_groups = length(unique(data[[var]])),
                     phi = NA_real_,
                     method = paste0("adaptive Gauss-Hermite quadrature, ",
                                     nAGQ, " points (lme4)"))
  )
}


#' Fit measures for a random-intercept model
#' @noRd
random_gof <- function(model) {
  ll <- stats::logLik(model)
  list(
    logLik              = as.numeric(ll),
    logLik_null         = NA_real_,
    AIC                 = stats::AIC(model),
    BIC                 = stats::BIC(model),
    lr_stat             = NA_real_,
    lr_df               = NA_integer_,
    lr_p_value          = NA_real_,
    pseudo_r2_cox_snell = NA_real_,
    pseudo_r2_betareg   = NA_real_,
    pseudo_r2_mcfadden  = NA_real_,
    percent_correct     = NA_real_,
    nobs                = stats::nobs(model)
  )
}


#' Average marginal effects, averaged over the random intercept
#'
#' For each variable in the mean equation: the average derivative of the
#' population-averaged mean for a numeric variable (including 0/1 dummies,
#' as in the margins package), and the average change from the reference
#' level for a factor, character or logical variable.
#' Standard errors use the delta method with a numerical Jacobian, including
#' the uncertainty of the random-intercept standard deviation.
#'
#' @param info From model_info().
#' @param data The estimation data.
#' @param slope Factor to multiply effects by (to express them on the rating
#'   scale).
#' @return A data frame with columns `factor`, `AME`, `SE`, `z`, `p`,
#'   `lower`, `upper`.
#' @noRd
ame_random <- function(info, data, slope = 1, level = 0.95) {
  vars <- all.vars(info$terms)
  base <- data[, vars, drop = FALSE]
  theta0 <- c(info$beta, .log_sd = log(max(info$sigma, 1e-8)))
  V <- if (!is.null(info$vcov_full)) {
    info$vcov_full
  } else {
    v <- matrix(0, length(theta0), length(theta0),
                dimnames = list(names(theta0), names(theta0)))
    v[names(info$beta), names(info$beta)] <- info$vcov
    v
  }
  avg_mean <- function(theta, nd) {
    X <- new_model_matrix(info, nd)
    eta <- drop(X %*% theta[names(info$beta)])
    mean(marginal_logistic(eta, exp(theta[".log_sd"]))$mean)
  }

  effects <- list()
  for (v in vars) {
    x <- base[[v]]
    if (is.numeric(x)) {
      effects[[v]] <- local({
        v_ <- v; x_ <- x; h <- 1e-4 * max(1, stats::sd(x))
        function(theta) {
          up <- base; up[[v_]] <- x_ + h
          dn <- base; dn[[v_]] <- x_ - h
          (avg_mean(theta, up) - avg_mean(theta, dn)) / (2 * h)
        }
      })
    } else {
      lv <- if (!is.null(info$xlevels[[v]])) info$xlevels[[v]] else
        sort(unique(x))
      if (is.logical(x)) lv <- c(FALSE, TRUE)
      ref <- lv[1L]
      for (l in lv[-1L]) {
        label <- if (is.logical(x)) paste0(v, "TRUE") else paste0(v, l)
        effects[[label]] <- local({
          l_ <- l; ref_ <- ref; v_ <- v; x_ <- x
          function(theta) {
            a <- base; a[[v_]] <- set_level(x_, l_)
            b <- base; b[[v_]] <- set_level(x_, ref_)
            avg_mean(theta, a) - avg_mean(theta, b)
          }
        })
      }
    }
  }
  z <- stats::qnorm(1 - (1 - level) / 2)
  rows <- lapply(names(effects), function(nm) {
    f <- effects[[nm]]
    est <- f(theta0)
    grad <- vapply(seq_along(theta0), function(j) {
      step <- 1e-5 * max(1, abs(theta0[j]))
      tp <- theta0; tp[j] <- tp[j] + step
      tm <- theta0; tm[j] <- tm[j] - step
      (f(tp) - f(tm)) / (2 * step)
    }, numeric(1L))
    se <- sqrt(max(drop(t(grad) %*% V %*% grad), 0))
    data.frame(factor = nm, AME = est * slope, SE = se * slope,
               z = est / se, p = 2 * stats::pnorm(-abs(est / se)),
               lower = (est - z * se) * slope, upper = (est + z * se) * slope,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' Set every element of a column to one level, keeping the column type
#' @noRd
set_level <- function(x, level) {
  if (is.factor(x)) {
    factor(rep(as.character(level), length(x)), levels = levels(x))
  } else if (is.logical(x)) {
    rep(as.logical(level), length(x))
  } else if (is.numeric(x)) {
    rep(as.numeric(level), length(x))
  } else {
    rep(as.character(level), length(x))
  }
}


#' Evaluate an expression, muffling warnings that match given patterns
#'
#' Used for optimiser messages that are harmless here: nlminb's
#' "NA/NaN function evaluation" during glmmTMB's search; lme4's suggestion
#' to rescale variables, which a price measured in hundreds triggers even
#' though the model is well identified; and lme4's absolute-gradient check,
#' which fit_logit_random() replaces with the scaled gradient. All other
#' warnings pass through.
#' @noRd
muffle_warnings <- function(expr, patterns) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      msg <- conditionMessage(w)
      if (any(vapply(patterns, grepl, logical(1L), x = msg, fixed = TRUE))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}
