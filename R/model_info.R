## Internal helpers shared by predict(), fs_mwtp(), fs_ewtp(), tidy() and the
## random-intercept code. Nothing here is exported.

#' Collect what the post-estimation functions need from a fitted model
#'
#' @param object An `fs_betareg` or `fs_logit` fit, or a plain logit-link
#'   `glm` or `betareg` model.
#' @return A list with components `kind` (`"betareg"`, `"glm"` or
#'   `"glmmTMB"`), `response` (`"rating"` or `"binary"`), `beta` (mean
#'   equation coefficients), `vcov` (their covariance matrix as used for
#'   inference), `sigma` (standard deviation of the random intercept, `0`
#'   without one), `vcov_full` (covariance of `c(beta, log_sd)` for random
#'   intercept models, otherwise `NULL`), `terms`, `xlevels`, `contrasts`,
#'   `frame` (the model frame), `price` (the stored price variable or `NULL`),
#'   `scale`, `transform` and `n_obs`.
#' @noRd
model_info <- function(object) {
  is_fs <- inherits(object, c("fs_betareg", "fs_logit"))
  mod <- if (is_fs) object$model else object

  sigma <- 0
  vcov_full <- NULL

  if (inherits(mod, c("glmmTMB", "merMod"))) {
    if (!is_fs) {
      stop("Random-intercept models must be fitted with fs_betareg() or ",
           "fs_logit() and their `random` argument.", call. = FALSE)
    }
    if (inherits(mod, "glmmTMB")) {
      response <- "rating"
      tt <- stats::delete.response(stats::terms(mod, component = "cond",
                                                fixed.only = TRUE))
      frame <- mod$frame
      contr <- attr(glmmTMB::getME(mod, "X"), "contrasts")
    } else {
      response <- "binary"
      tt <- stats::delete.response(stats::terms(mod, fixed.only = TRUE))
      frame <- stats::model.frame(mod)
      contr <- attr(lme4::getME(mod, "X"), "contrasts")
    }
    beta <- object$fixef
    vc <- object$vcov
    xlevels <- stats::.getXlevels(tt, frame)
    sigma <- object$random$sd
    vcov_full <- object$vcov_full
  } else if (inherits(mod, "betareg")) {
    if (!identical(mod$link$mean$name, "logit")) {
      stop("This function requires a logit link; the model uses '",
           mod$link$mean$name, "'.", call. = FALSE)
    }
    response <- "rating"
    beta <- stats::coef(mod, model = "mean")
    vc <- if (is_fs) object$vcov else stats::vcov(mod)
    vc <- vc[names(beta), names(beta), drop = FALSE]
    tt <- stats::delete.response(stats::terms(mod, model = "mean"))
    xlevels <- mod$levels$mean
    contr <- mod$contrasts$mean
    frame <- mod$model
  } else if (inherits(mod, "glm")) {
    fm <- stats::family(mod)
    if (!identical(fm$family, "binomial") || !identical(fm$link, "logit")) {
      stop("This function requires a binomial model with a logit link.",
           call. = FALSE)
    }
    response <- "binary"
    beta <- stats::coef(mod)
    vc <- if (is_fs) object$vcov else stats::vcov(mod)
    tt <- stats::delete.response(stats::terms(mod))
    xlevels <- mod$xlevels
    contr <- mod$contrasts
    frame <- mod$model
  } else {
    stop("`object` must be an fs_logit or fs_betareg fit, or a logit-link ",
         "glm or betareg model.", call. = FALSE)
  }

  scale <- if (is_fs && !is.null(object$scale)) object$scale else c(0, 1)
  transform <- is_fs && isTRUE(object$transform)
  list(
    kind      = if (inherits(mod, "glmmTMB")) "glmmTMB" else
                  if (inherits(mod, "merMod")) "glmer" else
                  if (inherits(mod, "betareg")) "betareg" else "glm",
    response  = response,
    beta      = beta,
    vcov      = vc,
    sigma     = sigma,
    vcov_full = vcov_full,
    terms     = tt,
    xlevels   = xlevels,
    contrasts = contr,
    frame     = frame,
    price     = if (is_fs) object$price else NULL,
    scale     = scale,
    transform = transform,
    n_obs     = if (is_fs) object$gof$nobs else NA_real_
  )
}


#' Model matrix of the mean equation for new data
#'
#' @param info A list from `model_info()`.
#' @param newdata A data frame.
#' @param fill Named list of values to set before building the matrix (used
#'   to put the price at zero for EWTP).
#' @return The model matrix, with columns ordered as `info$beta`.
#' @noRd
new_model_matrix <- function(info, newdata, fill = NULL) {
  tt <- info$terms
  nd <- newdata
  for (nm in names(fill)) {
    nd[[nm]] <- fill[[nm]]
  }
  needed <- all.vars(tt)
  absent <- setdiff(needed, names(nd))
  if (length(absent) > 0L) {
    stop("`newdata` lacks variable(s) used by the model: ",
         paste(absent, collapse = ", "), ".", call. = FALSE)
  }
  ## Character columns are matched to the levels used in estimation.
  for (v in intersect(names(info$xlevels), names(nd))) {
    if (is.character(nd[[v]]) || is.factor(nd[[v]])) {
      bad <- setdiff(unique(as.character(nd[[v]])), info$xlevels[[v]])
      if (length(bad) > 0L) {
        stop("`newdata` has level(s) of '", v, "' not seen in estimation: ",
             paste(bad, collapse = ", "), ".", call. = FALSE)
      }
    }
  }
  mf <- stats::model.frame(tt, nd, xlev = info$xlevels,
                           na.action = stats::na.pass)
  X <- stats::model.matrix(tt, mf, contrasts.arg = info$contrasts)
  if (anyNA(X)) {
    stop("`newdata` contains missing values in the model variables.",
         call. = FALSE)
  }
  absent_coef <- setdiff(names(info$beta), colnames(X))
  if (length(absent_coef) > 0L) {
    stop("The coefficients implied by `newdata` do not match those of the ",
         "model.", call. = FALSE)
  }
  X[, names(info$beta), drop = FALSE]
}


#' Resolve the price variable from an argument or from the fitted model
#' @noRd
resolve_price <- function(price, info) {
  if (is.null(price)) {
    price <- info$price
  }
  if (is.null(price)) {
    stop("`price` must be the name of the price variable, given here or ",
         "when fitting the model (for example ",
         "`fs_betareg(..., price = \"price\")`).", call. = FALSE)
  }
  if (!is.character(price) || length(price) != 1L || is.na(price)) {
    stop("`price` must be the name of a single variable.", call. = FALSE)
  }
  price
}


#' Gauss-Hermite rule for expectations over a standard normal variable
#'
#' Returns nodes `z` and weights `w` with `sum(w * f(z))` approximating
#' `E[f(Z)]` for `Z ~ N(0, 1)`. Built with the Golub-Welsch algorithm, so no
#' extra package is needed.
#' @param n Number of nodes.
#' @noRd
gauss_hermite <- function(n = 40L) {
  if (n == 1L) {
    return(list(z = 0, w = 1))
  }
  off <- sqrt(seq_len(n - 1L) / 2)
  J <- matrix(0, n, n)
  J[cbind(seq_len(n - 1L), seq_len(n - 1L) + 1L)] <- off
  J[cbind(seq_len(n - 1L) + 1L, seq_len(n - 1L))] <- off
  e <- eigen(J, symmetric = TRUE)
  x <- e$values
  w <- e$vectors[1L, ]^2
  o <- order(x)
  list(z = sqrt(2) * x[o], w = w[o] / sum(w))
}

gh_rule <- local({
  rule <- NULL
  function() {
    if (is.null(rule)) rule <<- gauss_hermite(40L)
    rule
  }
})


#' Mean of a logistic response averaged over a normal random intercept
#'
#' @param eta Linear predictor(s).
#' @param sigma Standard deviation of the random intercept.
#' @return A list with `mean` (the population-averaged probability),
#'   `d_eta` (its derivative with respect to `eta`) and `d_logsd` (its
#'   derivative with respect to the log standard deviation).
#' @noRd
marginal_logistic <- function(eta, sigma) {
  if (sigma <= 0) {
    p <- stats::plogis(eta)
    return(list(mean = p, d_eta = p * (1 - p), d_logsd = rep(0, length(eta))))
  }
  gh <- gh_rule()
  shift <- outer(eta, sigma * gh$z, "+")
  p <- stats::plogis(shift)
  dp <- p * (1 - p)
  list(
    mean    = drop(p %*% gh$w),
    d_eta   = drop(dp %*% gh$w),
    d_logsd = drop(dp %*% (gh$w * sigma * gh$z))
  )
}


#' Map a mean on the unit interval back to the rating scale
#'
#' Inverts the Smithson-Verkuilen transformation applied by fs_betareg().
#' @noRd
unit_to_rating <- function(mu, info) {
  if (!isTRUE(info$transform)) {
    return(mu)
  }
  n <- info$n_obs
  width <- info$scale[2L] - info$scale[1L]
  info$scale[1L] + width * (mu * n - 0.5) / (n - 1)
}

#' Derivative of unit_to_rating() with respect to the unit-interval mean
#' @noRd
unit_to_rating_slope <- function(info) {
  if (!isTRUE(info$transform)) {
    return(1)
  }
  n <- info$n_obs
  (info$scale[2L] - info$scale[1L]) * n / (n - 1)
}


#' Observed range of the price variable in the estimation data
#' @noRd
price_range <- function(info, price) {
  p <- info$frame[[price]]
  if (is.null(p) || !is.numeric(p)) {
    return(c(NA_real_, NA_real_))
  }
  range(p, na.rm = TRUE)
}


#' The value of a data-frame attribute set by FactorialSurvey functions
#'
#' Attributes are named with an `fs_` prefix so that they do not collide with
#' those of other packages.
#' @noRd
fs_attr <- function(data, which) {
  attr(data, paste0("fs_", which), exact = TRUE)
}
