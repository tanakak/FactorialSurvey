#' @title Predicted ratings and probabilities for vignettes
#'
#' @description
#' Predicts the mean rating (for [fs_betareg()]) or the probability of a
#' "yes" (for [fs_logit()]) for any combination of attribute levels,
#' including vignettes that were never shown and products that do not exist
#' yet. With `interval = "confidence"`, a confidence interval for the mean is
#' added.
#'
#' @param object A fit from [fs_betareg()] or [fs_logit()].
#' @param newdata A data frame giving the attribute levels (and any
#'   respondent characteristics in the model) for which to predict, one row
#'   per prediction. If `NULL` (the default), the data used for estimation.
#' @param type The scale of the prediction. `"response"` (the default) gives
#'   the mean rating on the original scale, such as 0 to 10, for
#'   [fs_betareg()], and the probability of a "yes" for [fs_logit()].
#'   `"link"` gives the linear predictor on the logit scale. For
#'   [fs_betareg()], `"unit"` gives the mean on the unit interval to which the
#'   ratings were mapped before estimation.
#' @param interval `"none"` (the default) or `"confidence"`.
#' @param level The confidence level of the interval.
#' @param re For models fitted with `random`: `"marginal"` (the default)
#'   averages over the random intercept and predicts for the population of
#'   respondents; `"conditional"` predicts for a respondent whose random
#'   intercept is zero. Ignored for other models. The linear predictor
#'   (`type = "link"`) is always conditional.
#' @param ... Ignored.
#'
#' @return With `interval = "none"`, a numeric vector with one element per
#'   row of `newdata`. With `interval = "confidence"`, a data frame with
#'   columns `fit`, `lwr` and `upr`, as from [stats::predict.lm()].
#'
#' @details
#' The interval is computed for the linear predictor with the delta method,
#' using the covariance matrix of the fit (cluster-robust when the model was
#' fitted with `cluster`), and then transformed, so it stays within the
#' bounds of the scale and is not symmetric around the prediction. For
#' population-averaged predictions from a random-intercept model the
#' interval is formed on the logit of the averaged mean and includes the
#' uncertainty of the random-intercept standard deviation.
#'
#' For [fs_betareg()] the mean on the unit interval is mapped back to the
#' rating scale by inverting the transformation applied before estimation.
#' The prediction is the expected rating, not the most likely one.
#'
#' @seealso [fs_ewtp()] for the willingness to pay for a scenario.
#'
#' @name fs_predict
#' @examples
#' fit <- fs_betareg(rating ~ main + side + info + price, data = bento,
#'                   compute_me = FALSE)
#'
#' # A chicken box with a side dish and nutrition information, at four prices
#' box <- data.frame(main = "teriyaki chicken", side = 1, info = 1,
#'                   price = c(700, 900, 1100, 1300))
#' predict(fit, box)
#' predict(fit, box, interval = "confidence")
NULL

#' @rdname fs_predict
#' @export
predict.fs_betareg <- function(object,
                               newdata = NULL,
                               type = c("response", "link", "unit"),
                               interval = c("none", "confidence"),
                               level = 0.95,
                               re = c("marginal", "conditional"),
                               ...) {
  type <- match.arg(type)
  interval <- match.arg(interval)
  re <- match.arg(re)
  fs_predict(object, newdata, type, interval, level, re)
}

#' @rdname fs_predict
#' @export
predict.fs_logit <- function(object,
                             newdata = NULL,
                             type = c("response", "link"),
                             interval = c("none", "confidence"),
                             level = 0.95,
                             re = c("marginal", "conditional"),
                             ...) {
  type <- match.arg(type)
  interval <- match.arg(interval)
  re <- match.arg(re)
  fs_predict(object, newdata, type, interval, level, re)
}


#' Shared implementation of the predict methods
#' @noRd
fs_predict <- function(object, newdata, type, interval, level, re) {
  if (!is.numeric(level) || length(level) != 1L || level <= 0 || level >= 1) {
    stop("`level` must be a single number strictly between 0 and 1.",
         call. = FALSE)
  }
  info <- model_info(object)
  if (is.null(newdata)) {
    newdata <- info$frame
  }
  if (!is.data.frame(newdata) || nrow(newdata) == 0L) {
    stop("`newdata` must be a data frame with at least one row.",
         call. = FALSE)
  }
  newdata <- plain_data_frame(newdata)
  X <- new_model_matrix(info, newdata)
  beta <- info$beta
  eta <- drop(X %*% beta)
  z <- stats::qnorm(1 - (1 - level) / 2)

  if (type == "link") {
    if (interval == "none") {
      return(unname(eta))
    }
    se <- sqrt(pmax(rowSums((X %*% info$vcov) * X), 0))
    return(data.frame(fit = unname(eta), lwr = unname(eta - z * se),
                      upr = unname(eta + z * se)))
  }

  sigma <- if (re == "marginal") info$sigma else 0
  m <- marginal_logistic(eta, sigma)
  finish <- function(v) {
    if (type == "response" && info$response == "rating") {
      unit_to_rating(v, info)
    } else {
      v
    }
  }
  if (interval == "none") {
    return(unname(finish(m$mean)))
  }

  ## Gradient of the mean with respect to (beta, log sd).
  G <- m$d_eta * X
  V <- info$vcov
  if (sigma > 0 && !is.null(info$vcov_full)) {
    G <- cbind(G, .log_sd = m$d_logsd)
    V <- info$vcov_full[colnames(G), colnames(G), drop = FALSE]
  }
  se_mean <- sqrt(pmax(rowSums((G %*% V) * G), 0))
  ## Interval on the logit of the mean, so that it respects the bounds.
  mu <- pmin(pmax(m$mean, 1e-12), 1 - 1e-12)
  se_logit <- se_mean / (mu * (1 - mu))
  lo <- stats::plogis(stats::qlogis(mu) - z * se_logit)
  hi <- stats::plogis(stats::qlogis(mu) + z * se_logit)
  data.frame(fit = unname(finish(m$mean)), lwr = unname(finish(lo)),
             upr = unname(finish(hi)))
}
