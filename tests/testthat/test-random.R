test_that("Gauss-Hermite rule integrates normal moments exactly", {
  gh <- gauss_hermite(40L)
  expect_equal(sum(gh$w), 1)
  expect_equal(sum(gh$w * gh$z), 0, tolerance = 1e-12)
  expect_equal(sum(gh$w * gh$z^2), 1)
  expect_equal(sum(gh$w * gh$z^4), 3)
  ## Against numerical integration of a logistic-normal mean
  m <- marginal_logistic(c(-1, 0.5, 2), sigma = 1.3)$mean
  ref <- vapply(c(-1, 0.5, 2), function(e) {
    integrate(function(u) plogis(e + 1.3 * u) * dnorm(u), -Inf, Inf)$value
  }, numeric(1))
  expect_equal(m, ref, tolerance = 1e-8)
})

make_re_data <- function(n_resp = 200, k = 6, sd = 1.2, seed = 11) {
  set.seed(seed)
  d <- data.frame(id = rep(seq_len(n_resp), each = k),
                  q = rbinom(n_resp * k, 1, 0.5),
                  cost = sample(c(100, 200, 300, 400), n_resp * k, TRUE))
  u <- rnorm(n_resp, sd = sd)[d$id]
  eta <- 0.8 + 0.9 * d$q - 0.006 * d$cost + u
  d$y <- rbinom(nrow(d), 1, plogis(eta))
  d$rating <- round(10 * rbeta(nrow(d), plogis(eta) * 8,
                               (1 - plogis(eta)) * 8))
  d
}

test_that("fs_logit(random =) matches lme4::glmer", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("numDeriv")
  d <- make_re_data()
  fit <- fs_logit(y ~ q + cost, data = d, random = ~ id, price = "cost",
                  compute_me = FALSE)
  ref <- suppressWarnings(lme4::glmer(y ~ q + cost + (1 | id), data = d,
                                      family = binomial, nAGQ = 20))
  expect_equal(coef(fit), lme4::fixef(ref), tolerance = 1e-6)
  expect_equal(fit$random$sd, unname(lme4::getME(ref, "theta")),
               tolerance = 1e-6)
  expect_equal(unname(sqrt(diag(vcov(fit)))),
               unname(sqrt(diag(as.matrix(vcov(ref))))), tolerance = 0.02)
  expect_true(is.matrix(fit$vcov_full))
  expect_output(print(summary(fit)), "Random intercept for id")
  ## MWTP is a ratio of fixed effects
  expect_equal(fs_mwtp(fit)$estimates$mwtp,
               -lme4::fixef(ref)[["q"]] / lme4::fixef(ref)[["cost"]],
               tolerance = 1e-6)
})

test_that("population-averaged EWTP and predictions integrate over u", {
  skip_if_not_installed("lme4")
  d <- make_re_data()
  fit <- fs_logit(y ~ q + cost, data = d, random = ~ id, price = "cost",
                  compute_me = FALSE)
  b <- coef(fit)
  s <- fit$random$sd
  a <- b[["(Intercept)"]] + b[["q"]]
  g <- -b[["cost"]]
  sp <- function(x) pmax(x, 0) + log1p(exp(-abs(x)))
  ref <- integrate(function(u) sp(a + s * u) / g * dnorm(u),
                   -Inf, Inf)$value
  e <- fs_ewtp(fit, data.frame(q = 1))
  expect_equal(e$estimates$ewtp, ref, tolerance = 1e-7)
  expect_equal(e$random, "marginal")
  cond <- fs_ewtp(fit, data.frame(q = 1), re = "conditional")
  expect_equal(cond$estimates$ewtp, log1p(exp(a)) / g)
  ## Convexity: the population mean exceeds the centre
  expect_gt(e$estimates$ewtp, cond$estimates$ewtp)
  ## Predictions: marginal is flatter than conditional
  nd <- data.frame(q = 1, cost = c(100, 400))
  pm <- predict(fit, nd)
  pc <- predict(fit, nd, re = "conditional")
  expect_lt(abs(diff(pm)), abs(diff(pc)))
  expect_equal(pc, plogis(a - g * c(100, 400)))
  ci <- predict(fit, nd, interval = "confidence")
  expect_true(all(ci$lwr < ci$fit & ci$fit < ci$upr))
  ## Krinsky-Robb draws include the random-intercept SD
  kr <- fs_ewtp(fit, data.frame(q = 1), method = "krinsky-robb",
                n_sim = 500, seed = 2)
  expect_equal(nrow(kr$draws), 500L)
  expect_lt(abs(kr$estimates$std_error / e$estimates$std_error - 1), 0.25)
})

test_that("own marginal effects agree with margins when sigma is zero", {
  skip_if_not_installed("margins")
  d <- make_re_data()
  d$type <- factor(sample(c("a", "b", "c"), nrow(d), TRUE))
  fit <- fs_logit(y ~ q + type + cost, data = d, cluster = ~ id)
  own <- ame_random(model_info(fit), d)
  ref <- summary(fit$marginal_effects)
  ref <- ref[match(own$factor, ref$factor), ]
  expect_equal(own$AME, unname(ref$AME), tolerance = 1e-5)
  expect_equal(own$SE, unname(ref$SE), tolerance = 1e-3)
})

test_that("fs_betareg(random =) fits a beta mixed model with glmmTMB", {
  skip_if_not_installed("glmmTMB")
  fit <- fs_betareg(rating ~ main + side + info + price, data = bento,
                    random = ~ respondent, price = "price")
  expect_s3_class(fit$model, "glmmTMB")
  expect_null(fit$cluster)
  expect_gt(fit$random$sd, 0.5)
  expect_equal(fit$random$n_groups, 48L)
  ref <- suppressWarnings(glmmTMB::glmmTMB(
    rating ~ main + side + info + price + (1 | respondent),
    data = transform(as.data.frame(bento), rating = to_unit(rating)),
    family = glmmTMB::beta_family()))
  expect_equal(coef(fit), glmmTMB::fixef(ref)$cond, tolerance = 1e-5)
  expect_s3_class(fit$marginal_effects_rescaled, "data.frame")
  expect_output(print(summary(fit)), "Precision")
  expect_equal(generics::glance(fit)$sd_respondent, fit$random$sd)
  p <- predict(fit, data.frame(main = "grilled fish", side = 0, info = 0,
                               price = 700))
  expect_true(p > 0 && p < 10)
})

test_that("random intercepts refuse combinations they cannot handle", {
  d <- make_re_data()
  expect_error(fs_logit(y ~ q + cost, data = d, random = ~ id,
                        cluster = ~ id), "cannot be combined")
  expect_error(fs_logit(y ~ q + cost, data = d, random = ~ nope),
               "not found")
  skip_if_not_installed("glmmTMB")
  expect_error(fs_betareg(rating ~ q + cost | q, data = d, random = ~ id),
               "precision parameter")
})
