test_that("tidy() and glance() return the package's estimates", {
  skip_if_not_installed("generics")
  fit <- fs_betareg(rating ~ main + side + price, data = bento,
                    compute_me = FALSE)
  td <- generics::tidy(fit, conf.int = TRUE)
  b <- stats::coef(fit$model, model = "mean")
  expect_equal(td$term, names(b))
  expect_equal(td$estimate, unname(b))
  expect_equal(td$std.error, unname(sqrt(diag(vcov(fit)))[names(b)]))
  expect_equal(td$conf.high - td$estimate, qnorm(0.975) * td$std.error)
  gl <- generics::glance(fit)
  expect_equal(nrow(gl), 1L)
  expect_equal(gl$n_respondents, 48L)
  expect_equal(gl$nobs, 384)

  tm <- generics::tidy(fs_mwtp(fit, price = "price"))
  expect_named(tm, c("term", "estimate", "std.error", "conf.low",
                     "conf.high"))
  te <- generics::tidy(fs_ewtp(fit, data.frame(main = "grilled fish",
                                               side = 0), price = "price"))
  expect_equal(nrow(te), 1L)

  set.seed(1)
  d <- data.frame(id = rep(1:40, each = 3), x = rnorm(120))
  d$y <- rbinom(120, 1, plogis(d$x))
  lf <- fs_logit(y ~ x, data = d, cluster = ~ id, compute_me = FALSE)
  expect_equal(generics::tidy(lf)$std.error,
               unname(sqrt(diag(vcov(lf)))))
  expect_equal(generics::glance(lf)$n_respondents, 40L)
})
