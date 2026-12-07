test_that("a finite upper limit truncates the integral", {
  fit <- fs_betareg(rating ~ main + side + info + price, data = bento,
                    compute_me = FALSE, price = "price")
  sc <- data.frame(main = "teriyaki chicken", side = 1, info = 1)
  b <- stats::coef(fit$model, model = "mean")
  a <- b[["(Intercept)"]] + b[["mainteriyaki chicken"]] + b[["side"]] +
    b[["info"]]
  g <- -b[["price"]]
  num <- integrate(function(r) plogis(a - g * r), 0, 1300)$value
  e <- fs_ewtp(fit, sc, upper = 1300)
  expect_equal(e$estimates$ewtp, num, tolerance = 1e-7)
  expect_equal(fs_ewtp(fit, sc, upper = "max")$estimates$ewtp, num,
               tolerance = 1e-7)
  ## Shares of the untruncated EWTP below and within the prices shown
  full <- integrate(function(r) plogis(a - g * r), 0, Inf)$value
  below <- integrate(function(r) plogis(a - g * r), 0, 700)$value
  within <- integrate(function(r) plogis(a - g * r), 700, 1300)$value
  expect_equal(e$estimates$share_below, below / full, tolerance = 1e-6)
  expect_equal(e$estimates$share_within, within / full, tolerance = 1e-6)
  ## The book's figure: about 27 percent within 700 to 1300 yen
  expect_equal(round(e$estimates$share_within, 2), 0.27)
  expect_error(fs_ewtp(fit, sc, upper = -1), "positive number")
})

test_that("the delta-method SE of truncated EWTP uses the right gradient", {
  fit <- fs_betareg(rating ~ main + side + price, data = bento,
                    compute_me = FALSE, price = "price")
  sc <- data.frame(main = "tofu hamburger", side = 1)
  e <- fs_ewtp(fit, sc, upper = 1000)
  b <- stats::coef(fit$model, model = "mean")
  V <- vcov(fit)[names(b), names(b)]
  x <- c(1, 0, 1, 1, 0)
  f <- function(beta) {
    a <- sum(beta * x)
    g <- -beta[5]
    (log1p(exp(a)) - log1p(exp(a - g * 1000))) / g
  }
  grad <- vapply(seq_along(b), function(j) {
    h <- 1e-6 * max(1e-3, abs(b[j]))
    (f(b + replace(numeric(5), j, h)) - f(b - replace(numeric(5), j, h))) /
      (2 * h)
  }, numeric(1))
  expect_equal(e$estimates$std_error, sqrt(drop(t(grad) %*% V %*% grad)),
               tolerance = 1e-5)
})

test_that("a price stored with the model is used by default", {
  fit <- fs_betareg(rating ~ main + side + price, data = bento,
                    compute_me = FALSE, price = "price")
  expect_equal(fs_mwtp(fit)$estimates,
               fs_mwtp(fit, price = "price")$estimates)
  sc <- data.frame(main = "grilled fish", side = 0)
  expect_equal(fs_ewtp(fit, sc)$estimates, fs_ewtp(fit, sc,
                                                   price = "price")$estimates)
  expect_error(fs_betareg(rating ~ main + price, data = bento,
                          price = "cost"), "not found")
  nofit <- fs_betareg(rating ~ main + price, data = bento, compute_me = FALSE)
  expect_error(fs_mwtp(nofit), "name of a single coefficient")
})

test_that("bento remembers its respondent column and scale", {
  expect_no_warning(fit <- fs_betareg(rating ~ main + price, data = bento,
                                      compute_me = FALSE))
  expect_equal(fit$cluster$name, "respondent")
  expect_equal(fit$cluster$n_clusters, 48L)
  ## A plain copy without the attributes still warns
  plain <- data.frame(as.list(bento))
  expect_warning(fs_betareg(rating ~ main + price, data = plain,
                            compute_me = FALSE), "independent")
})
