test_that("predict() reproduces the fitted mean on every scale", {
  fit <- fs_betareg(rating ~ main + side + info + price, data = bento,
                    compute_me = FALSE)
  b <- stats::coef(fit$model, model = "mean")
  nd <- data.frame(main = "teriyaki chicken", side = 1, info = 1,
                   price = c(700, 1300))
  eta <- b[["(Intercept)"]] + b[["mainteriyaki chicken"]] + b[["side"]] +
    b[["info"]] + b[["price"]] * nd$price
  expect_equal(predict(fit, nd, type = "link"), eta)
  expect_equal(predict(fit, nd, type = "unit"), plogis(eta))
  ## Inverting the Smithson-Verkuilen mapping by hand
  n <- nrow(bento)
  expect_equal(predict(fit, nd), 10 * (plogis(eta) * n - 0.5) / (n - 1))
  ## The book's figures (sample chapter 14)
  expect_equal(round(predict(fit, nd), 1), c(6.1, 3.7))
  ## Default newdata: the estimation data
  expect_length(predict(fit), nrow(bento))
})

test_that("confidence intervals bracket the prediction and use vcov()", {
  fit <- fs_betareg(rating ~ main + side + info + price, data = bento,
                    compute_me = FALSE)
  nd <- data.frame(main = c("grilled fish", "tofu hamburger"), side = 0:1,
                   info = 1, price = 900)
  ci <- predict(fit, nd, interval = "confidence")
  expect_named(ci, c("fit", "lwr", "upr"))
  expect_true(all(ci$lwr < ci$fit & ci$fit < ci$upr))
  lk <- predict(fit, nd, type = "link", interval = "confidence")
  X <- cbind(1, c(0, 0), c(0, 1), 0:1, 1, 900)
  se <- sqrt(rowSums((X %*% vcov(fit)[1:6, 1:6]) * X))
  expect_equal(lk$upr - lk$fit, qnorm(0.975) * se)
  ## The unit-scale interval is the transformed link interval
  cu <- predict(fit, nd, type = "unit", interval = "confidence")
  expect_equal(cu$lwr, plogis(lk$lwr), tolerance = 1e-6)
  expect_equal(cu$upr, plogis(lk$upr), tolerance = 1e-6)
})

test_that("predict() for fs_logit matches glm", {
  d <- data.frame(id = rep(1:60, each = 4), x = rep(c(0, 1), 120),
                  cost = rep(c(100, 300, 500, 700), 60))
  set.seed(1)
  d$y <- rbinom(240, 1, plogis(0.5 + d$x - 0.003 * d$cost))
  fit <- fs_logit(y ~ x + cost, data = d, cluster = ~ id, compute_me = FALSE)
  g <- glm(y ~ x + cost, family = binomial, data = d)
  nd <- data.frame(x = 1, cost = c(150, 650))
  expect_equal(predict(fit, nd), unname(predict(g, nd, type = "response")))
  expect_equal(predict(fit, nd, type = "link"), unname(predict(g, nd)))
})

test_that("predict() reports problems with newdata", {
  fit <- fs_betareg(rating ~ main + price, data = bento, compute_me = FALSE)
  expect_error(predict(fit, data.frame(main = "sushi", price = 700)),
               "not seen in estimation")
  expect_error(predict(fit, data.frame(main = "grilled fish")),
               "lacks variable")
  expect_error(predict(fit, data.frame(main = "grilled fish", price = 700),
                       level = 2), "between 0")
})
