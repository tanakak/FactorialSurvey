make_group_data <- function(seed = 4) {
  set.seed(seed)
  n_resp <- 120
  d <- data.frame(id = rep(seq_len(n_resp), each = 4),
                  sex = rep(sample(c("F", "M"), n_resp, TRUE), each = 4),
                  age = rep(round(runif(n_resp, 20, 70)), each = 4),
                  q = rbinom(480, 1, 0.5),
                  cost = sample(c(100, 300, 500), 480, TRUE))
  m <- d$sex == "M"
  eta <- 0.3 + (0.8 + 0.6 * m) * d$q - (0.004 - 0.001 * m) * d$cost
  d$y <- rbinom(480, 1, plogis(eta))
  d$rating <- round(10 * plogis(eta + rnorm(480, sd = 0.4)))
  d
}

test_that("group MWTP equals the ratio of group-specific coefficients", {
  d <- make_group_data()
  fit <- fs_betareg(rating ~ (q + cost) * sex, data = d, cluster = ~ id,
                    compute_me = FALSE, price = "cost")
  m <- fs_mwtp(fit, by = "sex")
  b <- coef(fit)
  expect_equal(m$estimates$group, c("sex = F", "sex = M"))
  expect_equal(m$estimates$mwtp,
               c(-b[["q"]] / b[["cost"]],
                 -(b[["q"]] + b[["q:sexM"]]) / (b[["cost"]] + b[["cost:sexM"]])))
  ## Group F is the reference level: identical to the plain MWTP
  plain <- fs_mwtp(fit)
  expect_equal(m$estimates$std_error[1], plain$estimates$std_error[1])
  ## The difference and its delta-method standard error
  V <- vcov(fit)[c("q", "cost", "q:sexM", "cost:sexM"),
                 c("q", "cost", "q:sexM", "cost:sexM")]
  bq <- b[c("q", "cost", "q:sexM", "cost:sexM")]
  f <- function(x) -(x[1] + x[3]) / (x[2] + x[4]) - (-x[1] / x[2])
  g <- vapply(1:4, function(j) {
    h <- 1e-7 * max(1, abs(bq[j]))
    e <- replace(numeric(4), j, h)
    (f(bq + e) - f(bq - e)) / (2 * h)
  }, numeric(1))
  expect_equal(m$differences$difference, unname(f(bq)))
  expect_equal(m$differences$std_error,
               sqrt(drop(t(g) %*% V %*% g)), tolerance = 1e-5)
  expect_output(print(m), "Differences between groups")
})

test_that("by works with Krinsky-Robb, numeric values and logit models", {
  d <- make_group_data()
  fit <- fs_logit(y ~ (q + cost) * age, data = d, cluster = ~ id,
                  compute_me = FALSE)
  m <- fs_mwtp(fit, price = "cost", by = list(age = c(30, 60)))
  b <- coef(fit)
  expect_equal(m$estimates$mwtp[2],
               -(b[["q"]] + 60 * b[["q:age"]]) /
                 (b[["cost"]] + 60 * b[["cost:age"]]))
  kr <- fs_mwtp(fit, price = "cost", by = list(age = c(30, 60)),
                method = "krinsky-robb", n_sim = 2000, seed = 1)
  expect_equal(ncol(kr$draws), 2L)
  expect_equal(nrow(kr$differences), 1L)
  expect_error(fs_mwtp(fit, price = "cost", by = "age"), "give the values")
})

test_that("by without interactions warns that groups cannot differ", {
  d <- make_group_data()
  fit <- fs_betareg(rating ~ q + cost + sex, data = d, cluster = ~ id,
                    compute_me = FALSE)
  expect_warning(m <- fs_mwtp(fit, price = "cost", by = "sex"),
                 "same in every group")
  expect_equal(m$estimates$mwtp[1], m$estimates$mwtp[2])
  expect_error(fs_mwtp(fit, price = "cost", by = "nope"), "not in the model")
})

test_that("EWTP by group equals EWTP with the group set in newdata", {
  d <- make_group_data()
  fit <- fs_logit(y ~ (q + cost) * sex, data = d, cluster = ~ id,
                  compute_me = FALSE, price = "cost")
  sc <- data.frame(q = c(0, 1))
  e <- fs_ewtp(fit, sc, by = "sex")
  eM <- fs_ewtp(fit, data.frame(q = c(0, 1), sex = "M"))
  expect_equal(e$estimates$ewtp[e$estimates$group == "sex = M"],
               eM$estimates$ewtp)
  expect_equal(e$estimates$std_error[e$estimates$group == "sex = M"],
               eM$estimates$std_error)
  expect_equal(nrow(e$differences), 2L)
  ea <- fs_ewtp(fit, sc, by = "sex", average = TRUE)
  expect_equal(nrow(ea$estimates), 2L)
  expect_equal(ea$estimates$ewtp[2], mean(eM$estimates$ewtp))
})
