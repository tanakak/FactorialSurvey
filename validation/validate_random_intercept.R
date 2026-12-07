## Monte Carlo check of the random-intercept models added in 0.4.0.
##
## Data are generated from the model itself (fs_simulate_ratings(), which
## draws a normal respondent intercept). For each replication the script
## records whether the 95% interval covers the true value of
##   - the price coefficient and an attribute coefficient,
##   - the random-intercept SD,
##   - the population-averaged EWTP of one scenario (upper = Inf and "max"),
##   - the population-averaged predicted mean at one price,
## for binary responses (fs_logit, lme4 with quadrature) and ratings
## (fs_betareg, glmmTMB). Run from the package root:
##   Rscript validation/validate_random_intercept.R [reps]

args <- commandArgs(trailingOnly = TRUE)
reps <- if (length(args)) as.integer(args[1]) else 200L
suppressMessages(devtools::load_all(quiet = TRUE))

truth <- c("(Intercept)" = 0.8, qhigh = 0.9, sfast = 0.4, cost = -0.006)
sd_u <- 1.2
phi <- 8
design <- fs_defficient(list(q = c("low", "high"), s = c("slow", "fast"),
                             cost = c(100, 200, 300, 400)),
                        n_vignettes = 12, n_blocks = 2, seed = 1,
                        verbose = FALSE)
scen <- data.frame(q = "high", s = "fast")
a0 <- sum(truth[1:3])
g0 <- -truth[["cost"]]
gh <- gauss_hermite(80)
true_ewtp <- sum(gh$w * softplus(a0 + sd_u * gh$z)) / g0
true_ewtp_max <- sum(gh$w * (softplus(a0 + sd_u * gh$z) -
                               softplus(a0 + sd_u * gh$z - g0 * 400))) / g0
true_p300 <- sum(gh$w * plogis(a0 - g0 * 300 + sd_u * gh$z))

one <- function(r, response) {
  sim <- fs_simulate_ratings(design, n_respondents = 200, coef = truth,
                             formula = ~ q + s + cost, response = response,
                             phi = phi, sd_respondent = sd_u, round = FALSE,
                             seed = r)
  fit <- if (response == "binary") {
    fs_logit(response ~ q + s + cost, data = sim, random = ~ respondent,
             price = "cost", compute_me = FALSE)
  } else {
    ## Ratings on (0, 10) without rounding, so the beta model is correct.
    fs_betareg(rating ~ q + s + cost, data = sim, random = ~ respondent,
               price = "cost", compute_me = FALSE)
  }
  b <- coef(fit)
  se <- sqrt(diag(vcov(fit)))
  cover <- function(est, se, true) abs(est - true) <= 1.96 * se
  lsd <- log(fit$random$sd)
  se_lsd <- sqrt(fit$vcov_full[".log_sd", ".log_sd"])
  e <- fs_ewtp(fit, scen)$estimates
  em <- fs_ewtp(fit, scen, upper = 400)$estimates
  p <- predict(fit, data.frame(q = "high", s = "fast", cost = 300),
               type = if (response == "binary") "response" else "unit",
               interval = "confidence")
  data.frame(
    response = response, rep = r,
    b_q = b[["qhigh"]], cov_q = cover(b[["qhigh"]], se[["qhigh"]], 0.9),
    b_cost = b[["cost"]],
    cov_cost = cover(b[["cost"]], se[["cost"]], -0.006),
    sd = fit$random$sd, cov_sd = cover(lsd, se_lsd, log(sd_u)),
    ewtp = e$ewtp, cov_ewtp = e$conf_low <= true_ewtp &
      true_ewtp <= e$conf_high,
    ewtp_max = em$ewtp, cov_ewtp_max = em$conf_low <= true_ewtp_max &
      true_ewtp_max <= em$conf_high,
    p300 = p$fit, cov_p300 = p$lwr <= true_p300 & true_p300 <= p$upr
  )
}

res <- NULL
for (resp in c("binary", "rating")) {
  for (r in seq_len(reps)) {
    out <- tryCatch(one(r, resp), error = function(e) NULL)
    if (!is.null(out)) res <- rbind(res, out)
  }
}
write.csv(res, "validation/validation_random_intercept.csv", row.names = FALSE)

summ <- do.call(rbind, lapply(split(res, res$response), function(d) {
  data.frame(
    response = d$response[1], reps = nrow(d),
    bias_q = mean(d$b_q) - 0.9, bias_cost = mean(d$b_cost) + 0.006,
    mean_sd = mean(d$sd),
    cov_q = mean(d$cov_q), cov_cost = mean(d$cov_cost), cov_sd = mean(d$cov_sd),
    ewtp = mean(d$ewtp), true_ewtp = true_ewtp, cov_ewtp = mean(d$cov_ewtp),
    ewtp_max = mean(d$ewtp_max), true_ewtp_max = true_ewtp_max,
    cov_ewtp_max = mean(d$cov_ewtp_max),
    p300 = mean(d$p300), true_p300 = true_p300, cov_p300 = mean(d$cov_p300)
  )
}))
print(t(summ))
