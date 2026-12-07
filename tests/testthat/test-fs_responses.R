## A design whose vignettes can be identified from the rating alone: the
## rating given to vignette v is v, so mismatches are easy to spot.
make_survey <- function() {
  design <- fs_defficient(list(a = c("lo", "hi"), b = c("x", "y"),
                               c = c(1, 2)),
                          n_vignettes = 8, n_blocks = 2, seed = 3,
                          verbose = FALSE)
  schedule <- suppressMessages(fs_assign(design, n_respondents = 6,
                                         seed = 3))
  list(design = design, schedule = schedule)
}

test_that("ratings in presentation order are matched to the schedule", {
  s <- make_survey()
  sch <- as.data.frame(s$schedule)
  wide <- data.frame(respondent = 1:6, age = 21:26)
  for (j in 1:4) {
    wide[[paste0("r", j)]] <- sch$vignette[sch$position == j]
  }
  resp <- fs_responses(wide, s$schedule, ratings = paste0("r", 1:4),
                       scale = c(0, 10))
  expect_s3_class(resp, "fs_responses")
  expect_equal(resp$rating, resp$vignette)
  expect_equal(nrow(resp), 24)
  expect_equal(resp$age, rep(21:26, each = 4))
  ## Character levels become factors in the order of the design
  expect_equal(levels(resp$a), c("lo", "hi"))
  expect_true(is.numeric(resp$c))
  expect_equal(attr(resp, "fs_id"), "respondent")
  expect_equal(attr(resp, "fs_scale"), c(0, 10))
})

test_that("ratings in design order are matched with by = 'vignette'", {
  s <- make_survey()
  sch <- as.data.frame(s$schedule)
  wide <- data.frame(respondent = 1:6)
  for (r in 1:6) {
    v <- sort(sch$vignette[sch$respondent == r])
    for (j in 1:4) wide[r, paste0("r", j)] <- v[j]
  }
  resp <- fs_responses(wide, s$schedule, ratings = paste0("r", 1:4),
                       by = "vignette")
  expect_equal(resp$rating, resp$vignette)
})

test_that("a design with blocks recorded by the platform is supported", {
  s <- make_survey()
  d <- as.data.frame(s$design)
  d$vignette <- seq_len(nrow(d))
  wide <- data.frame(id = c("R1", "R2", "R3"), blk = c(2, 1, 2))
  for (j in 1:4) {
    wide[[paste0("q", j)]] <- vapply(wide$blk, function(b) {
      d$vignette[d$block == b][j]
    }, numeric(1))
  }
  resp <- fs_responses(wide, s$design, ratings = paste0("q", 1:4), id = "id",
                       block = "blk", by = "vignette")
  expect_equal(resp$rating, resp$vignette)
  expect_true(all(is.na(resp$position)))
  expect_false("blk" %in% names(resp))
  expect_error(fs_responses(wide, s$design, ratings = paste0("q", 1:4),
                            id = "id"), "blocks")
})

test_that("missing and malformed ratings are handled clearly", {
  s <- make_survey()
  wide <- data.frame(respondent = 1:2, r1 = c(5, NA), r2 = c("3", ""),
                     r3 = c(1, 2), r4 = c(0, 10))
  expect_message(resp <- fs_responses(wide, s$schedule,
                                      ratings = paste0("r", 1:4)),
                 "Dropped 2 missing")
  expect_equal(nrow(resp), 6)
  expect_equal(attr(resp, "fs_missing")$n_missing, c(0L, 2L))
  kept <- suppressMessages(fs_responses(wide, s$schedule,
                                        ratings = paste0("r", 1:4),
                                        na = "keep"))
  expect_equal(nrow(kept), 8)

  bad <- wide
  bad$r1 <- c("good", "bad")
  expect_error(fs_responses(bad, s$schedule, ratings = paste0("r", 1:4)),
               "not numbers")
  big <- wide
  big$r4 <- c(0, 11)
  expect_error(fs_responses(big, s$schedule, ratings = paste0("r", 1:4)),
               "outside `scale`")
  expect_error(fs_responses(wide, s$schedule, ratings = paste0("r", 1:3)),
               "4 vignettes")
  expect_error(fs_responses(data.frame(respondent = 99, r1 = 1, r2 = 1,
                                       r3 = 1, r4 = 1),
                            s$schedule, ratings = paste0("r", 1:4)),
               "not in the schedule")
  expect_error(fs_responses(wide, s$schedule, ratings = c("r1", "zz")),
               "not found")
})

test_that("models use the respondent column and scale recorded by fs_responses", {
  s <- make_survey()
  set.seed(2)
  wide <- data.frame(respondent = 1:6)
  for (j in 1:4) wide[[paste0("r", j)]] <- sample(1:7, 6, replace = TRUE)
  resp <- fs_responses(wide, s$schedule, ratings = paste0("r", 1:4),
                       scale = c(1, 7))
  expect_no_warning(fit <- fs_betareg(rating ~ a + b + c, data = resp,
                                      compute_me = FALSE))
  expect_equal(fit$cluster$name, "respondent")
  expect_equal(fit$scale, c(1, 7))
  ## An explicit argument wins
  fit2 <- fs_betareg(rating ~ a + b + c, data = resp, cluster = FALSE,
                     scale = c(0, 10), compute_me = FALSE)
  expect_null(fit2$cluster)
  expect_equal(fit2$scale, c(0, 10))
})

test_that("fs_check_responses flags straight-lining, gaps and speeding", {
  s <- make_survey()
  wide <- data.frame(respondent = 1:4, minutes = c(10, 9, 2, 11),
                     r1 = c(5, 5, 3, 1), r2 = c(5, 6, 2, NA),
                     r3 = c(5, 7, 8, 2), r4 = c(5, 8, 1, 3))
  resp <- suppressMessages(fs_responses(wide, s$schedule,
                                        ratings = paste0("r", 1:4)))
  chk <- fs_check_responses(resp, duration = "minutes")
  expect_s3_class(chk, "fs_response_check")
  expect_equal(chk$straightline, c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(chk$incomplete, c(FALSE, FALSE, FALSE, TRUE))
  expect_equal(chk$n_missing, c(0L, 0L, 0L, 1L))
  ## Median 9.5, threshold 9.5 / 3
  expect_equal(chk$speeder, c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(chk$modal_share[1], 1)
  expect_output(print(chk), "no respondent has been removed")
  expect_equal(fs_check_responses(resp, duration = "minutes",
                                  min_duration = 9.5)$speeder,
               c(FALSE, TRUE, TRUE, FALSE))
})
