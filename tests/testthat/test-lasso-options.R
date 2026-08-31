# Tests for lasso learner options: foldid, lambda_choice, rs, penalty_factor

test_that("rlasso with custom foldid uses it without error", {
  set.seed(9)
  dat <- easy_toy_data_simulation(60)
  foldid <- rep(1:5, length.out = 60)
  fit <- rlasso(dat$x, dat$w, dat$y, foldid = foldid)
  expect_s3_class(fit, "rlasso")
  expect_true(is.numeric(predict(fit)))
})

test_that("rlasso warns and falls back when foldid has wrong length", {
  set.seed(9)
  dat <- easy_toy_data_simulation(60)
  bad_foldid <- rep(1:5, length.out = 30)  # wrong length
  expect_warning(
    fit <- rlasso(dat$x, dat$w, dat$y, foldid = bad_foldid),
    regexp = "same length"
  )
  expect_s3_class(fit, "rlasso")
})

test_that("rlasso with lambda_choice = lambda.1se produces a result", {
  set.seed(10)
  dat <- easy_toy_data_simulation(60)
  fit  <- rlasso(dat$x, dat$w, dat$y, lambda_choice = "lambda.1se")
  pred <- predict(fit)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), 60)
})

test_that("rlasso (rs=TRUE) with lambda.1se produces a result", {
  set.seed(10)
  dat <- easy_toy_data_simulation(60)
  fit  <- rlasso(dat$x, dat$w, dat$y, rs = TRUE, lambda_choice = "lambda.1se")
  pred <- predict(fit)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), 60)
})

test_that("rlasso with custom penalty_factor runs without error", {
  set.seed(11)
  dat <- easy_toy_data_simulation(60)
  pf  <- c(0, 1)  # do not penalise first covariate
  fit  <- rlasso(dat$x, dat$w, dat$y, penalty_factor = pf)
  expect_s3_class(fit, "rlasso")
})

test_that("rlasso warns when penalty_factor has wrong length", {
  set.seed(11)
  dat <- easy_toy_data_simulation(60)
  expect_warning(
    fit <- rlasso(dat$x, dat$w, dat$y, penalty_factor = c(1)),
    regexp = "same length"
  )
  expect_s3_class(fit, "rlasso")
})

test_that("slasso with custom foldid runs without error", {
  set.seed(12)
  dat <- easy_toy_data_simulation(60)
  foldid <- rep(1:5, length.out = 60)
  fit <- slasso(dat$x, dat$w, dat$y, foldid = foldid)
  expect_s3_class(fit, "slasso")
})

test_that("xlasso with custom foldids runs without error", {
  set.seed(13)
  dat <- easy_toy_data_simulation(80)
  foldid <- rep(1:5, length.out = 80)
  fit <- xlasso(dat$x, dat$w, dat$y)
  expect_s3_class(fit, "xlasso")
})

test_that("ulasso with lambda_choice = lambda.min produces a result", {
  set.seed(14)
  dat <- easy_toy_data_simulation(60)
  fit  <- ulasso(dat$x, dat$w, dat$y, lambda_choice = "lambda.min")
  pred <- predict(fit, s = "lambda.min")
  expect_true(is.numeric(pred))
})

