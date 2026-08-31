# Performance tests for lasso-based learners.
# These run with larger n to test that the learners actually recover the treatment effect.
# Marked skip_on_cran() because they are slow.

test_that("rlasso and slasso recover tau with continuous treatments", {
  skip_on_cran()
  set.seed(1)
  dat <- continuous_toy_data_simulation(500)

  meta_learner_tests(predict(rlasso(dat$x, dat$w, dat$y, rs = FALSE)), dat)
  meta_learner_tests(predict(slasso(dat$x, dat$w, dat$y)), dat)
  meta_learner_tests(predict(rlasso(dat$x, dat$w, dat$y, rs = TRUE)), dat)
})

test_that("rlasso recovers tau and is shift-invariant", {
  skip_on_cran()
  set.seed(1)
  dat <- easy_toy_data_simulation(500)
  pred  <- predict(rlasso(dat$x, dat$w, dat$y, rs = FALSE))
  pred1 <- predict(rlasso(dat$x, dat$w, dat$y + 1, rs = FALSE))
  pred2 <- predict(rlasso(dat$x, dat$w, dat$y * 2, rs = FALSE))

  meta_learner_tests(pred, dat)
  invariate_add_tests(pred, pred1)
  invariate_mult_tests(pred, pred2)
})

test_that("slasso recovers tau and is shift-invariant", {
  skip_on_cran()
  set.seed(1)
  dat <- easy_toy_data_simulation(500)
  pred  <- predict(slasso(dat$x, dat$w, dat$y))
  pred1 <- predict(slasso(dat$x, dat$w, dat$y + 1))
  pred2 <- predict(slasso(dat$x, dat$w, dat$y * 2))

  meta_learner_tests(pred, dat)
  invariate_add_tests(pred, pred1)
  invariate_mult_tests(pred, pred2)
})

test_that("tlasso recovers tau and is shift-invariant", {
  skip_on_cran()
  set.seed(1)
  dat <- easy_toy_data_simulation(500)
  pred  <- predict(tlasso(dat$x, dat$w, dat$y))
  pred1 <- predict(tlasso(dat$x, dat$w, dat$y + 1))
  pred2 <- predict(tlasso(dat$x, dat$w, dat$y * 2))

  meta_learner_tests(pred, dat)
  invariate_add_tests(pred, pred1)
  invariate_mult_tests(pred, pred2)
})

test_that("ulasso recovers tau and is shift-invariant", {
  skip_on_cran()
  set.seed(1)
  dat <- easy_toy_data_simulation(500)
  pred  <- predict(ulasso(dat$x, dat$w, dat$y))
  pred1 <- predict(ulasso(dat$x, dat$w, dat$y + 1))
  pred2 <- predict(ulasso(dat$x, dat$w, dat$y * 2))

  meta_learner_tests(pred, dat)
  invariate_add_tests(pred, pred1, mean_err = 0.05)
  invariate_mult_tests(pred, pred2)
})

test_that("xlasso recovers tau and is shift-invariant", {
  skip_on_cran()
  set.seed(1)
  dat <- easy_toy_data_simulation(500)
  pred  <- predict(xlasso(dat$x, dat$w, dat$y))
  pred1 <- predict(xlasso(dat$x, dat$w, dat$y + 1))
  pred2 <- predict(xlasso(dat$x, dat$w, dat$y * 2))

  meta_learner_tests(pred, dat)
  invariate_add_tests(pred, pred1)
  invariate_mult_tests(pred, pred2)
})

test_that("rlasso (rs=TRUE) recovers tau and is shift-invariant", {
  skip_on_cran()
  set.seed(1)
  dat <- easy_toy_data_simulation(500)
  pred  <- predict(rlasso(dat$x, dat$w, dat$y, rs = TRUE))
  pred1 <- predict(rlasso(dat$x, dat$w, dat$y + 1, rs = TRUE))
  pred2 <- predict(rlasso(dat$x, dat$w, dat$y * 2, rs = TRUE))

  meta_learner_tests(pred, dat)
  invariate_add_tests(pred, pred1)
  # Note: rs=TRUE with y*2 uses a slightly different tolerance
  invariate_mult_tests(pred, pred2)
})

test_that("lasso learners perform acceptably in setup B from the paper", {
  skip_on_cran()
  set.seed(1)
  dat <- data_simulation(500)
  tol <- 0.5

  meta_learner_tests(predict(rlasso(dat$x, dat$w, dat$y)), dat, tol)
  meta_learner_tests(predict(slasso(dat$x, dat$w, dat$y)), dat, tol)
  meta_learner_tests(predict(tlasso(dat$x, dat$w, dat$y)), dat, tol)
  meta_learner_tests(predict(ulasso(dat$x, dat$w, dat$y)), dat, tol)
  meta_learner_tests(predict(xlasso(dat$x, dat$w, dat$y)), dat, tol)
  meta_learner_tests(predict(rlasso(dat$x, dat$w, dat$y, rs = TRUE)), dat, tol)
})

