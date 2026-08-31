# Performance tests for kernel-based learners.
# These require KRLS2 and are slow; they are skipped if KRLS2 is unavailable.

test_that("rkern recovers tau and is shift-invariant", {
  skip_if_not_installed("KRLS2")
  skip_on_cran()
  set.seed(1)
  dat <- data_simulation(500)

  r_fit  <- rkern(dat$x, dat$w, dat$y, k_folds = 5)
  r_fit1 <- rkern(dat$x, dat$w, dat$y + 1, k_folds = 5)
  r_fit2 <- rkern(dat$x, dat$w, dat$y * 2, k_folds = 5)

  meta_learner_tests(predict(r_fit), dat, mse = 0.1)
  invariate_add_tests(predict(r_fit), predict(r_fit1))
  invariate_mult_tests(predict(r_fit), predict(r_fit2))
})

test_that("skern recovers tau and is shift-invariant", {
  skip_if_not_installed("KRLS2")
  skip_on_cran()
  set.seed(1)
  dat <- data_simulation(500)

  s_fit  <- skern(dat$x, dat$w, dat$y, k_folds = 5)
  s_fit1 <- skern(dat$x, dat$w, dat$y + 1, k_folds = 5)
  s_fit2 <- skern(dat$x, dat$w, dat$y * 2, k_folds = 5)

  meta_learner_tests(predict(s_fit), dat, mse = 0.15)
  invariate_add_tests(predict(s_fit), predict(s_fit1))
  invariate_mult_tests(predict(s_fit), predict(s_fit2))
})

test_that("tkern recovers tau and is shift-invariant", {
  skip_if_not_installed("KRLS2")
  skip_on_cran()
  set.seed(1)
  dat <- data_simulation(500)

  t_fit  <- tkern(dat$x, dat$w, dat$y, k_folds = 5)
  t_fit1 <- tkern(dat$x, dat$w, dat$y + 1, k_folds = 5)
  t_fit2 <- tkern(dat$x, dat$w, dat$y * 2, k_folds = 5)

  meta_learner_tests(predict(t_fit), dat, mse = 0.15)
  invariate_add_tests(predict(t_fit), predict(t_fit1))
  invariate_mult_tests(predict(t_fit), predict(t_fit2))
})

test_that("ukern recovers tau and is shift-invariant", {
  skip_if_not_installed("KRLS2")
  skip_on_cran()
  set.seed(1)
  dat <- data_simulation(500)

  u_fit  <- ukern(dat$x, dat$w, dat$y, k_folds = 5)
  u_fit1 <- ukern(dat$x, dat$w, dat$y + 1, k_folds = 5)
  u_fit2 <- ukern(dat$x, dat$w, dat$y * 2, k_folds = 5)

  meta_learner_tests(predict(u_fit), dat, mse = 0.1)
  invariate_add_tests(predict(u_fit), predict(u_fit1))
  invariate_mult_tests(predict(u_fit), predict(u_fit2))
})

test_that("xkern recovers tau and is shift-invariant", {
  skip_if_not_installed("KRLS2")
  skip_on_cran()
  set.seed(1)
  dat <- data_simulation(500)

  x_fit  <- xkern(dat$x, dat$w, dat$y, k_folds = 5)
  x_fit1 <- xkern(dat$x, dat$w, dat$y + 1, k_folds = 5)
  x_fit2 <- xkern(dat$x, dat$w, dat$y * 2, k_folds = 5)

  meta_learner_tests(predict(x_fit), dat, mse = 0.1)
  invariate_add_tests(predict(x_fit), predict(x_fit1))
  invariate_mult_tests(predict(x_fit), predict(x_fit2))
})

