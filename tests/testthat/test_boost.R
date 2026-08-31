# Performance tests for xgboost-based learners.
# Marked skip_on_cran() and skipped unless RLEARNER_SLOW_TESTS=1 because they are slow.

test_that("rboost recovers tau and is shift-invariant on easy data", {
  skip_on_cran()
  skip_if(Sys.getenv("RLEARNER_SLOW_TESTS") != "1", "Set RLEARNER_SLOW_TESTS=1 to run slow performance tests")
  set.seed(1)
  dat <- easy_toy_data_simulation(1000)
  pred  <- predict(rboost(dat$x, dat$w, dat$y))
  pred1 <- predict(rboost(dat$x, dat$w, dat$y + 1))
  pred2 <- predict(rboost(dat$x, dat$w, dat$y * 2))

  meta_learner_tests(pred, dat, mse = 0.1)
  invariate_add_tests(pred, pred1)
  invariate_mult_tests(pred, pred2)
})

test_that("sboost recovers tau and is shift-invariant on easy data", {
  skip_on_cran()
  skip_if(Sys.getenv("RLEARNER_SLOW_TESTS") != "1", "Set RLEARNER_SLOW_TESTS=1 to run slow performance tests")
  set.seed(1)
  dat <- easy_toy_data_simulation(1000)
  pred  <- predict(sboost(dat$x, dat$w, dat$y))
  pred1 <- predict(sboost(dat$x, dat$w, dat$y + 1))
  pred2 <- predict(sboost(dat$x, dat$w, dat$y * 2))

  meta_learner_tests(pred, dat, mse = 0.1)
  invariate_add_tests(pred, pred1)
  invariate_mult_tests(pred, pred2)
})

test_that("tboost recovers tau and is shift-invariant on easy data", {
  skip_on_cran()
  skip_if(Sys.getenv("RLEARNER_SLOW_TESTS") != "1", "Set RLEARNER_SLOW_TESTS=1 to run slow performance tests")
  set.seed(1)
  dat <- easy_toy_data_simulation(1000)
  pred  <- predict(tboost(dat$x, dat$w, dat$y))
  pred1 <- predict(tboost(dat$x, dat$w, dat$y + 1))
  pred2 <- predict(tboost(dat$x, dat$w, dat$y * 2))

  meta_learner_tests(pred, dat, mse = 0.1)
  invariate_add_tests(pred, pred1)
  invariate_mult_tests(pred, pred2)
})

test_that("uboost recovers tau and is shift-invariant on easy data", {
  skip_on_cran()
  skip_if(Sys.getenv("RLEARNER_SLOW_TESTS") != "1", "Set RLEARNER_SLOW_TESTS=1 to run slow performance tests")
  set.seed(1)
  dat <- easy_toy_data_simulation(1000)
  pred  <- predict(uboost(dat$x, dat$w, dat$y))
  pred1 <- predict(uboost(dat$x, dat$w, dat$y + 1))
  pred2 <- predict(uboost(dat$x, dat$w, dat$y * 2))

  meta_learner_tests(pred, dat, mse = 0.1)
  invariate_add_tests(pred, pred1)
  invariate_mult_tests(pred, pred2)
})

test_that("xboost recovers tau and is shift-invariant on easy data", {
  skip_on_cran()
  skip_if(Sys.getenv("RLEARNER_SLOW_TESTS") != "1", "Set RLEARNER_SLOW_TESTS=1 to run slow performance tests")
  set.seed(1)
  dat <- easy_toy_data_simulation(1000)
  pred  <- predict(xboost(dat$x, dat$w, dat$y))
  pred1 <- predict(xboost(dat$x, dat$w, dat$y + 1))
  pred2 <- predict(xboost(dat$x, dat$w, dat$y * 2))

  meta_learner_tests(pred, dat, mse = 0.1)
  invariate_add_tests(pred, pred1)
  invariate_mult_tests(pred, pred2)
})

test_that("boost learners perform acceptably in setup B from the paper", {
  skip_on_cran()
  skip_if(Sys.getenv("RLEARNER_SLOW_TESTS") != "1", "Set RLEARNER_SLOW_TESTS=1 to run slow performance tests")
  set.seed(1)
  dat <- data_simulation(500)
  tol <- 0.4

  meta_learner_tests(predict(rboost(dat$x, dat$w, dat$y)), dat, tol)
  meta_learner_tests(predict(sboost(dat$x, dat$w, dat$y)), dat, tol)
  meta_learner_tests(predict(tboost(dat$x, dat$w, dat$y)), dat, tol)
  meta_learner_tests(predict(uboost(dat$x, dat$w, dat$y)), dat, tol)
  meta_learner_tests(predict(xboost(dat$x, dat$w, dat$y)), dat, tol)
})

