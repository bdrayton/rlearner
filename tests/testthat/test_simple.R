# Smoke tests: verify all learners produce output of the right type and length.
# Uses small n and minimal xgboost rounds so tests run quickly.

n <- 50

# --- Lasso learners (continuous treatment) ---

test_that("rlasso with continuous treatment produces correct output format", {
  set.seed(1)
  dat <- continuous_toy_data_simulation(n)
  fit <- rlasso(dat$x, dat$w, dat$y, rs = FALSE)
  pred <- predict(fit)
  simple_meta_learner_tests(pred, dat)
})

test_that("slasso with continuous treatment produces correct output format", {
  set.seed(1)
  dat <- continuous_toy_data_simulation(n)
  fit <- slasso(dat$x, dat$w, dat$y)
  pred <- predict(fit)
  simple_meta_learner_tests(pred, dat)
})

test_that("rlasso (rs=TRUE) with continuous treatment produces correct output format", {
  set.seed(1)
  dat <- continuous_toy_data_simulation(n)
  fit <- rlasso(dat$x, dat$w, dat$y, rs = TRUE)
  pred <- predict(fit)
  simple_meta_learner_tests(pred, dat)
})

# --- Lasso learners (binary treatment) ---

test_that("rlasso produces correct output format", {
  set.seed(1)
  dat <- easy_toy_data_simulation(n)
  pred <- predict(rlasso(dat$x, dat$w, dat$y, rs = FALSE))
  simple_meta_learner_tests(pred, dat)
})

test_that("slasso produces correct output format", {
  set.seed(1)
  dat <- easy_toy_data_simulation(n)
  pred <- predict(slasso(dat$x, dat$w, dat$y))
  simple_meta_learner_tests(pred, dat)
})

test_that("tlasso produces correct output format", {
  set.seed(1)
  dat <- easy_toy_data_simulation(n)
  pred <- predict(tlasso(dat$x, dat$w, dat$y))
  simple_meta_learner_tests(pred, dat)
})

test_that("ulasso produces correct output format", {
  set.seed(1)
  dat <- easy_toy_data_simulation(n)
  pred <- predict(ulasso(dat$x, dat$w, dat$y))
  simple_meta_learner_tests(pred, dat)
})

test_that("xlasso produces correct output format", {
  set.seed(1)
  dat <- easy_toy_data_simulation(n)
  pred <- predict(xlasso(dat$x, dat$w, dat$y))
  simple_meta_learner_tests(pred, dat)
})

test_that("rlasso (rs=TRUE) produces correct output format", {
  set.seed(1)
  dat <- easy_toy_data_simulation(n)
  pred <- predict(rlasso(dat$x, dat$w, dat$y, rs = TRUE))
  simple_meta_learner_tests(pred, dat)
})

# --- Boost learners (minimal xgboost rounds for speed) ---

xgb_args <- list(ntrees_max = 10, num_search_rounds = 1,
                  print_every_n = 100, early_stopping_rounds = 2)

test_that("rboost produces correct output format", {
  set.seed(1)
  dat <- easy_toy_data_simulation(n)
  pred <- predict(do.call(rboost, c(list(dat$x, dat$w, dat$y), xgb_args)))
  simple_meta_learner_tests(pred, dat)
})

test_that("sboost produces correct output format", {
  set.seed(1)
  dat <- easy_toy_data_simulation(n)
  pred <- predict(do.call(sboost, c(list(dat$x, dat$w, dat$y), xgb_args)))
  simple_meta_learner_tests(pred, dat)
})

test_that("tboost produces correct output format", {
  set.seed(1)
  dat <- easy_toy_data_simulation(n)
  pred <- predict(do.call(tboost, c(list(dat$x, dat$w, dat$y), xgb_args)))
  simple_meta_learner_tests(pred, dat)
})

test_that("uboost produces correct output format", {
  set.seed(1)
  dat <- easy_toy_data_simulation(n)
  pred <- predict(do.call(uboost, c(list(dat$x, dat$w, dat$y), xgb_args)))
  simple_meta_learner_tests(pred, dat)
})

test_that("xboost produces correct output format", {
  set.seed(1)
  dat <- easy_toy_data_simulation(n)
  pred <- predict(do.call(xboost, c(list(dat$x, dat$w, dat$y), xgb_args)))
  simple_meta_learner_tests(pred, dat)
})

