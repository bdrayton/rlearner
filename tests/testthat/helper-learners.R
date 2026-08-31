# Test helper functions for rlearner tests.
# These are loaded automatically by testthat.

# Check tau_hat is within mse tolerance of true tau
meta_learner_tests <- function(tau_hat, sim_data, mse = 0.01) {
  expect_equal(length(tau_hat), length(sim_data$tau))
  expect_true(is.numeric(tau_hat))
  learner_mse <- mean((tau_hat - sim_data$tau)^2)
  expect_true(learner_mse < mse,
              label = paste0("MSE = ", round(learner_mse, 4), " (threshold: ", mse, ")"))
}

# Check tau_hat is numeric and has the right length
simple_meta_learner_tests <- function(tau_hat, sim_data) {
  expect_equal(length(tau_hat), length(sim_data$tau))
  expect_true(is.numeric(tau_hat))
}

# Check tau is invariant when y shifts by 1 (treatment effect should not change)
invariate_add_tests <- function(tau_hat, tau_hat_1, mean_err = 0.15) {
  diff <- abs(mean(tau_hat - tau_hat_1))
  expect_true(diff < mean_err,
              label = paste0("Mean shift = ", round(diff, 4), " (threshold: ", mean_err, ")"))
}

# Check tau scales by 2 when y is multiplied by 2
invariate_mult_tests <- function(tau_hat, tau_hat_2, mean_err = 0.1) {
  diff <- abs(mean(2 * tau_hat - tau_hat_2))
  expect_true(diff < mean_err,
              label = paste0("Scale diff = ", round(diff, 4), " (threshold: ", mean_err, ")"))
}

