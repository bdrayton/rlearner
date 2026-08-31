# Tests for input sanitization and data simulation utilities

n <- 100

sanitization_tests <- function(x, w, y) {
  input <- sanitize_input(x, w, y)
  x <- input$x
  w <- input$w
  y <- input$y
  expect_true(is.numeric(x))
  expect_true(is.matrix(x))
  expect_equal(length(colnames(x)), ncol(x))
  expect_true(is.logical(w))
  expect_true(is.numeric(y))
}

test_that("sanitize_input correctly accepts valid data", {
  sim <- easy_toy_data_simulation(n)
  x <- sim$x; w <- sim$w; y <- sim$y

  sanitization_tests(x, w, y)
  sanitization_tests(x, ifelse(w, 1, 0), y)

  x_no_name <- x
  colnames(x_no_name) <- NULL
  sanitization_tests(x_no_name, w, y)
})

test_that("sanitize_input rejects malformed inputs", {
  sim <- easy_toy_data_simulation(n)
  x <- sim$x; w <- sim$w; y <- sim$y

  expect_error(sanitize_input(x, as.factor(ifelse(w, "t", "c")), y))
  expect_error(sanitize_input(data.frame(x), w, y))
  expect_error(sanitize_input(x, w, y[1:(n - 1)]))
  expect_error(sanitize_input(x, w[1:(n - 1)], y))
  expect_error(sanitize_input(x[1:(n - 1), ], w, y))
})

test_that("sanitize_x names columns covariate_1 ... covariate_p", {
  x <- matrix(rnorm(50), 10, 5)
  x_named <- sanitize_x(x)
  expect_equal(colnames(x_named), paste0("covariate_", 1:5))
})

test_that("sanitize_input rejects x with NA values", {
  x_na <- matrix(rnorm(n * 2), n, 2)
  x_na[1, 1] <- NA
  sim <- easy_toy_data_simulation(n)
  expect_error(sanitize_input(x_na, sim$w, sim$y))
})

