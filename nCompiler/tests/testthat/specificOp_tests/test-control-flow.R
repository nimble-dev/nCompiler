library(nCompiler)
library(testthat)

# Conditions of if and while, and ranges of for, can hold expressions that
# need eigenization (e.g. reductions, indexing of expressions, overloaded calls).

test_that("if conditions with expressions compile and work", {
  f_runif <- nFunction(
    function() {
      y <- 0
      if (runif(1, 0, 1)[1] < 2) y <- 1
      return(y)
    },
    returnType = "numericScalar"
  )
  f_sum <- nFunction(
    function(x = numericVector()) {
      y <- 0
      if (sum(x) < 2) {
        y <- 1
      } else if (mean(x) > 3) {
        y <- 2
      } else {
        y <- 3
      }
      return(y)
    },
    returnType = "numericScalar"
  )
  f_index_expr <- nFunction(
    function(x = numericVector()) {
      y <- 0
      if ((x + 1)[2] < 3) y <- 1
      return(y)
    },
    returnType = "numericScalar"
  )
  comp <- nCompile(f_runif, f_sum, f_index_expr)
  expect_equal(comp$f_runif(), 1)
  for (x in list(c(0.5, 1), c(5, 4), c(1, 2.5))) {
    expect_equal(comp$f_sum(x), f_sum(x))
  }
  for (x in list(c(5, 1), c(1, 5))) {
    expect_equal(comp$f_index_expr(x), f_index_expr(x))
  }
})

test_that("while conditions with expressions compile and work", {
  f_sum <- nFunction(
    function(x = numericVector()) {
      while (sum(x) < 10) x <- x + 1
      return(x)
    },
    returnType = "numericVector"
  )
  f_index_expr <- nFunction(
    function(x = numericVector()) {
      while ((x + 1)[2] < 5) x <- x + 1
      return(x)
    },
    returnType = "numericVector"
  )
  comp <- nCompile(f_sum, f_index_expr)
  expect_equal(comp$f_sum(c(1, 2)), f_sum(c(1, 2)))
  expect_equal(comp$f_sum(c(10, 2)), f_sum(c(10, 2)))
  expect_equal(comp$f_index_expr(c(1, 2)), f_index_expr(c(1, 2)))
  expect_equal(comp$f_index_expr(c(1, 7)), f_index_expr(c(1, 7)))
})

test_that("for ranges with expressions and seq_along compile and work", {
  f_length <- nFunction(
    function(x = numericVector()) {
      s <- 0
      for (i in 1:length(x)) s <- s + x[i]
      return(s)
    },
    returnType = "numericScalar"
  )
  f_sum <- nFunction(
    function(x = numericVector()) {
      s <- 0
      for (i in 1:sum(x)) s <- s + i
      return(s)
    },
    returnType = "numericScalar"
  )
  f_seq_along <- nFunction(
    function(x = numericVector()) {
      s <- 0
      n <- 0
      for (i in seq_along(x)) {
        s <- s + i * x[i]
        n <- n + 1
      }
      return(c(s, n))
    },
    returnType = "numericVector"
  )
  comp <- nCompile(f_length, f_sum, f_seq_along)
  expect_equal(comp$f_length(c(1, 2, 3)), 6)
  expect_equal(comp$f_sum(c(1, 2)), 6)
  expect_equal(comp$f_seq_along(c(1, 2, 3)), f_seq_along(c(1, 2, 3)))
  # No iterations for an empty vector, as in R
  expect_equal(comp$f_seq_along(numeric()), c(0, 0))
  expect_equal(f_seq_along(numeric()), c(0, 0))
})

test_that("seq_along outside a for-loop range gives an error", {
  f <- nFunction(
    function(x = numericVector()) {
      y <- seq_along(x)
      return(y)
    },
    returnType = "integerVector"
  )
  expect_error(nCompile(f), "seq_along is supported only as a for-loop range")
})
