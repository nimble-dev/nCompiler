library(nCompiler)
library(testthat)

# return(x) casts x to the declared return type for basic types: elements are cast (including casts
# that lose information, e.g. double to integer) and dimensions are matched by the flex
# rule (extents apart from 1s must match, checked at run time).
# return() is supported for a void return type, and a missing return for a non-void
# return type is an error (at compile time if there is no return() at all, otherwise
# at run time if the end of the function is reached).

test_that("return casts element types", {
  f_int2dbl <- nFunction(
    function(x = integerVector()) {
      return(x)
    },
    returnType = "numericVector"
  )
  f_intExpr2dbl <- nFunction(
    function(x = integerVector()) {
      return(x + 1L)
    },
    returnType = "numericVector"
  )
  f_dbl2int <- nFunction(
    function(x = numericVector()) {
      return(x)
    },
    returnType = "integerVector"
  )
  f_dblScalar2int <- nFunction(
    function(x = numericScalar()) {
      return(x)
    },
    returnType = "integerScalar"
  )
  f_lgl2dbl <- nFunction(
    function(x = numericVector()) {
      return(x > 2)
    },
    returnType = "numericVector"
  )
  comp <- nCompile(f_int2dbl, f_intExpr2dbl, f_dbl2int, f_dblScalar2int, f_lgl2dbl)
  expect_identical(comp$f_int2dbl(1:4), c(1, 2, 3, 4))
  expect_identical(comp$f_intExpr2dbl(1:4), c(2, 3, 4, 5))
  expect_identical(comp$f_dbl2int(c(1.5, 2.9, -1.5)), c(1L, 2L, -1L))
  expect_identical(comp$f_dblScalar2int(2.7), 2L)
  expect_identical(comp$f_lgl2dbl(c(1, 2, 3, 4)), c(0, 0, 1, 1))
})

test_that("return matches dimensions by the flex rule", {
  f_mat2vec <- nFunction(
    function(x = numericMatrix()) {
      return(x)
    },
    returnType = "numericVector"
  )
  f_vec2mat <- nFunction(
    function(x = numericVector()) {
      return(x)
    },
    returnType = "numericMatrix"
  )
  f_vec2scalar <- nFunction(
    function(x = numericVector()) {
      return(x)
    },
    returnType = "numericScalar"
  )
  f_scalar2vec <- nFunction(
    function(x = numericScalar()) {
      return(x)
    },
    returnType = "numericVector"
  )
  f_intVec2dblScalar <- nFunction(
    function(x = integerVector()) {
      return(x)
    },
    returnType = "numericScalar"
  )
  comp <- nCompile(f_mat2vec, f_vec2mat, f_vec2scalar, f_scalar2vec, f_intVec2dblScalar)
  expect_identical(comp$f_mat2vec(matrix(1:4 + 0.5, nrow = 1)), 1:4 + 0.5)
  expect_identical(comp$f_mat2vec(matrix(1:4 + 0.5, ncol = 1)), 1:4 + 0.5)
  expect_error(comp$f_mat2vec(matrix(1:4 + 0.5, nrow = 2)))
  expect_identical(comp$f_vec2mat(c(1.5, 2.5, 3.5)), matrix(c(1.5, 2.5, 3.5), ncol = 1))
  expect_identical(comp$f_vec2scalar(2.5), 2.5)
  expect_error(comp$f_vec2scalar(c(2.5, 3.5)))
  expect_equal(comp$f_scalar2vec(2.5), 2.5)
  expect_identical(comp$f_intVec2dblScalar(3L), 3)
})

test_that("return() works for a void return type", {
  nc <- nClass(
    classname = "nc_void_return",
    Cpublic = list(
      v = "numericScalar",
      set_v = nFunction(
        function(x = numericScalar()) {
          v <<- 0
          if (x < 0) {
            return()
          }
          v <<- x
          return()
        }
      )
    )
  )
  Cnc <- nCompile(nc)
  obj <- Cnc$new()
  obj$set_v(-1)
  expect_equal(obj$v, 0)
  obj$set_v(3)
  expect_equal(obj$v, 3)
  rm(obj)
  gc()
})

test_that("return errors are trapped", {
  # return(x) in a void function
  f <- nFunction(
    function(x = numericScalar()) {
      return(x)
    }
  )
  expect_error(nCompile(f), "return type is void")
  # return() in a non-void function
  f <- nFunction(
    function(x = numericScalar()) {
      return()
    },
    returnType = "numericScalar"
  )
  expect_error(nCompile(f), "return type is not void")
  # no return() in a non-void function
  f <- nFunction(
    function(x = numericScalar()) {
      x + 1
    },
    returnType = "numericScalar"
  )
  expect_error(nCompile(f), "no return\\(\\) statement")
  # a non-integer literal returned as integer
  f <- nFunction(
    function(x = numericScalar()) {
      return(2.5)
    },
    returnType = "integerScalar"
  )
  expect_error(nCompile(f), "non-integer literal")
  # reaching the end of a non-void function
  f_maybe <- nFunction(
    function(x = numericScalar()) {
      if (x > 0) {
        return(x)
      }
    },
    returnType = "numericScalar"
  )
  cf <- nCompile(f_maybe)
  expect_equal(cf(2), 2)
  expect_error(cf(-1), "reached its end without a return\\(\\) statement")
})
