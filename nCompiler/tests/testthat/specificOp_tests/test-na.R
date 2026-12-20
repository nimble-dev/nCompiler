test_that("is_na and is_nan work", {
  nf <- nFunction(
    fun = function(x = "numericVector") {
      result <- is_na(x)
      return(result)
    }, returnType = "logicalVector"
  )
  cnf <- nCompile(nf)
  x <- c(1.5, NA, 2, NA, NaN, 1.5)
  expect_identical(is.na(x), nf(x))
  expect_identical(is.na(x), cnf(x))

  nf <- nFunction(
    fun = function(x = "numericMatrix") {
      result <- is_na(x)
      return(result)
    }, returnType = "logicalMatrix"
  )
  cnf <- nCompile(nf)
  x2 <- matrix(rnorm(4), 2)
  x2[1, 1] <- x2[2, 2] <- NA
  expect_identical(is.na(x2), nf(x2))
  expect_identical(is.na(x2), cnf(x2))

  nf <- nFunction(
    fun = function(x = "numericVector") {
      result <- is_nan(x)
      return(result)
    }, returnType = "logicalVector"
  )
  cnf <- nCompile(nf)
  expect_identical(is.nan(x), nf(x))
  expect_identical(is.nan(x), cnf(x))

  nf <- nFunction(
    fun = function(x = "numericVector") {
      result <- is.na(x)
      return(result)
    }, returnType = "logicalVector"
  )
  cnf <- nCompile(nf)
  expect_identical(is.na(x), nf(x))
  expect_identical(is.na(x), cnf(x))

  nf <- nFunction(
    fun = function(x = "integerVector") {
      result <- is_na(x)
      return(result)
    }, returnType = "logicalVector"
  )
  cnf <- nCompile(nf)
  x <- c(1L, NA, 3L)
  expect_identical(is.na(x), nf(x))
  expect_identical(is.na(x), cnf(x))

  nf <- nFunction(
    fun = function(x = "logicalVector") {
      result <- is_na(x)
      return(result)
    }, returnType = "logicalVector"
  )
  cnf <- nCompile(nf)
  x <- c(TRUE, NA, FALSE)
  expect_identical(is.na(x), nf(x))
  expect_error(expect_identical(is.na(x), cnf(x))) # BUG; see PR 236.
})


test_that("any_na and any_nan work", {
  nf <- nFunction(
    fun = function(x = "numericVector") {
      result <- any_na(x)
      return(result)
    }, returnType = "logicalScalar"
  )
  cnf <- nCompile(nf)
  x <- c(1.5, NA, 2, NA, NaN, 1.5)
  expect_identical(any(is.na(x)), nf(x))
  expect_identical(any(is.na(x)), cnf(x))
  y <- c(1.5, NaN)
  expect_identical(any(is.na(y)), nf(y))
  expect_identical(any(is.na(y)), cnf(y))
  w <- c(1.5, NA)
  expect_identical(any(is.na(w)), nf(w))
  expect_identical(any(is.na(w)), cnf(w))
  z <- c(1.5, 2.5)
  expect_identical(any(is.na(z)), nf(z))
  expect_identical(any(is.na(z)), cnf(z))

  nf <- nFunction(
    fun = function(x = "numericVector", y = "numericVector") {
      result <- any_na(x + y)
      return(result)
    }, returnType = "logicalScalar"
  )
  cnf <- nCompile(nf)
  x <- c(1.5, NA, 2)
  y <- c(1.0, 1.5, 2.0)
  expect_identical(any(is.na(x + y)), nf(x, y))
  expect_identical(any(is.na(x + y)), cnf(x, y))

  nf <- nFunction(
    fun = function(x = "numericVector") {
      result <- any_nan(x)
      return(result)
    }, returnType = "logicalScalar"
  )
  cnf <- nCompile(nf)

  expect_identical(any(is.nan(x)), nf(x))
  expect_identical(any(is.nan(x)), cnf(x))
  expect_identical(any(is.nan(y)), nf(y))
  expect_identical(any(is.nan(y)), cnf(y))
  expect_identical(any(is.nan(w)), nf(w))
  expect_identical(any(is.nan(w)), cnf(w))
  expect_identical(any(is.nan(z)), nf(z))
  expect_identical(any(is.nan(z)), cnf(z))

  nf <- nFunction(
    fun = function(x = "integerVector") {
      result <- any_na(x)
      return(result)
    }, returnType = "logicalScalar"
  )
  cnf <- nCompile(nf)
  x <- c(1L, NA)
  expect_identical(cnf(x), TRUE)

  nf <- nFunction(
    fun = function(x = "logicalVector") {
      result <- any_na(x)
      return(result)
    }, returnType = "logicalScalar"
  )
  cnf <- nCompile(nf)
  x <- c(TRUE, NA)
  expect_error(expect_identical(cnf(x), TRUE)) # BUG; see PR 236.
})

test_that("NA/NaN literals work in DSL code", {
  nfr <- nFunction(
    fun = function(result = "numericVector") {
      result[1] <- NA # not numeric when processed by nCompiler
      result[2] <- NaN
      result[3] <- NA_real_
      return(result)
    }, returnType = "numericVector"
  )

  nfi <- nFunction(
    fun = function(result = "integerVector") {
      result[1] <- NA # not numeric when processed by nCompiler
      result[2] <- NaN
      result[3] <- NA_real_
      return(result)
    }, returnType = "integerVector"
  )

  nfl <- nFunction(
    fun = function(result = "logicalVector") {
      result[1] <- NA # not numeric when processed by nCompiler
      result[2] <- NaN
      result[3] <- NA_real_
      return(result)
    }, returnType = "logicalVector"
  )

  objs <- nCompile(nfr, nfi, nfl)

  x <- rep(4, 4)
  expect_identical(objs$nfr(x), c(NA_real_, NaN, NA_real_, 4.0))

  x <- 1:4
  expect_identical(objs$nfi(x), c(NA_integer_, 0L, NA_integer_, 4L)) # No NaN in int type.

  x <- rep(FALSE, 4)
  expect_identical(objs$nfl(x), c(TRUE, TRUE, TRUE, FALSE)) # As in nimble, we don't handle NA or NaN for logical.
})
