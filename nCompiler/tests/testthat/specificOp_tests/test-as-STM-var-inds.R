# Tests for blockRef (StridedTensorMap) member fields bound to a block of
# another object's field by rebind_STM_from_var_inds, including its flex mode, and for
# as() (nAs) used on such fields.
#
# rebind_STM_from_var_inds(target, obj, var, inds, subtract_ones, flex):
# inds has one row per dimension of obj's field var, giving [start, stop];
# NA in the stop column indexes a single element (dropping that dimension).
# Without flex, the kept dimensions must equal the target's nDim. With flex,
# they are matched to it by the flex rule (adding or dropping extents of 1).
#
# These are compiled-only: the members are bound by nCpp code.

holder <- nClass(
  classname = "STM_var_inds_holder",
  Cpublic = list(
    x = "numericArray(nDim = 3)"
  )
)

user <- nClass(
  classname = "STM_var_inds_user",
  Cpublic = list(
    h = "STM_var_inds_holder",
    S1 = quote(double(1, isBlockRef = TRUE, interface = FALSE)),
    S2 = quote(double(2, isBlockRef = TRUE, interface = FALSE)),
    bind1 = nFunction(
      function(inds = "integerMatrix", flex = "logicalScalar") {
        nCpp('rebind_STM_from_var_inds(S1, h, "x", inds, true, flex)')
      }
    ),
    bind2 = nFunction(
      function(inds = "integerMatrix", flex = "logicalScalar") {
        nCpp('rebind_STM_from_var_inds(S2, h, "x", inds, true, flex)')
      }
    ),
    get1 = nFunction(function() {
      return(S1)
      returnType("numericVector")
    }),
    get2 = nFunction(function() {
      return(S2)
      returnType("numericMatrix")
    }),
    set1 = nFunction(function(v = "numericVector") {
      S1 <- v
    }),
    get1_asMatrix = nFunction(function() {
      ans <- as(S1, "numericMatrix")
      return(ans)
      returnType("numericMatrix")
    }),
    get2_asVector = nFunction(function() {
      ans <- as(S2, "numericVector")
      return(ans)
      returnType("numericVector")
    }),
    set2_asVector = nFunction(function(v = "numericVector") {
      as(S2, "numericVector") <- v
    }),
    get1_asScalar = nFunction(function() {
      ans <- as(S1, "numericScalar")
      return(ans)
      returnType("numericScalar")
    }),
    set1_asScalar = nFunction(function(v = "numericScalar") {
      as(S1, "numericScalar") <- v
    }),
    get1_asInteger = nFunction(function() {
      ans <- as(S1, "integerVector")
      return(ans)
      returnType("integerVector")
    }),
    set1_asInteger = nFunction(function(v = "integerVector") {
      as(S1, "integerVector") <- v
    })
  )
)

# inds matrix from a list of per-dimension entries: a single number gives
# [i, NA] (dropped), a length-2 vector gives [start, stop] (kept).
make_inds <- function(...) {
  rows <- lapply(list(...), function(r) if (length(r) == 1) c(r, NA) else r)
  matrix(as.integer(unlist(rows)), ncol = 2, byrow = TRUE)
}

x_init <- array(as.numeric(1:24), dim = c(2, 3, 4))

for (package in c(FALSE, TRUE)) {
  comp <- nCompile(holder, user, package = package)
  new_pair <- function() {
    h <- comp$holder$new()
    h$x <- x_init
    u <- comp$user$new()
    u$h <- h
    list(h = h, u = u)
  }
  mode <- if (package) "pkg" else "non_pkg"

  test_that(paste0("rebind_STM_from_var_inds without flex keeps its exact check (", mode, ")"), {
    p <- new_pair()
    p$u$bind1(make_inds(2, c(2, 3), 3), FALSE)
    expect_equal(p$u$get1(), x_init[2, 2:3, 3])
    # 3 kept dimensions for a 1D target is an error without flex,
    # even when the extra extents are 1.
    expect_error(p$u$bind1(make_inds(c(2, 2), c(1, 3), c(4, 4)), FALSE))
    rm(p)
    gc()
  })

  test_that(paste0("rebind_STM_from_var_inds with flex drops and adds extents of 1 (", mode, ")"), {
    p <- new_pair()
    # Kept extents (1, 3, 1) matched to 1D.
    p$u$bind1(make_inds(c(2, 2), c(1, 3), c(4, 4)), TRUE)
    expect_equal(p$u$get1(), x_init[2, 1:3, 4])
    # A strided block (a row of each slice) is fine.
    p$u$bind1(make_inds(1, 2, c(1, 4)), TRUE)
    expect_equal(p$u$get1(), x_init[1, 2, 1:4])
    # One kept extent (4) matched to 2D: 4 x 1.
    p$u$bind2(make_inds(2, 3, c(1, 4)), TRUE)
    expect_equal(p$u$get2(), matrix(x_init[2, 3, 1:4], ncol = 1))
    # The whole field (0-row inds) can't be matched to 1D.
    expect_error(p$u$bind1(matrix(integer(), ncol = 2), TRUE))
    # Kept extents (2, 3) can't be matched to 1D.
    expect_error(p$u$bind1(make_inds(c(1, 2), c(1, 3), 1), TRUE))
    rm(p)
    gc()
  })

  test_that(paste0("writing through a flex-bound field changes the source (", mode, ")"), {
    p <- new_pair()
    p$u$bind1(make_inds(c(2, 2), c(1, 3), c(4, 4)), TRUE)
    p$u$set1(c(-1, -2, -3))
    expected <- x_init
    expected[2, 1:3, 4] <- c(-1, -2, -3)
    expect_equal(p$h$x, expected)
    rm(p)
    gc()
  })

  test_that(paste0("as() on a blockRef field changes nDim, RHS and LHS (", mode, ")"), {
    p <- new_pair()
    p$u$bind1(make_inds(1, 2, c(1, 4)), FALSE)
    expect_equal(p$u$get1_asMatrix(), matrix(x_init[1, 2, 1:4], ncol = 1))
    p$u$bind2(make_inds(2, c(1, 3), c(2, 2)), FALSE) # 3 x 1
    expect_equal(p$u$get2_asVector(), x_init[2, 1:3, 2])
    p$u$set2_asVector(c(-4, -5, -6))
    expected <- x_init
    expected[2, 1:3, 2] <- c(-4, -5, -6)
    expect_equal(p$h$x, expected)
    rm(p)
    gc()
  })

  test_that(paste0("as() to a scalar from a blockRef field (", mode, ")"), {
    p <- new_pair()
    p$u$bind1(make_inds(2, c(3, 3), 4), FALSE) # one element, not at the start of x
    expect_equal(p$u$get1_asScalar(), x_init[2, 3, 4])
    p$u$set1_asScalar(-7)
    expect_equal(p$h$x[2, 3, 4], -7)
    expect_equal(p$h$x[-24], x_init[-24])
    p$u$bind1(make_inds(2, c(2, 3), 4), FALSE) # two elements
    expect_error(p$u$get1_asScalar())
    rm(p)
    gc()
  })

  test_that(paste0("as() to another scalar type from a blockRef field (", mode, ")"), {
    p <- new_pair()
    p$u$bind1(make_inds(1, c(1, 3), 2), FALSE)
    expect_identical(p$u$get1_asInteger(), as.integer(x_init[1, 1:3, 2]))
    p$u$set1_asInteger(c(100L, 200L, 300L))
    expected <- x_init
    expected[1, 1:3, 2] <- c(100, 200, 300)
    expect_equal(p$h$x, expected)
    rm(p)
    gc()
  })

  rm(comp)
  gc()
}
