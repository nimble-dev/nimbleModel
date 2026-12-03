library(nimbleModel)
library(testthat)
library(nCompiler)

# model[[v]], model[[v, as = T]] and model[[v, flex = TRUE]] in R (uncompiled and
# compiled models), and the getVarIndsInfo helper that nimble2 also uses.

dbl_code <- nimbleCode({
  mu ~ dnorm(0, 1)
  for (i in 1:3) {
    for (j in 1:4) {
      beta[i, j] ~ dnorm(mu, 1)
    }
  }
  for (k in 1:5) {
    z[k] ~ dnorm(0, 1)
  }
})

make_dbl_inits <- function() {
  list(mu = 0.5, beta = matrix(as.numeric(1:12), 3), z = as.numeric(11:15))
}

test_that("getVarIndsInfo handles strings", {
  i1 <- getVarIndsInfo("beta")
  expect_identical(i1$varName, "beta")
  expect_identical(dim(i1$inds), c(0L, 2L))
  expect_true(is.integer(i1$inds))
  expect_identical(i1$nDim, NA_integer_)

  i2 <- getVarIndsInfo("beta[2:3, 4]")
  expect_identical(i2$inds, matrix(c(2L, 4L, 3L, NA), 2))
  expect_identical(i2$nDim, 1L)

  # option (b): a sequence keeps its dimension even with one element
  i3 <- getVarIndsInfo("beta[3:3, 2]")
  expect_identical(i3$inds, matrix(c(3L, 2L, 3L, NA), 2))
  expect_identical(i3$nDim, 1L)

  i4 <- getVarIndsInfo("beta[2, 3]")
  expect_identical(i4$nDim, 0L)

  i5 <- getVarIndsInfo("beta[, 2:3]")
  expect_identical(i5$inds, matrix(c(NA, 2L, NA, 3L), 2))
  expect_identical(i5$nDim, 2L)

  # a contiguous set of single indices is a sequence
  i6 <- getVarIndsInfo("z[c(2, 3, 4)]")
  expect_identical(i6$inds, matrix(c(2L, 4L), 1))

  expect_error(getVarIndsInfo("z[c(1, 3)]"), "values\\(\\)")
  expect_error(getVarIndsInfo(c("z", "mu")), "length 2")
  expect_error(getVarIndsInfo(list("z", "mu")), "values\\(\\)")
})

test_that("getVarIndsInfo handles varRanges and checks against a model", {
  inits <- make_dbl_inits()
  m <- nimbleModel(dbl_code, inits = inits)

  expect_identical(getVarIndsInfo("beta", m)$nDim, 2L)
  expect_identical(getVarIndsInfo("z", m)$nDim, 1L)

  vr <- varRangeClass$new("beta[2:3, 4]")
  expect_identical(getVarIndsInfo(vr, m), getVarIndsInfo("beta[2:3, 4]", m))
  expect_identical(getVarIndsInfo(varRangeClass$new("beta"), m)$nDim, 2L)
  expect_identical(getVarIndsInfo(varRangeClass$new("beta[3:3, 2]"))$nDim, 1L)

  expect_error(getVarIndsInfo(varRangeClass$new("z[c(1, 3)]")), "values\\(\\)")
  # rows of a multi-column index matrix are not a block
  expect_error(
    getVarIndsInfo(varRangeClass$new(quote(beta[matrix(c(1, 2, 1, 2), ncol = 2)]))),
    "values\\(\\)"
  )

  expect_error(getVarIndsInfo("nope[1]", m), "not a variable")
  expect_error(getVarIndsInfo("beta[1]", m), "2 dimension")
  expect_error(getVarIndsInfo("beta[1:4, 1]", m), "out of bounds")
})

check_double_bracket <- function(m, inits) {
  # plain names
  expect_equal(m[["beta"]], inits$beta)
  expect_equal(m[["mu"]], inits$mu)
  # blocks, dropping exactly the single-index dimensions
  expect_equal(m[["beta[2:3, 4]"]], inits$beta[2:3, 4])
  expect_equal(m[["beta[3:3, 2]"]], inits$beta[3, 2])
  expect_null(dim(m[["beta[3:3, 2]"]]))
  expect_equal(m[["beta[2:3, 2:3]"]], inits$beta[2:3, 2:3])
  expect_equal(m[["beta[, 2:3]"]], inits$beta[, 2:3])
  expect_equal(m[["beta[2, 3]"]], inits$beta[2, 3])
  expect_equal(m[[varRangeClass$new("beta[1:2, 3]")]], inits$beta[1:2, 3])
  expect_equal(m[[varRangeClass$new("z")]], inits$z)

  # as = T
  expect_equal(m[["beta[2:3, 4]", as = double(2)]], matrix(inits$beta[2:3, 4], ncol = 1))
  expect_equal(m[["beta[2, 2:3]", as = double(1)]], inits$beta[2, 2:3])
  expect_equal(m[["beta[3:3, 2:2]", as = double()]], inits$beta[3, 2])
  expect_identical(m[["z[2:3]", as = integer(1)]], c(12L, 13L))
  expect_error(m[["z[2:3]", as = double(1), flex = FALSE]], "flex = FALSE")

  # flex = TRUE
  expect_equal(m[["beta", flex = TRUE]], inits$beta)
  expect_error(m[["beta[1, 2]", flex = TRUE]], "as = T")
  expect_error(m[[varRangeClass$new("beta"), flex = TRUE]], "as = T")

  # assignment
  m[["beta[2:3, 4]"]] <- c(-1, -2)
  expect_equal(m$beta[2:3, 4], c(-1, -2))
  m[[varRangeClass$new("z[4:5]")]] <- c(-4, -5)
  expect_equal(m$z[4:5], c(-4, -5))
  m[["beta[1:1, 1:2]", as = double(1)]] <- c(-11, -12)
  expect_equal(m$beta[1, 1:2], c(-11, -12))
  # a 2 x 2 block cannot be viewed as 1D (flex rule)
  expect_error(m[["beta[1:2, 1:2]", as = double(1)]] <- c(-11, -12, -13, -14), "singleton")
  m[["z[1]", as = double(1)]] <- -21
  expect_equal(m$z[1], -21)
  m[["mu"]] <- 3
  expect_equal(m$mu, 3)
  m[["z", flex = TRUE]] <- as.numeric(1:5)
  expect_equal(m$z, as.numeric(1:5))
  m[["beta"]] <- inits$beta
  expect_equal(m$beta, inits$beta)
  expect_error(m[["beta[1, 1]", flex = TRUE]] <- 0, "as = T")
}

test_that("model[[v]] works for an uncompiled model", {
  inits <- make_dbl_inits()
  m <- nimbleModel(dbl_code, inits = inits)
  check_double_bracket(m, inits)
})

test_that("model[[v]] works in R for a compiled model", {
  inits <- make_dbl_inits()
  cm <- nimbleModel(dbl_code, inits = inits, compile = TRUE)
  check_double_bracket(cm, inits)
})
