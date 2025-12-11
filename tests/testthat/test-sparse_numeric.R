test_that("coercion numeric <-> sparse_numeric works", {
  x <- c(0, 3, 0, 5, 0)
  sx <- as(x, "sparse_numeric")
  expect_s4_class(sx, "sparse_numeric")
  back <- as(sx, "numeric")
  expect_equal(back, x)
})

test_that("length method is correct", {
  x <- c(1, 0, 2, 0, 0, 3)
  sx <- as(x, "sparse_numeric")
  expect_equal(length(sx), length(x))
})

test_that("mean matches base mean", {
  x <- c(0, 3, 0, 5, 0, -1)
  sx <- as(x, "sparse_numeric")
  expect_equal(mean(sx), mean(x))
})

test_that("norm matches dense sqrt(sum(x^2))", {
  x <- c(0, 3, 0, 5, 0, -1)
  sx <- as(x, "sparse_numeric")
  expect_equal(norm(sx), sqrt(sum(x^2)))
})

test_that("standardize returns mean 0, sd 1", {
  x <- c(0, 3, 0, 5, 0, -1)
  sx <- as(x, "sparse_numeric")
  sz <- standardize(sx)
  z <- as(sz, "numeric")
  expect_equal(mean(z), 0, tolerance = 1e-8)
  expect_equal(sd(z), 1, tolerance = 1e-8)
})

test_that("addition matches dense version", {
  x <- c(0, 3, 0, 5)
  y <- c(1, 0, -2, 0)
  sx <- as(x, "sparse_numeric")
  sy <- as(y, "sparse_numeric")
  expect_equal(as(sx + sy, "numeric"), x + y)
})

test_that("subtraction matches dense version", {
  x <- c(0, 3, 0, 5)
  y <- c(1, 0, -2, 0)
  sx <- as(x, "sparse_numeric")
  sy <- as(y, "sparse_numeric")
  expect_equal(as(sx - sy, "numeric"), x - y)
})

test_that("multiplication matches dense version", {
  x <- c(0, 3, 0, 5)
  y <- c(1, 0, -2, 4)
  sx <- as(x, "sparse_numeric")
  sy <- as(y, "sparse_numeric")
  expect_equal(as(sx * sy, "numeric"), x * y)
})

test_that("crossproduct matches dense sum(x*y)", {
  x <- c(0, 3, 0, 5)
  y <- c(1, 0, -2, 4)
  sx <- as(x, "sparse_numeric")
  sy <- as(y, "sparse_numeric")
  expect_equal(sparse_crossprod(sx, sy), sum(x * y))
})
