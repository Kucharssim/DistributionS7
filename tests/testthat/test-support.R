testthat::test_that("Basic support functionality works", {
  support <- Real(min=0, max=1)

  testthat::expect_equal(
    inside(support, c(-1, 0, 0.5, 1, 2)),
    c(FALSE, TRUE, TRUE, TRUE, FALSE)
  )

  testthat::expect_error(Real(min=1, max=0))
})

testthat::test_that("Constrain/unconstrain transforms work", {
  min <- -1
  support <- Real(min=min)
  v <- c(0, 1, 2)
  uv <- unconstrain(support, v)

  testthat::expect_equal(uv, log(v - min))
  testthat::expect_equal(constrain(support, uv), v)
  testthat::expect_equal(derivative(support, uv), exp(uv))

  max <- 5
  support <- Real(max=max)
  uv <- unconstrain(support, v)

  testthat::expect_equal(uv, log(max - v))
  testthat::expect_equal(constrain(support, uv), v)
  testthat::expect_equal(derivative(support, uv), -exp(uv))

  support <- Real(min=min, max=max)
  uv <- unconstrain(support, v)

  p <- (v - min) / (max - min)
  testthat::expect_equal(uv, log(p) - log1p(-p))
  testthat::expect_equal(constrain(support, uv), v)
  testthat::expect_equal(derivative(support, uv), (max - min) * p * (1-p))

})

testthat::test_that("Simplex constrain/unconstrain transforms work", {
  for (N in c(2, 3, 10)) {
    V <- sum_to_zero_basis(N)
    testthat::expect_equal(dim(V), c(N, N - 1))
    testthat::expect_equal(crossprod(V), diag(N - 1))
    testthat::expect_equal(colSums(V), rep(0, N - 1))

    support <- Simplex(N)
    x <- (1:N) / sum(1:N)
    y <- unconstrain(support, x)
    testthat::expect_length(y, N - 1)
    testthat::expect_equal(constrain(support, y), x)
    testthat::expect_true(inside(support, x))

    testthat::expect_equal(constrain(support, rep(0, N - 1)), rep(1 / N, N))

    y <- stats::rnorm(N - 1, sd = 3)
    x <- constrain(support, y)
    testthat::expect_true(inside(support, x))
    testthat::expect_equal(unconstrain(support, x), y)
  }

  testthat::expect_false(inside(Simplex(3), c(0.5, 0.5)))
  testthat::expect_false(inside(Simplex(3), c(0.5, 0.5, 0.5)))
  testthat::expect_error(Simplex(1))
  testthat::expect_error(Simplex(2.5))
})
