test_that("two-parameter LMOM fits recover exponential parameters", {
  skip_if_not_installed("lmomco")
  p <- seq(1 / 2001, 2000 / 2001, length.out = 2000)
  x <- stats::qexp(p, rate = 1.7)
  fit <- FitVerse:::.lmom_exponential(x, lmomco::lmoms(x, nmom = 5), length(x))
  expect_equal(unname(fit$params["rate"]), 1.7, tolerance = 0.01)
})

test_that("two-parameter LMOM Log-Normal fixes location at zero", {
  skip_if_not_installed("lmomco")
  p <- seq(1 / 2001, 2000 / 2001, length.out = 2000)
  x <- stats::qlnorm(p, meanlog = 0.3, sdlog = 0.6)
  fit <- FitVerse:::.lmom_lognormal(x, lmomco::lmoms(x, nmom = 5), length(x))
  expect_equal(unname(fit$params["meanlog"]), 0.3, tolerance = 0.01)
  expect_equal(unname(fit$params["sdlog"]), 0.6, tolerance = 0.01)
})

test_that("two-parameter LMOM Weibull fixes location at zero", {
  skip_if_not_installed("lmomco")
  p <- seq(1 / 2001, 2000 / 2001, length.out = 2000)
  x <- stats::qweibull(p, shape = 1.5, scale = 2.4)
  fit <- FitVerse:::.lmom_weibull(x, lmomco::lmoms(x, nmom = 5), length(x))
  expect_equal(unname(fit$params["shape"]), 1.5, tolerance = 0.02)
  expect_equal(unname(fit$params["scale"]), 2.4, tolerance = 0.02)
})
