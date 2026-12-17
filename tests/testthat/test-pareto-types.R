test_that("historical pareto key is Lomax with matching moments", {
  x <- c(0.1, 0.5, 1, 2, 8, 20)
  expect_equal(FitVerse:::.lookup_dpqr("d", "pareto")(x, shape = 3, scale = 2),
               FitVerse:::dlomax(x, alpha = 3, lambda = 2))
  x <- c(0.01, 0.02, 0.05, 0.1, 0.2, 1, 12)
  a <- FitVerse:::fit_mom(x, "pareto")
  b <- FitVerse:::fit_mom(x, "lomax")
  expect_false(is.null(a))
  expect_false(is.null(b))
  expect_equal(unname(a$params), unname(b$params))
  expect_equal(a$loglik, b$loglik)
})

test_that("Pareto I has an estimated endpoint and proper likelihood", {
  x <- c(2, 3, 4, 9)
  f <- FitVerse:::fit_mle(x, "pareto1")
  expect_equal(unname(f$params["min"]), min(x))
  expect_equal(unname(f$params["shape"]), length(x) / sum(log(x / min(x))))
  d <- FitVerse:::.lookup_dpqr("d", "pareto1")
  expect_equal(d(c(1, 2), shape = 3, min = 2), c(0, 1.5))
  expect_equal(f$loglik, sum(d(x, shape = f$params["shape"],
                                  min = f$params["min"], log = TRUE)))
  p <- FitVerse:::.lookup_dpqr("p", "pareto1")
  q <- FitVerse:::.lookup_dpqr("q", "pareto1")
  expect_equal(p(q(c(.1, .5, .9), shape = 3, min = 2), shape = 3, min = 2),
               c(.1, .5, .9))
  expect_null(FitVerse:::fit_mle(c(2, 2), "pareto1"))
})

test_that("held-out values below the fitted Pareto I endpoint are penalised in CV", {
  x <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10)
  f <- FitVerse:::fit_mle(x, "pareto1")
  cv <- FitVerse:::cross_validated_log_score(x, list(f), folds = 5L, repeats = 2L, seed = 42L)
  expect_true(is.finite(cv$CV_LOG_SCORE))
  expect_equal(cv$CV_Failures, 2L)
  # The penalty makes the score much worse than a fit that covers the data.
  g <- FitVerse:::fit_mle(x, "gamma")
  cv2 <- FitVerse:::cross_validated_log_score(x, list(g), folds = 5L, repeats = 2L, seed = 42L)
  expect_gt(cv$CV_LOG_SCORE, cv2$CV_LOG_SCORE)
})
