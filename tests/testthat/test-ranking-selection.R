test_that("AIC and BIC ranking is restricted to MLE fits", {
  mle <- list(dist_key = "normal", method = "MLE", n_params = 2L,
              loglik = -10, aic = 24, bic = 25, converged = TRUE)
  mom <- list(dist_key = "normal", method = "MOM", n_params = 2L,
              loglik = -11, aic = 26, bic = 27, converged = TRUE)
  expect_error(build_ranking_table(list(normal_MLE = mle, normal_MOM = mom),
                                   criterion = "AIC"), "MLE fits only")
})

test_that("CV score ranks estimator candidates and leaves non-MLE AIC blank", {
  mle <- list(dist_key = "normal", method = "MLE", n_params = 2L,
              loglik = -10, aic = 24, bic = 25, converged = TRUE)
  mom <- list(dist_key = "normal", method = "MOM", n_params = 2L,
              loglik = -11, aic = 26, bic = 27, converged = TRUE)
  fits <- list(normal_MLE = mle, normal_MOM = mom)
  cv <- data.frame(FitKey = c("normal_MLE", "normal_MOM"),
                   CV_LOG_SCORE = c(1.4, 1.2), CV_SD = c(0.1, 0.2),
                   CV_Failures = c(0L, 0L))
  tbl <- build_ranking_table(fits, "CV_LOG_SCORE", cv)
  expect_identical(tbl$Method[1], "MOM")
  expect_true(is.na(tbl$AIC[tbl$Method == "MOM"]))
  expect_true(all(tbl$Eligible))
  expect_true(all(diff(tbl$CV_LOG_SCORE) >= 0))
})

test_that("a candidate without a CV score is explicitly ineligible", {
  mle <- list(dist_key = "normal", method = "MLE", n_params = 2L,
              loglik = -10, aic = 24, bic = 25, converged = TRUE)
  mom <- list(dist_key = "normal", method = "MOM", n_params = 2L,
              loglik = -11, aic = 26, bic = 27, converged = TRUE)
  fits <- list(normal_MLE = mle, normal_MOM = mom)
  cv <- data.frame(FitKey = c("normal_MLE", "normal_MOM"),
                   CV_LOG_SCORE = c(1.4, NA_real_), CV_SD = c(0.1, NA_real_),
                   CV_Failures = c(0L, 1L))
  tbl <- build_ranking_table(fits, "CV_LOG_SCORE", cv)
  expect_true(tbl$Eligible[tbl$Method == "MLE"])
  expect_false(tbl$Eligible[tbl$Method == "MOM"])
  expect_match(tbl$Exclusion[tbl$Method == "MOM"], "unavailable")
})

test_that("non-MLE runs default to CV and do not expose information criteria", {
  set.seed(19)
  fit <- fitverse(stats::rnorm(60), dists = "normal", method = "MOM",
                  cv_folds = 5, cv_repeats = 1, plot = FALSE, verbose = FALSE)
  expect_identical(fit$criterion, "CV_LOG_SCORE")
  expect_true(is.finite(fit$ranking$CV_LOG_SCORE[1]))
  expect_true(all(is.na(fit$ranking$AIC)))
  expect_error(AIC(fit), "maximum-likelihood")
})

test_that("CV charges failures a penalty instead of excluding the candidate", {
  set.seed(42)
  x <- rnorm(200, 10, 3)
  fits <- list(fit_mle(x, "normal"), fit_mle(x, "uniform"))
  cv <- cross_validated_log_score(x, fits, folds = 5L, repeats = 1L, seed = 1L)
  expect_true(all(is.finite(cv$CV_LOG_SCORE)))
  nrm <- cv$CV_LOG_SCORE[grepl("^normal", cv$FitKey)]
  uni <- cv$CV_LOG_SCORE[grepl("^uniform", cv$FitKey)]
  expect_lt(nrm, uni)
  expect_gt(cv$CV_Failures[grepl("^uniform", cv$FitKey)], 0L)
})
