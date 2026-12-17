# Reproducible benchmark for FitVerse estimator/model selection.
# Run from an installed package or a loaded FitVerse development session:
#   source("inst/benchmarks/cv_selection_benchmark.R")
#   result <- run_cv_selection_benchmark(reps = 10, seed = 20261212)
# The benchmark reports zero-density support failures and other scoring
# failures separately. It does not assume that cross-validation guarantees
# finite density on an independent future sample.

run_cv_selection_benchmark <- function(
    reps = 10L, sample_sizes = c(40L, 150L), test_n = 1000L,
    cv_folds = 5L, cv_repeats = 2L, seed = 20261212L,
    candidate_dists = c("normal", "lognormal", "gamma", "weibull",
                        "exponential", "logistic", "gev", "gpd"),
    verbose = TRUE) {
  if (!requireNamespace("FitVerse", quietly = TRUE))
    stop("Install FitVerse before running this benchmark.")
  scenarios <- list(
    Normal = list(r = function(n) stats::rnorm(n, 0, 1), key = "normal"),
    LogNormal = list(r = function(n) stats::rlnorm(n, 0.2, 0.7), key = "lognormal"),
    Gamma = list(r = function(n) stats::rgamma(n, shape = 2, rate = 1), key = "gamma"),
    Weibull = list(r = function(n) stats::rweibull(n, shape = 1.5, scale = 1), key = "weibull"),
    Exponential = list(r = function(n) stats::rexp(n, rate = 1), key = "exponential")
  )
  modes <- list(
    AIC_MLE = list(method = "MLE", criterion = "AIC"),
    CV_MLE = list(method = "MLE", criterion = "CV_LOG_SCORE"),
    CV_AllMethods = list(method = c("MLE", "MOM", "LMOM"), criterion = "CV_LOG_SCORE")
  )
  set.seed(seed)
  out <- vector("list", length(scenarios) * length(sample_sizes) * reps * length(modes))
  z <- 0L
  for (scenario_name in names(scenarios)) {
    sc <- scenarios[[scenario_name]]
    for (n in sample_sizes) for (b in seq_len(reps)) {
      x <- sc$r(n)
      test <- sc$r(test_n)
      for (mode_name in names(modes)) {
        md <- modes[[mode_name]]
        if (verbose) message(scenario_name, ", n=", n, ", replicate=", b,
                             ", strategy=", mode_name)
        fit <- tryCatch(FitVerse::fitverse(
          x, dists = candidate_dists, method = md$method,
          criterion = md$criterion, cv_folds = cv_folds,
          cv_repeats = cv_repeats, cv_seed = seed + b,
          plot = FALSE, verbose = FALSE
        ), error = function(e) NULL)
        z <- z + 1L
        if (is.null(fit)) {
          out[[z]] <- data.frame(scenario = scenario_name, n = n,
            replicate = b, strategy = mode_name, selected = NA_character_,
            selected_method = NA_character_, correct_family = NA,
            test_nll = Inf, zero_test_density = TRUE,
            test_score_failure = TRUE, stringsAsFactors = FALSE)
          next
        }
        bf <- fit$best_fit
        density <- tryCatch(FitVerse::dfitverse(test, fit),
                            error = function(e) rep(NA_real_, length(test)))
        zero_density <- length(density) != length(test) || any(density == 0, na.rm = TRUE)
        score_failure <- length(density) != length(test) || any(!is.finite(density)) || any(density < 0, na.rm = TRUE)
        test_nll <- if (score_failure || zero_density) Inf else -mean(log(density))
        out[[z]] <- data.frame(
          scenario = scenario_name, n = n, replicate = b,
          strategy = mode_name, selected = bf$dist_key,
          selected_method = bf$method,
          correct_family = identical(bf$dist_key, sc$key),
          test_nll = test_nll, zero_test_density = zero_density,
          test_score_failure = score_failure,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  raw <- do.call(rbind, out)
  groups <- split(raw, interaction(raw$scenario, raw$n, raw$strategy, drop = TRUE))
  summary <- do.call(rbind, lapply(groups, function(g) {
    finite <- is.finite(g$test_nll)
    data.frame(scenario = g$scenario[1], n = g$n[1], strategy = g$strategy[1],
      correct_selection_rate = if (all(is.na(g$correct_family))) NA_real_ else mean(g$correct_family, na.rm = TRUE),
      zero_test_density_rate = mean(g$zero_test_density, na.rm = TRUE),
      test_score_failure_rate = mean(g$test_score_failure, na.rm = TRUE),
      finite_test_n = sum(finite),
      mean_test_nll_given_finite = if (any(finite)) mean(g$test_nll[finite]) else NA_real_,
      stringsAsFactors = FALSE)
  }))
  list(raw = raw, summary = summary,
       settings = list(reps = reps, sample_sizes = sample_sizes,
                       test_n = test_n, cv_folds = cv_folds,
                       cv_repeats = cv_repeats, seed = seed,
                       candidate_dists = candidate_dists))
}
