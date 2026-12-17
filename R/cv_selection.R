# Repeated K-fold predictive comparison. Folds are shared across every
# candidate, so pairwise comparisons use the same held-out observations.

# Maximum loss (in nats) charged to one held-out observation, on top of the
# log of the training standard deviation so that the cap does not depend on the
# measurement units. A held-out point with zero or non-finite density, a failed
# refit, or a loss above the cap is charged the cap instead of excluding the
# candidate. Excluding failures would favour families with a hard bound, because
# they would then be scored only on the samples where the bound happened to
# cover every held-out point.
CV_FLOOR_NATS <- 15

.fitverse_log_density <- function(x, fit) {
  d_fun <- tryCatch(.lookup_dpqr("d", fit$dist_key), error = function(e) NULL)
  if (is.null(d_fun)) return(rep(NA_real_, length(x)))
  args <- c(list(x = x), as.list(fit$params))
  ans <- tryCatch(do.call(d_fun, c(args, list(log = TRUE))),
                  error = function(e) NULL)
  if (is.null(ans)) {
    dens <- tryCatch(do.call(d_fun, args), error = function(e) NULL)
    if (is.null(dens)) return(rep(NA_real_, length(x)))
    ans <- suppressWarnings(log(dens))
  }
  as.numeric(ans)
}

.refit_candidate <- function(x, key, method) {
  tryCatch(switch(toupper(method),
    MLE = fit_mle(x, key),
    MOM = fit_mom(x, key),
    LMOM = fit_lmom(x, key),
    NULL
  ), error = function(e) NULL)
}

#' Repeated K-fold held-out negative log predictive scores
#' @param x Finite numeric sample.
#' @param fits Named full-sample fit list; determines candidates to score.
#' @param folds Number of folds.
#' @param repeats Number of random fold partitions.
#' @param seed Integer random seed.
#' @return Data frame with mean score, between-repeat SD, failures, and key.
#' @keywords internal
cross_validated_log_score <- function(x, fits, folds = 5L, repeats = 2L,
                                      seed = 1L, progress = NULL) {
  n <- length(x)
  if (length(folds) != 1L || !is.finite(folds) || folds != as.integer(folds))
    stop("cv_folds must be a single integer.", call. = FALSE)
  if (length(repeats) != 1L || !is.finite(repeats) || repeats != as.integer(repeats))
    stop("cv_repeats must be a single integer.", call. = FALSE)
  if (length(seed) != 1L || !is.finite(seed) || seed != as.integer(seed))
    stop("cv_seed must be a single finite integer.", call. = FALSE)
  folds <- as.integer(folds); repeats <- as.integer(repeats)
  if (length(folds) != 1L || is.na(folds) || folds < 2L || folds > n)
    stop("cv_folds must be an integer between 2 and the sample size.", call. = FALSE)
  if (length(repeats) != 1L || is.na(repeats) || repeats < 1L)
    stop("cv_repeats must be a positive integer.", call. = FALSE)
  candidates <- unique(vapply(fits, function(f) fit_list_key(f$dist_key, f$method), character(1)))
  by_key <- setNames(fits, vapply(fits, function(f) fit_list_key(f$dist_key, f$method), character(1)))
  scores <- matrix(NA_real_, nrow = length(candidates), ncol = repeats,
                   dimnames = list(candidates, NULL))
  failures <- integer(length(candidates)); names(failures) <- candidates
  old_kind <- RNGkind()
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv)
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  # Each candidate is refitted folds x repeats times, so use a shorter time
  # limit per refit than for a single fit. A refit that exceeds it counts as a
  # failure and is penalised. Change with options(FitVerse.cv_fit_timeout = ...).
  old_opts <- options(FitVerse.fit_timeout = suppressWarnings(
    as.numeric(getOption("FitVerse.cv_fit_timeout", 15))))
  on.exit(options(old_opts), add = TRUE)
  set.seed(as.integer(seed))
  for (r in seq_len(repeats)) {
    fold_id <- sample(rep(seq_len(folds), length.out = n))
    for (i in seq_along(candidates)) {
      full_fit <- by_key[[candidates[i]]]
      losses <- numeric(0)
      penalised <- FALSE
      for (k in seq_len(folds)) {
        test_idx <- which(fold_id == k)
        train <- x[-test_idx]
        sd_tr <- if (length(train) > 1L) stats::sd(train) else 0
        cap   <- log(max(sd_tr, 1e-8)) + CV_FLOOR_NATS
        loss  <- rep(cap, length(test_idx))
        if (length(train) >= 4L) {
          refit <- .refit_candidate(train, full_fit$dist_key, full_fit$method)
          if (!is.null(refit) && isTRUE(refit$converged)) {
            ld <- .fitverse_log_density(x[test_idx], refit)
            if (length(ld) == length(test_idx)) {
              loss <- -ld
              bad  <- !is.finite(loss) | loss > cap
              if (any(bad)) { loss[bad] <- cap; penalised <- TRUE }
            } else penalised <- TRUE
          } else penalised <- TRUE
        } else penalised <- TRUE
        if (identical(loss, rep(cap, length(test_idx)))) penalised <- TRUE
        losses <- c(losses, loss)
      }
      scores[i, r] <- mean(losses)
      if (penalised) failures[i] <- failures[i] + 1L
    }
    if (is.function(progress)) progress(r / repeats)
  }
  means <- apply(scores, 1L, function(z) if (all(is.finite(z))) mean(z) else NA_real_)
  sds <- apply(scores, 1L, function(z) if (all(is.finite(z)) && length(z) > 1L) stats::sd(z) else if (all(is.finite(z))) 0 else NA_real_)
  data.frame(FitKey = candidates, CV_LOG_SCORE = as.numeric(means),
             CV_SD = as.numeric(sds), CV_Failures = failures[candidates],
             stringsAsFactors = FALSE)
}
