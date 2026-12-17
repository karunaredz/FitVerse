# Model comparison and selection for FitVerse.
# Goodness-of-fit tests are diagnostics only; they are not ranking gates.

#' Summarise and rank fitted models
#'
#' AIC and BIC are available only for likelihood estimates (MLE). When the
#' requested criterion is CV_LOG_SCORE, candidates are ordered by repeated
#' K-fold held-out negative log predictive density. Lower values are preferred.
#' Goodness-of-fit test results remain in the table as diagnostics.
#' @param fits Named list of fit-result lists.
#' @param criterion AIC, BIC, or CV_LOG_SCORE.
#' @param cv_scores Optional data frame returned by cross_validated_log_score.
#' @return Ranked data frame.
#' @keywords internal
build_ranking_table <- function(fits, criterion = "AIC", cv_scores = NULL) {
  if (!length(fits)) stop("No successful fits to rank.", call. = FALSE)
  criterion <- toupper(criterion)
  if (!criterion %in% c("AIC", "BIC", "CV_LOG_SCORE"))
    stop("Unknown ranking criterion.", call. = FALSE)

  rows <- lapply(fits, function(f) {
    entry <- get_dist_entry(f$dist_key)
    is_mle <- identical(toupper(f$method), "MLE")
    data.frame(
      FitKey = fit_list_key(f$dist_key, f$method),
      dist_key = f$dist_key,
      Distribution = entry$display_name,
      Method = toupper(f$method),
      N_params = f$n_params,
      LogLik = if (is.finite(f$loglik)) f$loglik else NA_real_,
      AIC = if (is_mle && is.finite(f$aic)) f$aic else NA_real_,
      BIC = if (is_mle && is.finite(f$bic)) f$bic else NA_real_,
      KS_p = get_ks_pvalue(f), AD_p = get_ad_pvalue(f),
      ChiSq_p = get_chisq_pvalue(f),
      Converged = isTRUE(f$converged),
      stringsAsFactors = FALSE
    )
  })
  tbl <- do.call(rbind, rows)
  rownames(tbl) <- NULL
  tbl$CV_LOG_SCORE <- NA_real_
  tbl$CV_SD <- NA_real_
  tbl$CV_Failures <- NA_integer_
  tbl$Eligible <- tbl$Converged & is.finite(tbl$LogLik)
  tbl$Exclusion <- ifelse(tbl$Eligible, "", "fit failed or did not converge")

  if (criterion == "CV_LOG_SCORE") {
    if (is.null(cv_scores) || !nrow(cv_scores))
      stop("CV_LOG_SCORE requires cross-validation scores.", call. = FALSE)
    idx <- match(tbl$FitKey, cv_scores$FitKey)
    tbl$CV_LOG_SCORE <- cv_scores$CV_LOG_SCORE[idx]
    tbl$CV_SD <- cv_scores$CV_SD[idx]
    tbl$CV_Failures <- cv_scores$CV_Failures[idx]
    cv_ok <- is.finite(tbl$CV_LOG_SCORE)
    tbl$Eligible <- tbl$Eligible & cv_ok
    tbl$Exclusion[!cv_ok] <- "CV score is unavailable"
    tbl$SelectionScore <- tbl$CV_LOG_SCORE
  } else {
    if (any(tbl$Method != "MLE"))
      stop("AIC and BIC ranking requires MLE fits only. Use criterion = 'CV_LOG_SCORE' to compare estimators.", call. = FALSE)
    tbl$SelectionScore <- tbl[[criterion]]
    tbl$Eligible <- tbl$Eligible & is.finite(tbl$SelectionScore)
    tbl$Exclusion[!is.finite(tbl$SelectionScore)] <- paste(criterion, "is unavailable")
  }

  if (!any(tbl$Eligible))
    stop("No eligible fits remain under the selected criterion.", call. = FALSE)
  tbl <- tbl[order(!tbl$Eligible, tbl$SelectionScore, tbl$Distribution,
                   tbl$Method, na.last = TRUE), , drop = FALSE]
  tbl$Rank <- NA_integer_
  tbl$Rank[tbl$Eligible] <- seq_len(sum(tbl$Eligible))
  delta_from_best <- function(values) {
    valid <- tbl$Eligible & is.finite(values)
    if (!any(valid)) return(rep(NA_real_, length(values)))
    values - min(values[valid])
  }
  tbl$Delta_AIC <- if (criterion %in% c("AIC", "BIC")) delta_from_best(tbl$AIC) else NA_real_
  tbl$Delta_BIC <- if (criterion %in% c("AIC", "BIC")) delta_from_best(tbl$BIC) else NA_real_
  tbl$SelectionScore <- NULL
  tbl[, c("Rank", "Distribution", "Method", "N_params", "LogLik",
          "AIC", "Delta_AIC", "BIC", "Delta_BIC", "CV_LOG_SCORE", "CV_SD",
          "CV_Failures", "KS_p", "AD_p", "ChiSq_p", "Converged", "Eligible",
          "Exclusion", "dist_key", "FitKey"), drop = FALSE]
}

#' Select the first eligible fit in a ranking table
#' @keywords internal
select_best_fit <- function(ranking, fits) {
  row <- ranking[which(ranking$Eligible)[1], , drop = FALSE]
  fit <- fits[[row$FitKey]]
  if (!is.null(fit)) return(fit)
  for (f in fits) if (fit_list_key(f$dist_key, f$method) == row$FitKey) return(f)
  stop("The selected fit could not be matched to its fit result.", call. = FALSE)
}

#' Create a unique key for a fit result
#' @keywords internal
fit_list_key <- function(dist_key, method) paste0(dist_key, "_", toupper(method))
