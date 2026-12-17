# FitVerse 1.1-0

* Clarified that `pareto` is a Lomax (Pareto II) alias, corrected its moment estimator, and added `pareto1` for Pareto I with an estimated endpoint.


## Model comparison

* Replaced the previous GoF-tier ranking rule. KS, Anderson-Darling,
  chi-squared, and other available diagnostics are displayed but do not
  reorder candidate models or act as pass/fail selection gates.
* AIC and BIC comparisons are restricted to maximum-likelihood fits.
  MOM and L-moment estimates are no longer presented as AIC/BIC competitors.
* Added repeated K-fold held-out negative log predictive density
  (`CV_LOG_SCORE`) for comparisons involving MOM or L-moments. The default is
  AIC for MLE-only runs and cross-validation when a non-MLE estimator is
  included. The same folds are used for every candidate. A held-out point with
  zero or non-finite density, or a fold whose refit fails, is charged a fixed
  maximum loss (15 nats plus the log of the training standard deviation)
  instead of excluding the candidate. Excluding such candidates favoured
  families with a hard bound, which then won on the samples where the bound
  happened to cover every held-out value.
* Added `cv_folds`, `cv_repeats`, and `cv_seed` controls and exposed predictive
  score, repeat-to-repeat variation, failures, and eligibility in ranking
  outputs. AIC/BIC fields are blank for non-MLE rows.
* `AIC()` and `BIC()` now give a clear error when the selected fit is not MLE.
* Grouped observations continue to be ranked using the grouped-likelihood
  MLE. MOM/L-moment fits, when requested, are retained as sensitivity fits and
  are not assigned a grouped-likelihood AIC rank.
* The Shiny app now defaults to MLE and switches to held-out log score when a
  non-MLE method is selected. Its ranking table separates the selection score
  from goodness-of-fit diagnostics.
* Added an independently testable simulation benchmark that reports
  out-of-sample log score and support failures separately. Cross-validation
  is not a guarantee against support failures on future data; such failures
  are counted explicitly by the benchmark.


## Provenance and estimator correction

* Corrected two-parameter L-moment fits for Exponential, Log-Normal, and Weibull so they match FitVerse's registered parameterisations; added deterministic parameter-recovery tests.
* Removed bundled sample CSVs whose external provenance was not documented. Updated the dataset help, vignette, and Shiny app; retained sourced Danish fire and concrete examples.


## Provenance and L-moment corrections

* Corrected two-parameter LMOM fits for Exponential, Log-Normal, and Weibull to match the families in the FitVerse registry. Added deterministic parameter-recovery tests.
* Removed example CSV files without documented provenance. Updated the package help, vignette, and Shiny app; retained documented Danish fire and concrete data.


## Shiny application

* Fixed an error ("could not find function get_dist_entry") that appeared in the
  Overview tab when the app was launched from the installed package. The app now
  has access to the package's internal helper functions.
* The version shown in the app is read from the installed package.
* Updated the vignette description of the app pages and made the
  cross-validation example run when the vignette is built.

## Robustness

* Each distribution fit now has a time limit (60 seconds by default, set with
  `options(FitVerse.fit_timeout = ...)`). A fit that does not finish is skipped
  with a message instead of blocking the whole run. Refits inside
  cross-validation use a shorter limit (15 seconds, set with
  `options(FitVerse.cv_fit_timeout = ...)`).
* The Normal Inverse Gaussian and Generalised Hyperbolic MLE now use the
  built-in reparametrized optimizer by default. The `GeneralizedHyperbolic`
  fitters can stall on skewed data. Set `options(FitVerse.use_nigfit = TRUE)`
  to try them first.
* NIG and Generalised Hyperbolic fits that collapse to a spike (|beta| close to
  alpha, or a very large alpha) are now rejected. Their numerical CDF could
  stall the goodness-of-fit step.
* The MLE for Generalised Logistic, Kappa-4 and the other optimizer-based
  families (Kumaraswamy, Generalised Normal, Dagum, Johnson SU, Asymmetric
  Laplace) is now refined with Nelder-Mead after L-BFGS-B. Before, the
  optimizer could stop at its starting values, so the MLE equalled the
  L-moment estimate.
* The Pearson Type III and Log-Pearson Type III MLE use the same refinement.
  Before, a good Log-Pearson III fit could be reported as not converged and
  dropped from the ranking.
* Fixed the Generalised Pareto density and CDF: they were not zero below the
  location parameter when the shape was positive, so the density did not
  integrate to one. This favoured GPD fits by L-moments and moments in
  cross-validation.
* The L-moment fit of the Generalised Pareto now keeps the support over the data.
  If the three-parameter estimate puts the location above the sample minimum,
  the location is fixed just below the minimum and scale and shape are
  re-estimated by L-moments.
* The L-moment fit of the Wakeby distribution lowers the location parameter to
  just below the sample minimum when the estimate lies above it, because the
  density is zero below the location.
* Fixed the Wakeby density in the far upper tail. Observations beyond the
  precomputed quantile grid got a density of zero, which gave a loss of about
  690 nats for the largest values in cross-validation and goodness-of-fit.
* GB2 fits whose shape parameters run off to extreme values are rejected,
  because their likelihood is numerically meaningless.
