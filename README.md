# FitVerse <img src="man/figures/logo.png" align="right" height="139" alt="FitVerse logo" />

<!-- badges: start -->
[![CRAN status](https://www.r-pkg.org/badges/version/FitVerse)](https://CRAN.R-project.org/package=FitVerse)
[![CRAN downloads](https://cranlogs.r-pkg.org/badges/grand-total/FitVerse)](https://CRAN.R-project.org/package=FitVerse)
[![License: GPL (>= 3)](https://img.shields.io/badge/license-GPL%20(%3E%3D%203)-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
<!-- badges: end -->

**Fit, rank and check 52 parametric distributions in one call.**

Is it gamma, log-normal or Weibull? Trying families one at a time is slow, and a histogram
only gets you so far. FitVerse fits every suitable family to your data, ranks the fits,
runs goodness-of-fit diagnostics and draws the plots. It then gives density, distribution,
quantile and random-number functions for the chosen fit, whatever the family.

## Installation

```r
# From CRAN
install.packages("FitVerse")

# Development version from GitHub
# install.packages("remotes")
remotes::install_github("karunaredz/FitVerse")
```

## Example

```r
library(FitVerse)

x <- as.numeric(precip)          # annual precipitation in 70 US cities
fit <- fitverse(x, xlab = "Annual precipitation (inches)")

ranking(fit)[1, c("Rank", "Distribution", "Method", "AIC")]
#>    Rank Distribution Method      AIC
#> 43    1        Dagum    MLE 564.7508

qfitverse(0.95, fit)             # 95th percentile of the fitted Dagum
#> [1] 54.82397
```

<p align="center"><img src="man/figures/README-fit.png" width="90%" alt="Histogram of precipitation with the best-fitting Dagum density, and its Q-Q plot" /></p>

Closely related families can be almost tied. Here the next four families are within two
AIC units of the Dagum, so treat the top few as a set and look at the diagnostic plots too.

## What it covers

**52 families in six groups:** symmetric (normal, logistic, Laplace, Student-t and more),
asymmetric (skew-normal, Johnson SU, asymmetric Laplace), right-skewed (log-normal,
gamma, Weibull, generalised gamma, Birnbaum-Saunders and many more), heavy-tailed (Burr
XII, Lomax, GB2, Dagum, Cauchy), extreme value (Gumbel, GEV, generalised Pareto, kappa,
Wakeby) and bounded (beta, uniform, triangular, PERT, Kumaraswamy).
`fitverse_distributions()` lists them all with the methods each supports.

**Three estimation methods:** maximum likelihood (51 families), method of moments (31)
and L-moments (15).

**Ranking that matches the estimator.** Maximum-likelihood fits are ranked by AIC or BIC.
When method-of-moments or L-moment fits are included, the fits are compared by repeated
K-fold cross-validation on the held-out log score, because AIC needs a likelihood.
Kolmogorov-Smirnov, Anderson-Darling, Cramer-von Mises and chi-squared p-values are
reported as diagnostics, not used to rank.

**Beyond the fit:**

| Function | Purpose |
|---|---|
| `dfitverse()`, `pfitverse()`, `qfitverse()`, `rfitverse()` | Density, CDF, quantiles and simulation for any fitted family |
| `bootstrap_ci()` | Bootstrap confidence intervals for parameters and return levels |
| `return_level()`, `ev_threshold()` | Return levels, and threshold choice for peaks over threshold |
| `lmrd()` | L-moment ratio diagram |
| `fitverse_grouped()` | Fitting when you only have a frequency table |
| `fitverse_censored()` | Fitting censored or truncated data |
| `fitverse_batch()` | Fitting every numeric column of a data frame |
| `generate_report()` | An HTML or PDF report of the analysis |
| `FitVerseApp()` | The Shiny app: upload data, fit, compare and download a report |

## A flood-frequency example

```r
set.seed(2026)
q <- evd::rgev(75, loc = 400, scale = 100, shape = 0.1)   # 75 annual maximum flows

ff <- fitverse(q, dists = c("gev", "gumbel", "pearson3", "glo"), method = "LMOM")
return_level(ff, return_periods = c(10, 50, 100))
#>   return_period exceedance_prob return_level
#> 1            10            0.10     622.6548
#> 2            50            0.02     754.8987
#> 3           100            0.01     805.5958
```

## Learn more

* The vignette: `vignette("fitverse-introduction", package = "FitVerse")`
* A full walk-through on the blog, with the distribution list and examples:
  [FitVerse 1.1-0: Parametric Distribution Fitting in R](https://karunaredz.github.io/blog/posts/fitverse-1.1-0/)

## Part of strataVerse

FitVerse is the distribution-fitting engine for the other packages in the collection.
clusta and multistrata use it when it is installed.

| | Package | What it does |
|---|---|---|
| <img src="https://raw.githubusercontent.com/karunaredz/FitVerse/main/man/figures/logo.png" height="60" alt="" /> | **FitVerse** | Fitting and ranking 52 distribution families |
| <img src="https://raw.githubusercontent.com/karunaredz/stratifyR/main/man/figures/logo.png" height="60" alt="" /> | [stratifyR](https://github.com/karunaredz/stratifyR) | Optimum stratification of one variable |
| <img src="https://raw.githubusercontent.com/karunaredz/multistrata/main/man/figures/logo.png" height="60" alt="" /> | [multistrata](https://github.com/karunaredz/multistrata) | Boundaries and allocation for several variables at once |
| <img src="https://raw.githubusercontent.com/karunaredz/clusta/main/man/figures/logo.png" height="60" alt="" /> | [clusta](https://github.com/karunaredz/clusta) | Dynamic-programming clustering, including S-MPDP |

See [strataVerse](https://github.com/karunaredz/strataVerse) for the collection.

## Citation

```r
citation("FitVerse")
```

## Authors

Karuna G. Reddy ([ORCID](https://orcid.org/0000-0002-9467-4668)) and M. G. M. Khan.
Bug reports and suggestions are welcome on the
[issue tracker](https://github.com/karunaredz/FitVerse/issues).

## Licence

GPL (>= 3)
