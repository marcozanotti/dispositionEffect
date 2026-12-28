
<!-- README.md is generated from README.Rmd. Please edit that file -->

# dispositionEffect <a href='https://marcozanotti.github.io/dispositionEffect/index.html'><img src="man/figures/logo.png" align="right" width="200"/></a>

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/dispositionEffect)](https://CRAN.R-project.org/package=dispositionEffect)
![](https://cranlogs.r-pkg.org/badges/dispositionEffect?color=brightgreen)
![](https://cranlogs.r-pkg.org/badges/grand-total/dispositionEffect?color=brightgreen)
[![R build
status](https://github.com/marcozanotti/dispositionEffect/workflows/R-CMD-check/badge.svg)](https://github.com/marcozanotti/dispositionEffect/actions)
[![Codecov test
coverage](https://codecov.io/gh/marcozanotti/dispositionEffect/branch/main/graph/badge.svg)](https://app.codecov.io/gh/marcozanotti/dispositionEffect?branch=master)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![Website](https://img.shields.io/website?down_color=red&down_message=offline&up_color=green&up_message=online&url=https%3A%2F%2Fmarcozanotti.github.io%2FdispositionEffect%2F)](https://marcozanotti.github.io/dispositionEffect/index.html)
[![GitHub
issues](https://img.shields.io/github/issues/marcozanotti/dispositionEffect)](https://github.com/marcozanotti/dispositionEffect/issues)
![GitHub R package
version](https://img.shields.io/github/r-package/v/marcozanotti/dispositionEffect)
![GitHub top
language](https://img.shields.io/github/languages/top/marcozanotti/dispositionEffect)
<!-- badges: end -->

The `dispositionEffect` package allows to quickly evaluate the presence
of disposition effect’s behaviors of an investor based solely on his
transactions and the market prices of the traded assets.

## Installation

You can install the released version of `dispositionEffect` from
[CRAN](https://CRAN.R-project.org) with:

``` r
install.packages("dispositionEffect")
```

Otherwise, you can also install the development version from
[GitHub](https://github.com/) with:

``` r
install.packages("devtools")
devtools::install_github("marcozanotti/dispositionEffect")
```

## Python version

The package is also available in Python, with the same name, functions
and results. You can install it from
[PyPI](https://pypi.org/project/dispositionEffect/) with:

``` bash
pip install dispositionEffect
```

See its [website](https://marcozanotti.github.io/disposition-effect-py/)
and [source
code](https://github.com/marcozanotti/disposition-effect-py).

## Overview

The package contains few user-friendly purpose specific interfaces:

-   `portfolio_compute` is a wrapper function that compute realized and
    paper gains and losses from the investor’s transactions and the
    market prices of the traded assets and updates the investor’s
    portfolio

-   `gains_losses` is the core function of the package. It performs all
    the necessary calculations and can be used for real-time processing
    (it is intended for advanced users only)

-   `disposition_effect` computes the disposition effect

-   `disposition_difference` computes the disposition difference

-   `disposition_compute`and `disposition_summary`interfaces that allow
    to easily compute disposition effect and summary statistics.

## Tutorials

-   [Getting
    started](https://marcozanotti.github.io/dispositionEffect/articles/getting-started.html)

-   [The Analysis of Disposition
    Effect](https://marcozanotti.github.io/dispositionEffect/articles/de-analysis.html)

-   [Disposition Effect in
    Parallel](https://marcozanotti.github.io/dispositionEffect/articles/de-parallel.html)

-   [Time Series Disposition
    Effect](https://marcozanotti.github.io/dispositionEffect/articles/de-timeseries.html)

## References

-   Ballestra, L. V., Guizzardi, A., Mazzucchelli, L. (2024).
    [Integrating narrow and wide framing disposition effect: A novel
    approach incorporating perceived risk and realized asset
    performance](https://doi.org/10.1016/j.jebo.2024.02.028). *Journal
    of Economic Behavior & Organization*, 220, 422-432

-   Mazzucchelli, L., Zanotti, M., et al. (2026). [Do Short Exposure and
    Systematic Risk Exposure Drive Asymmetries in the Disposition
    Effect?](https://arxiv.org/abs/2605.00016) arXiv

## Getting help

If you encounter a clear bug, please file an issue with a minimal
reproducible example on
[GitHub](https://github.com/marcozanotti/dispositionEffect/issues).

For questions and other discussion, mail us at
<zanottimarco17@gmail.com>.

## Acknowledgements

A special thank to [Claud
Graphics](https://www.behance.net/claudiocec3c4f) for our logo.
