# trade

Simulate tariffs and quotas. Here A faces a duty equal to 10% of its buyer price. The example compares prices before and after the duty.

```r
fit <- trade::bertrand_tariff(
  demand = "logit", prices = c(2, 2.2, 2.5),
  quantities = c(35, 25, 20), margins = c(.40, .35, .30),
  owner = c("A", "B", "C"), tariffPost = c(.10, 0, 0)
)
cbind(before = trade::calcPrices(fit), after = trade::calcPrices(fit, FALSE))
```

## Installation

The published version is available with `install.packages("trade")`. To install this maintenance branch from GitHub, start a fresh R session and run

```r
install.packages("remotes")
remotes::install_github("luciu5/antitrust@legacy", upgrade = "never")
remotes::install_github("luciu5/trade@legacy", upgrade = "never")
```

To install the reference manual too, install Pandoc and the R packages
`knitr`, `rmarkdown` and `bookdown`, then add `build_vignettes = TRUE`
to the final `install_github()` call. Open it with `vignette("Reference", package = "trade")`.

The [legacy branch](https://github.com/luciu5/trade/tree/legacy) maintains the original interface.
The [development branch](https://github.com/luciu5/trade/tree/master) contains the next generation of the package.

[Release notes](NEWS.md) · [Report a bug](https://github.com/luciu5/trade/issues)

Include a small reproducible example, the result you expected and the output of `sessionInfo()`.
