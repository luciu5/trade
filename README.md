# trade

How much of a tariff do buyers pay? What happens to domestic rivals?
Can an import quota produce the same prices? **trade** extends
[antitrust](https://github.com/luciu5/antitrust) with tariffs, quotas and
accounts for producer profits and government receipts.

[Release notes](NEWS.md) · [Report a bug](https://github.com/luciu5/trade/issues/new?template=bug_report.yml)

## Install

The [shared installer](https://github.com/luciu5/competitiontoolbox/tree/master/tools)
installs compatible versions of trade, antitrust and coordination.

```r
source("https://raw.githubusercontent.com/luciu5/competitiontoolbox/master/tools/install_iovrse.R")
install_iovrse(packages = "trade")
```

Early development builds of `antitrust` 1.0.1 lack Cournot quantity checks.
If you installed one, refresh `antitrust` in a fresh session before using
`checkEquilibrium()`. The tested revision is [4230a70](https://github.com/luciu5/antitrust/commit/4230a7086967dc437b748b2917da8f0db1af6d0b).

## Start with a market you know

Take the beer market from antitrust. Suppose the two OTHER categories
are imports. We keep the five original owners and impose a 25% tariff
on the seller's price. That amounts to 20% of the price buyers pay.

```r
library(trade)
b <- antitrust::beer
imports <- b$product %in% c("OTHER-LITE", "OTHER-REG")
fit <- with(b, antitrust::calibrate("logit", "bertrand", prices = prices,
  shares = shares, margins = margins, ownerPre = ownerPre,
  labels = product, insideSize = 100))
duty <- as_trade_fit(fit)
tau <- tariff_rate(.25)
taxed <- simulate(duty, tariffPost = tau * imports)
round(100 * calcPriceDelta(taxed), 2)
```

The two import prices rise about 14%, while both Miller prices rise about
4%. Buyers switch to domestic beers and their producers respond.
Use `tariff_accounts(taxed)` to see what each seller keeps and
`tariff_welfare(taxed)` to compare changes in profits, consumer welfare
and government revenue.

To isolate a merger effect under the same duty, let Miller acquire BUD.
The difference below is in price units.

```r
merged <- simulate(duty, counterfactual(
  ownership = c(BUD = "MILLER"), tariff = tau * imports))
calcPrices(merged, FALSE) - calcPrices(taxed, FALSE)
```

Use `subset(trade::supportedModels(), ownership & tariff)` to find
models that support both changes when promoted from a fitted market.

## Choose a guide

| Question | Guide | What you will add to an antitrust analysis |
| --- | --- | --- |
| [Who pays a tariff?](vignettes/Reference.Rmd) | `Reference` | Compare buyer and seller prices, then tax the fringe of a coordination model. |
| [When does a quota bind?](vignettes/quotas.Rmd) | `quotas` | Match tariff and quota volumes, then trace the scarcity rents. |
| [What changes under Cournot?](vignettes/cournot-tariffs.Rmd) | `cournot-tariffs` | Compare pricing and quantity decisions and measure domestic replacement of imports. |

Use `?trade` for an overview. If the guides are installed, open one with
`vignette("Reference", package = "trade")`.

## Reuse a fit or start from observations

| Starting point | Next step |
| --- | --- |
| Existing compatible output fit | `as_trade_fit(fit)` supports tariffs, mergers and accounts. For nonzero baseline tariffs supply `tariffPre`, `cost_basis = "effective"` and `margin_basis = "net_revenue"`. |
| Existing Logit-Bertrand fit, with quotas | Use `as_trade_fit(fit, policy = "quota")`, then supply `quotaPost` to `simulate()`. |
| Historical fixed-ownership simulation | Use `as_trade_fit(fit, route = "standard")` where available. For differentiated Bertrand, this reports effective costs instead of physical costs. |
| New observations or known parameters | Use `trade::calibrate()` or `trade::specify()`. Check `trade::supportedModels()` for available combinations. |

Both fitted routes preserve the original calibration. Apply
`calcPriceDelta()` to a solved scenario. Use `calcDiagnostics()` to
assess calibration and inspect the stages and statuses reported by
`checkEquilibrium()`. Only `pass` confirms a check. For the
single tariff above, `checkEquilibrium(taxed, level = "full")`
checks both stages of the pricing game. Checking `duty` before simulation covers
the baseline.

See the [model equations](https://github.com/luciu5/trade/blob/master/doc/tariff_game_math.md) and
[fitted-game guide](https://github.com/luciu5/trade/blob/master/doc/tariff_game_reuse.md) for nonzero initial duties,
ownership changes, entry, exit and reuse of posterior draws.
For the optional graphical interface, install
`install_iovrse(packages = "competitiontoolbox")` and run
`competitiontoolbox::ct_shiny()`.
