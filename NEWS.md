# trade 0.9.1

- Compare tariffs, quotas and Cournot competition on the antitrust beer market. The tariff guide also covers a strategic core and an importing fringe.
- Use calcPriceDelta() on TariffGameFit results, including step-specific baselines and quantity-weighted price indices.
- Check retained profits, tariff wedges and quota complementarity with `checkEquilibrium()` from antitrust 1.0.1.
- Carry CES expenditure shares through demand translation and verify them at the target outside price.
- Use retained revenue and effective costs for synthetic tariff residuals and distinguish failed checks from unavailable ones.

# trade 0.9.0

- Add a self-contained tariff accounting example and the shared compatible-cohort installer.
- Forward the deprecated trade_shiny() launcher to the optional compatible competitiontoolbox interface, with actionable installation help when unavailable.

- Separate fitted structural markets from tariff, quota and ownership counterfactuals.
- Represent tariff revenue retention separately from physical costs and correct imported/domestic summary classification.
- Reuse public coordination multipliers for Stackelberg synthetic markets.
