# trade 0.9.1.9007

- Use `pre = TRUE` for the state immediately before a counterfactual step and
  `pre = FALSE` for its outcome. Existing defaults are unchanged.

# trade 0.9.1.9005

- Require antitrust 1.0.1.9009 for CES Cournot simulations. Check the
  quantity incentives at each stage using the current expenditure shares.

# trade 0.9.1.9004

- Allow product repositioning alongside entry, exit, mergers and tariffs
  in ordinary fitted tariff games. Native role games remain excluded.

# trade 0.9.1.9003

- Require the corrected Logit Cournot solver for combined merger and tariff
  simulations. Explain the sensitivity to an inside reference product.

# trade 0.9.1.9002

- Preserve fit metadata across both tariff promotion routes.
- Remove the retired application files from `inst/trade_shiny`. The deprecated `trade_shiny()` still warns. Use `competitiontoolbox::ct_shiny()` for the interface.

# trade 0.9.1.9001

- Add `compare()` for final predictions and within-model counterfactual changes.

# trade 0.9.1

- Report verification and default-route capabilities. Check tariff Cournot plant conditions including binding capacity and zero output.
- Re-export `calibrate_model()` and `specify_model()` for specification-based dispatch. Saved update calls use `trade::calibrate()`.

- `as_trade_fit()` now defaults to `TariffGameFit` for supported output tariff games. Merge firms and change tariffs in one proposal. Nonzero baseline duties require explicit cost and margin bases. For differentiated Bertrand, `calcMC()` now reports physical costs. Use `route = "standard"` to retain the previous wrapper where available.
- `supportedModels()` lists available routes and counterfactual capabilities for default promotion.
- Re-export the antitrust proposal constructors directly. Convert statutory duties once with `tariff_rate()`.

- Clarify quota units and unlimited quotas. Verify consumer and total welfare for unit-elastic Cournot tariffs.
- `trade_shiny()` now warns without launching the GUI. Run `competitiontoolbox::ct_shiny()` directly. The graphical interface is installed separately.

- Product summaries now label revenue levels `revenuePre` and `revenuePost` when both `levels` and `revenue` are true. Quantity and share labels are unchanged.
- Calibrate multiproduct Cournot demand and plant costs with the supplied solver controls. Calibration now stops if the optimizer fails.
- Reuse unchanged baseline solutions and solve eligible monopolistic competition margin equations analytically.
- Reconcile producer profit and government receipts across tariff models. Cournot summaries report total profit changes even when joint plant costs prevent a domestic and foreign split.
- Accept missing or infinite quotas as unlimited and reject negative quotas. Report AIDS price changes in currency units when requested.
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

# trade 0.8.9.9001

- Admit only standard output Logit `auction2nd` to the explicit
  `TariffGameFit` effective-cost/net-revenue contract.
- Translate proportional effective tariff changes to additive `kappa` shocks
  only for `Auction2ndLogit`; retain the existing proportional convention for
  Bertrand, Cournot, and MonCom.
- Correct the legacy `Tariff2ndLogit` recalc ordering so the converted level
  cost shock is stored before `mcPost` and post-price calculation.
- Retain physical-cost, quantity, margin, and public auction-CV accounting;
  no auction FOC is copied into mergerBayes.
