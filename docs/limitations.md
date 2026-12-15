# Interpretation and limitations

1. **Allocation is modeled, not observed.** Reciprocal retail subscriptions produce a proportional share-fill illustration, not valid-application-level allotment odds. An actual retail allotment backtest would require application/lot counts, allotment basis, refund timing, fees and broker restrictions.
2. **Noncausal results.** Subscription multiples and listing performance may respond to shared information and sentiment. Correlations and regressions cannot prove demand caused returns or that informed agents caused a winner's curse.
3. **Comparability.** The U.S. sample includes many small and low-priced issuers. $5/$10/$20 offer-price and proceeds screens change estimates; these simple screens are not the same as Jay Ritter's full operating-company screen.
4. **Corporate actions and data survivorship.** Historical price reconstruction highlighted missing, mismatched and split-affected observations. Delisting returns and dividend treatment need further audit.
5. **Market adjustment.** Nifty 50 and S&P 500 price indices are broad benchmarks, not risk- or characteristics-matched total return benchmarks. Exact horizon dates differ for some observations.
6. **Overlapping returns.** Month clustering provides partial dependence correction but does not remove all common-factor or overlapping-horizon dependence.
7. **Multiple hypotheses.** Many inferences use Holm adjustment, but exploratory specification searches still warrant caution.
8. **Predictive timing.** Final subscription multiples may not be known before application; year-forward prediction is not a tradable ex ante strategy.
9. **Incomplete script provenance.** Nine original R scripts were present in the uploaded local archive. Standalone Stage 7 allocation and Stage 8 audit R scripts were absent, despite their archived outputs. Full end-to-end reproduction requires recovering them or independently implementing the documented models.
10. **Redistribution and licensing.** Source provider data and third-party publications are cited rather than assumed freely redistributable. See data_sources.md.

Numbers in this working repository are preliminary and should not be interpreted as financial advice.
