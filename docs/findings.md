# Principal findings (working draft)

## Allocation economics: India

Allocation-analysis sample: **239** Indian IPOs, 2023–2025, after validity and subscription-coverage screens.

| Quantity | Estimate |
|---|---:|
| Average first-day return | 21.5621% |
| Average modeled proportional share-fill | 37.5544% |
| Average application-capital return proxy | 3.1419% |
| Average allocated-capital return proxy | 8.3664% |
| Independence counterfactual mean(q)×mean(r) | 8.0975% |
| Covariance contribution | −4.9556 percentage points |
| Headline/application difference | 18.4202 percentage points |
| Relative reduction in headline return | 85.43% |

Month-cluster bootstrap (5,000 replications; 33 months): headline 95% interval 16.69–26.39%; modeled application return 1.93–4.39%; allocation-adjusted covariance penalty approximately −6.64 to −3.38 percentage points. These are model-based share-allocation quantities, not empirically observed probability of a retail allotment.

**Positive/negative allocation exposure.** The 182 positive-return IPOs had an average modeled fill of ~30.45%; 57 negative-return IPOs had ~60.23%. This negative association is consistent with adverse selection in allocations; informed investor effects are not separately measured.

**Within-year decomposition.** Approx. −4.72 pp of −4.96 pp covariance penalty occurs within listing years, rather than solely from between-year market cycles.

## Subscription demand

In the eligible Indian subscription sample (roughly 239 IPOs), Spearman correlations with initial listing gains: total subscription 0.690, institutional/QIB 0.633, NII 0.511, retail 0.501.

Joint model including year effects and issue size: R² 48.65%. After listing-month controls, retail demand remained significant; institutional demand's adjusted significance weakened.

Temporal prediction: train 2023/test 2024 out-of-sample R² ~35.89%; train 2023–2024/test 2025 ~2.72%. Predictive fit varied substantially by market year. Final subscription data may not be known at the application decision time.

## International comparison

Initial data universe: 251 India and 529 U.S. IPO records; horizon-specific samples are smaller. U.S. IPO aftermarket return results vary strongly with offer-price screens, issue-size restrictions, data reconstruction and adjusted inference.

Stage 8 one-year, year-FE, month-clustered, multiple-comparison-adjusted country effects: broad U.S. sample +37.67 pp (adjusted p ≈ 0.087); U.S. $5+ sample +30.28 pp (adjusted p ≈ 0.087). Neither is significant at conventional 5% after these adjustments. Increasing restrictions weakened the gap.

**Do not summarize this research as proof of superior Indian market efficiency or profitability.** The U.S. operating-company eligibility screen is not equivalent to a complete Ritter methodology filter; distributions, corporate actions and missing exits require further checks.

## Economic contribution

\[
E(qR)=E(q)E(R)+\mathrm{Cov}(q,R)
\]

Scarcity reduces the fraction of headline returns accessible per modeled unit of application capital; negative covariance further depresses that proxy. This is a return-access framework, not a demonstrated profit transfer from secondary to primary investors.

## Verification status

The estimates above come from previously reviewed research outputs and are not independently rerun on a clean environment in this repository. See [limitations.md](limitations.md).
