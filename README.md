# The Economics of IPO Access
### Underpricing, Investor Demand, and Allocation Scarcity in Indian and U.S. Equity Markets, 2023–2025

**Author:** Neel Nanavati  
**Status:** Working research repository · analysis complete, manuscript and full reproduction audit in progress  
**Methods:** R · econometrics · fixed effects · quantile regression · bootstrapping · robustness analysis

## Research question

**Do headline IPO listing gains reflect the economic returns accessible to investors, once share-allocation scarcity is considered?** This project also compares initial and aftermarket returns across India and the United States, and examines how retail and institutional subscription demand relates to listing performance.

## Key findings (preliminary)

| Finding | Estimate | Interpretation |
|---|---:|---|
| Initial universe | 780 IPOs | 251 Indian and 529 U.S. records for 2023–2025; analytical sample sizes vary |
| Mean Indian headline listing gain | **21.56%** | 239 eligible Indian offerings in the allocation analysis |
| Mean modeled return on application capital | **3.14%** | Under a proportional share-fill assumption |
| Mean modeled return on allocated capital | **8.37%** | Weighted by modeled allocations |
| Allocation-associated covariance penalty | **−4.96 percentage points** | \(E(qR)-E(q)E(R)\); negative association between modeled share-fill and returns |
| Reduction from headline to modeled application return | **85.43%** | Model-based; **not** actual investor lottery outcomes |
| Retail subscription and listing return | Positive association | Remains in month-fixed-effects models |
| India vs. U.S. aftermarket comparison | Sample-sensitive | Does not robustly establish a country effect after stronger adjustments |

**Important interpretation:** The model uses \(q_i=\min(1,1/S_{retail,i})\) as a *share-fill proxy*. It is **not** an estimate of actual retail allotment probability. The covariance result is consistent with adverse allocation exposure, but cannot by itself establish information asymmetry, causality, or realized trading profitability.

## Research workflow

1. **Preparation and validation** — source checks, sample selection, return anomalies.
2. **Statistical tests** — descriptive distributions and inference.
3. **Econometrics** — OLS, logistic and quantile regressions, year effects, robust standard errors.
4. **Subscription demand** — retail/QIB/NII demand and initial returns.
5. **Market-adjusted performance** — one-, three-, six- and twelve-month benchmark comparisons.
6. **U.S. reconstruction** — historical-price cross-checks, corporate-action flags and sample sensitivity.
7. **Harmonization** — alternative U.S. universe restrictions.
8. **Allocation economics** — scarcity adjustment, covariance decomposition and sensitivity tests.
9. **Final audit** — leave-one-out, month-cluster bootstrap, missingness and temporal validation.

## Repository map

- `scripts/` — original available R analysis scripts, retaining their original code; some historical scripts use author-specific absolute paths.
- `results/` — selected **aggregated** numerical outputs and robustness tables.
- `figures/` — charts generated in the R analyses.
- `docs/` — methodology, research hypotheses, sources, limitations and reproduction guidance.
- `data/README.md` — how to obtain source inputs locally; raw third-party files are not automatically redistributed.
- `paper/` and `dashboard/` — manuscript and interactive presentation (planned).

The initial collection also generated over 900 cached historical price files. These caches and redundant ZIPs are intentionally excluded from the Git history.

## Reproducing the research

**R packages** used across stages include `tidyverse`/common tidyverse libraries, `fixest`, `sandwich`, `lmtest`, `quantreg`, `quantmod`, and `lubridate`. Exact package requirements vary by script. See [docs/reproducibility.md](docs/reproducibility.md).

**Reproducibility status:** Analysis outputs have been reviewed, but an independent clean-environment end-to-end run has **not** been completed. The original upload contains nine saved R scripts; Stage 7 and Stage 8 script files were not present in that archive, so those stages cannot yet be described as fully reproducible from the uploaded files alone. See [docs/limitations.md](docs/limitations.md).

## Data provenance and rights

Inputs were assembled from NSE-related IPO datasets, U.S. IPO source data, Nifty 50, S&P 500/FRED, Yahoo Finance historical prices, and academic material including Jay Ritter's IPO research. Some underlying datasets and academic PDFs may have restrictions. **Do not assume these are open-license redistribution assets.** See [docs/data_sources.md](docs/data_sources.md) and [data/README.md](data/README.md).

## Citing this research

Nanavati, N. (2026). *The economics of IPO access: Underpricing, investor demand, and allocation scarcity in Indian and U.S. equity markets, 2023–2025* [Independent research project; working version]. GitHub.

## Research integrity

This is descriptive and associational empirical work, not an investment recommendation. No claim is made that one country's IPO market is inherently superior or that primary investors' gains are a measured loss to secondary investors.
