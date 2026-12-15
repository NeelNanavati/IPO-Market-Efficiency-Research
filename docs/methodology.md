# Methodology and research design

## Scope
Working 2023–2025 comparative study. Initial collected universe: 251 Indian IPO records and 529 U.S. records. Final samples vary by analysis, restrictions, available return horizons and data checks.

## Returns
Initial listing-day returns: offering-to-first-day open/close depending on stage and definition. Aftermarket returns use first trading-day close as investment entry, measured over subsequent horizons. Some older source returns were checked through U.S. historical-price reconstruction. Benchmark-adjusted buy-and-hold measures compare IPO stock returns with broad price indices (Nifty 50; S&P 500). These do not fully control for risk, dividends, sector, or size.

## Subscription models
Indian analyses use retail, QIB, NII and total subscription multiples, often transformed as log(1+x). Models employ year and/or listing-month fixed effects, heteroskedasticity-robust or clustered inference, and alternative specifications.

## Allocation proxy
For retail subscription multiple S_i, modeled proportional fill q_i = min(1, 1/S_i). Headline return r_i is the observed first-day return expressed in percentage points. Application-capital proxy q_i*r_i. Allocated-capital return proxy sum(q_i*r_i)/sum(q_i).

Decomposition: mean(q*r) = mean(q)*mean(r) + cov(q,r), with population covariance calculated using n in the denominator. Allocation scarcity and negative covariance are distinct contributions. q_i is **not** the probability an individual retail application receives allotment; the mechanism of allocation (lottery, minimum lots, applications, validity and demand coverage) is not observed directly.

## Sensitivity
Tests include exclusion of extreme observations, winsorization, alternative subscription exponents, leave-one-IPO/year/month-out, within-year listing-month cluster bootstrap (5,000 draws), permutation tests, controls for listing year, returns missingness scenarios, U.S. sample restrictions, and forward-time validation for Indian subscription predictors.

## Important limitations
See [limitations.md](limitations.md). Cross-country samples are not perfectly aligned with academic operating-company IPO screens. Neither treatment effect nor inter-investor wealth transfer is identified. Results are provisional until an independent clean-run and documentation review.
