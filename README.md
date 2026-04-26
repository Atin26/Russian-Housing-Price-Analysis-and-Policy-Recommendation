# Russian Residential Property Price Analysis

Analysed over 5 million property listings across 82 Russian regions (2018–2021) to identify the key drivers of residential property prices.

## What I Did

Built a full econometric pipeline in R — data cleaning, OLS regression, and panel data estimation — progressively controlling for unobserved regional heterogeneity.

**Models estimated:**
- OLS with year fixed effects (baseline)
- OLS with region + year fixed effects
- OLS with region + year fixed effects and regional macro controls
- Panel models: Pooled OLS, Random Effects, and Two-Way Fixed Effects (preferred)

Standard errors clustered at the region level for OLS; HC robust SEs for panel models. Hausman test used to select between RE and FE.

## Results

- Floor area is the strongest individual predictor: each additional m² is associated with a ~0.5% price increase, robust across all specifications
- Room count has a consistent positive effect (~21% per additional room)
- New-build status is insignificant once regional location is controlled for — the premium is explained by where new developments are built, not the builds themselves
- Region fixed effects alone explain the jump from R² = 0.26 to R² = 0.64, confirming that location dominates price variation
- The Hausman test favours Fixed Effects — regional unobservables are correlated with the regressors, making RE inconsistent

## Stack

R — `plm`, `lmtest`, `sandwich`, `stargazer`

## Files

| File | Description |
|------|-------------|
| `Home_Prices 2 final.R` | Full analysis script |
| `Home_prices.csv` | Dataset (5.4M property-level observations) |
