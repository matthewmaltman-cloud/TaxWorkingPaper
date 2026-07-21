# OLD — March 2025 data pull

The data and plotting code behind the *original* paper figures, kept for
reference in case we want to combine it with the newer July pull
(`2021097_O_218_CLEARED/`).

## Income-definition suffix convention (differs from the new pull)

| Suffix            | Income definition            |
|-------------------|------------------------------|
| `_CPI`            | Averaged real income (CPI)   |
| `_averageincome`  | Deflated by avg income growth |
| *(no suffix)*     | Averaged nominal income       |

Note there is **no Lifecycle definition** in this pull — that was added in
the July pull only.

## Files

- `AgeIncomeAveraging*`, `IncomeIncomeAveraging*`, `OccupationIncomeAveraging*`,
  `clusters_resultsIncomeAveraging*`, `regression_table*` — the per-definition
  averaging outputs (fewer columns than the July pull: no percentile spreads,
  no `N`; income files carry `total_tax_reduction`).
- `Decomp.csv` — Shapley variance decomposition (drives `decomp_stacked`).
- `distribution.csv` — effective-tax-rate distribution by percentile
  (drives the `dist_taxfull_*` figures). **Not present in the July pull.**
- `means_under_different_systems.csv` — supporting means.

## Code

- `charts.R` — main chart script (reads the files above via a `setwd()` to the
  original `IncomeAveragingDatalab` working folder).
- `regen_fig1.R`, `regen_decomp.R` — regenerate the combined distribution and
  decomposition figures.
