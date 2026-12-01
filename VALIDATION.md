# Validation record

Date: 2026-12-01. R 4.3.3, Quarto 1.6.42, Ubuntu 24.04. Package versions are in `renv.lock`.

## Data

- Source: Comex Stat API (`api-comexstat.mdic.gov.br`), retrieved 2026-12-01. The API reported its data as updated on 2026-11-06, through October 2026.
- The MDIC bulk-download server (`balanca.economia.gov.br`) was not used. On the retrieval date its TLS certificate had expired (3 October 2026), and the API provides the same official statistics.
- Country code `023` was checked against the API's country table (Alemanha).
- Every year and flow has 12 months of data.
- **Reconciliation:** for every year and flow, chapter sums equal the country total returned by Comex Stat. The difference is US$ 0 in all ten cases (`data/processed/reconciliation.csv`).
- Raw responses are saved in `data/raw/`, with MD5 checksums in `data/processed/manifest.csv`.
- Four-digit check (one-off API query, not part of the pipeline): the largest 2025 export headings are coffee (0901), copper ores (2603), soybean meal (2304) and gold (7108). Iron-ore exports (2601) to Germany fell from about US$ 333 million in 2021 to about US$ 81 million in 2025.

## Code

- `scripts/check.R` passes. It tests HHI and CR5 against known values, the exact contribution identity, chapter entry and exit, the latest-year decomposition, and rejection of missing flows, duplicate keys, NA values and invalid comparison years. It also tests the label fallback and all four chart routines.
- `scripts/import.R` and `scripts/analyse.R` ran end to end. The contribution identity holds to machine precision.
- A clean copy restored all locked packages with `scripts/setup.R` (renv). On Linux this needed the system libraries listed in the README. The copy then passed `check.R` and reran import and analysis, producing byte-identical `trade.csv`, `balance.csv`, `concentration.csv` and `changes.csv`.

## Outputs

- `reports/analysis.html` and `reports/executive-summary.html` rendered with Quarto 1.6.42.
- `reports/executive-summary.pdf` was printed to A4 with Chromium and is one page.
- All four charts were reviewed visually for clipping and overlapping labels.
