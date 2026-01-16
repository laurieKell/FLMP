# FLMP: Empirical Management Procedures for Fisheries

FLMP provides tools for evaluating empirical management procedures in fisheries management. It includes functions for computing truth and Kobe state, building indicators and trends, calculating ROC and skill metrics, and running projections under different management scenarios.

## Installation

```r
# Install from GitHub
devtools::install_github("flr/FLMP", dependencies = TRUE)
```

## Dependencies

- FLCore (>= 2.6.0)
- FLasher (>= 0.7.0)
- FLRebuild (>= 0.0.1)
- dplyr
- purrr
- pROC

## Usage

```r
library(FLMP)
library(FLCore)

# Load a stock
data(ple4)

# Run analysis
projYears = 2020:2030
results = runOneStock(
  stock = ple4,
  stockName = "ple4",
  projYears = projYears,
  nIter = 200
)

# Access results
results$indicatorSummary_ar1
results$stateLagSummary_ar1
```

## Main Functions

- `computeTruthKobe()`: Compute truth and Kobe state from forward-projected stock
- `buildIndicatorsAndTrends()`: Build indicators and trends from forward-projected stock
- `computeSkill()`: Compute skill metrics (AUC and TSS)
- `summariseIndicatorSkill()`: Summarise indicator skill for state and trend targets
- `projectAtFmsy()`: Project stock at Fmsy reference
- `projectWithIcesHcr()`: Project stock using ICES harvest control rule
- `runOneStock()`: Run FLMP analysis for a single stock
- `runAllStocks()`: Run FLMP analysis for multiple stocks

## License

GPL-3
