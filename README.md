# Seasonal Mann-Kendall Trend Test (SMKTT) in R

A collection of R functions implementing the **Seasonal Mann-Kendall Trend Test** with serial correlation adjustment. This toolkit is designed for detecting monotonic trends in seasonal time-series data (e.g., hydrology, environmental monitoring, water quality) where data may exhibit serial autocorrelation across seasons.

---

## Repository Contents

| File | Description |
|------|-------------|
| `ktaub.R` | Computes **Kendall's tau-b** and **Sen's slope** for a pair of vectors |
| `serialAdjusted.R` | Adjusts the Mann-Kendall variance for **serial correlation** between seasons |
| `smktt.R` | Main entry point — runs the full **Seasonal Mann-Kendall Trend Test** |

---

## Background

The **Mann-Kendall test** is a non-parametric rank-based test for detecting monotonic trends in time series. The **Seasonal** variant (SMKTT) extends it to data collected at multiple times per year (months, quarters, etc.), computing a test statistic across all seasons jointly.

Dependence between seasons can increase or decrease the variance of the combined statistic. The serial adjustment adds the covariances between seasonal scores following **Hirsch & Slack (1984)**.

---

## Functions

### `ktaub(x, y)`

**File:** `ktaub.R`

Computes Kendall's tau-b correlation and Sen's slope between two numeric vectors.

**Parameters:**
- `x` — Numeric vector (typically time/year)
- `y` — Numeric vector of observed values

**Returns:** A named list:
- `tau_b` — Kendall's tau-b statistic (ranging from -1 to 1)
- `sen_slope` — Sen's slope (median of all pairwise slopes)

**Validation:**
- Stops with an error if `x` and `y` have different lengths
- Stops with an error if either vector contains `NA` values

**Example:**
```r
source("ktaub.R")
x <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10)
y <- c(10, 9, 8, 7, 6.5, 6.5, 5.5, 4.5, 4.5, 3)
result <- ktaub(x, y)
# result$tau_b      → Kendall's tau-b
# result$sen_slope  → Sen's slope (trend magnitude)
```

---

### `serialAdjusted(data, SumVars, ss, alpha)`

**File:** `serialAdjusted.R`

Adjusts the p-value of the seasonal Mann-Kendall statistic to account for serial correlation between seasons using a rank-based covariance correction.

Supply the following inputs for the same set of observations.

- `data` — A matrix/data frame with columns: `[year, season, value]`
- `SumVars` — Sum of seasonal score variances for seasons with at least three observed years
- `ss` — Combined S after any continuity correction. The serial test uses a score of 1 when `ss` is zero.
- `alpha` — Retained for compatibility. The returned p-value does not depend on the significance threshold.

The function returns the two-sided adjusted p-value. If the adjusted variance is zero, it returns `NA_real_`. A negative variance beyond rounding tolerance also triggers a warning.

#### Ranks and missing observations

Both `smktt()` and `serialAdjusted()` use a year-by-season matrix. Each column is ranked **across years within that season**, with average ranks for ties. For a season with $n$ observed years, a missing cell receives the mid-rank $(n+1)/2$ for the covariance calculation only. Its centred rank is zero. A year pair with a missing endpoint contributes no sign in that season.

For example, the observations `c(0, NA, 2, 4)` have observed ranks `1, 2, 3`. The covariance calculation uses `c(1, 2, 2, 3)`. The measured zero participates in both the ranks and the trend test.

An omitted year–season row, `NA` and `NaN` have the same effect. Repeated measurements in a cell are reduced to the median of the observed values. Only observed cells enter the seasonal scores and Sen's slope. A season needs at least three observed years to contribute to the covariance.

The adjustment uses $O(KY^2)$ time and $O(KY)$ working memory for $K$ seasons and $Y$ distinct observed years. It processes one earlier year at a time. The separate Sen's slope calculation retains all within-season slopes.

---

### `smktt(datain, alpha, wantplot = 0, StartSeason = 1)`

**File:** `smktt.R`

Main function implementing the full Seasonal Mann-Kendall Trend Test pipeline.

**Parameters:**
- `datain` — A matrix/data frame with at least 3 columns: `[year, season, value]`
- `alpha` — Significance level (e.g., `0.05`)
- `wantplot` — Integer flag; set to `1` to generate a plot, `0` to suppress
- `StartSeason` — Integer indicating which season to treat as the first (default: `1`). Useful when, e.g., a water year starts in October (season 10)

**Processing pipeline:**
1. Seasons are reindexed if `StartSeason != 1`
2. Multiple observations per season-year are collapsed to their median
3. Per-season Mann-Kendall S statistics and variances are computed via `ktaub`
4. S and tau-b are combined across seasons. Sen's slope is the median of all within-season pairwise slopes.
5. A **continuity correction** is applied when n < 10 years (S adjusted by ±1)
6. The shared covariance calculation adjusts the variance of the combined S
7. Final p-value and trend direction are returned

**Key outputs (returned list):**
- `tau_b` / `tau` — Overall Kendall's tau-b and tau statistics
- `Sens` — Pooled seasonal Sen's slope, in value units per year
- `p_value` — Two-sided p-value assuming independent seasons
- `p_serial` — Two-sided p-value accounting for covariance between seasons
- `Ss` — Combined Mann-Kendall S statistic before continuity correction
- `Sigmas` — Standard deviation of S assuming independent seasons

#### How `smktt()` computes `Sens`

For each pair of distinct years in the same season, divide the change in value
by the elapsed years. Pool the slopes across seasons, retaining repeated and
zero slopes, and take one median (Hirsch, Slack & Smith, 1982, p. 117).
Earlier versions took the median of the season-specific medians.

Two observed years in a season yield one slope even though the hypothesis
test requires three observations for that season. A singleton contributes no
slope. If there are no valid pairs, `Sens` is `NA_real_`.

The helper inside `smktt.R` supplies the individual slopes. The standalone
`ktaub(x, y)` returns a single `sen_slope` for its input vectors.
Run `source("tests/test-sens.R")` from the repository root to check the estimator.

---

## Dependencies

Only a standard R installation is required. Keep `smktt.R` and `serialAdjusted.R` in the same directory. Sourcing `smktt.R` loads the shared covariance code automatically.

Run both regression tests from the repository root.

```r
source("tests/test-sens.R")
source("tests/test-serial.R")
```

---

## Usage

```r
source("smktt.R")

my_data <- data.frame(
  year = rep(2001:2004, 2),
  month = rep(c(1, 10), each = 4),
  value = c(0, NA, 2, 4, 1, 3, 3, NA)
)
result <- smktt(my_data, alpha = 0.05)
result$p_serial  # 0.1982564
```

To start the analysis year in October (hydrological year):
```r
result <- smktt(datain = my_data, alpha = 0.05, wantplot = 0, StartSeason = 10)
```

---

## Known Limitations & Notes

- Year and season identifiers must be finite integers, with seasons numbered from 1. At least one measurement must be observed. The standalone `ktaub(x, y)` still requires complete vectors.
- **Small-sample correction:** A continuity correction (S ± 1) is automatically applied when fewer than 10 years of data are present for any season.

---

## References

- Hirsch, R.M., Slack, J.R., & Smith, R.A. (1982). [Techniques of trend analysis for monthly water quality data](https://doi.org/10.1029/WR018i001p00107). *Water Resources Research*, 18(1), 107–121.
- Hirsch, R.M., & Slack, J.R. (1984). A nonparametric trend test for seasonal data with serial dependence. *Water Resources Research*, 20(6), 727–732.
- Sen, P.K. (1968). Estimates of the regression coefficient based on Kendall's tau. *Journal of the American Statistical Association*, 63(324), 1379–1389.
- Mann, H.B. (1945). Nonparametric tests against trend. *Econometrica*, 13(3), 245–259.

---

## License

Not specified. Please add a `LICENSE` file if distributing this code.
