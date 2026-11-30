# Statistical Test for Difference Between Longitudinal Correlations

Evaluates whether the bivariate correlation between two variables
changes significantly across two time points or between two experimental
arms. Computes Fisher's \\z\\ difference test with two-sided
\\P\\-value.

## Usage

``` r
cli_cor_diff_test(r1, r2, n1, n2 = n1)
```

## Arguments

- r1:

  Numeric correlation coefficient at time point 1 (or cohort 1).

- r2:

  Numeric correlation coefficient at time point 2 (or cohort 2).

- n1:

  Sample size at time point 1 (or cohort 1).

- n2:

  Sample size at time point 2 (default equal to `n1`).

## Value

A list with class `"cli_cor_test"` containing:

- `delta_r`: Difference in correlation coefficients (\\r_2 - r_1\\).

- `z`: Standardized \\Z\\ test statistic.

- `p_value`: Two-sided \\P\\-value testing \\H_0: \rho_1 = \rho_2\\.

- `conf_int`: 95% confidence interval for the difference.

## Examples

``` r
# Compare correlation at Baseline (r = 0.82, n = 45) vs Week 8 (r = 0.05, n = 45):
cli_cor_diff_test(r1 = 0.82, r2 = 0.05, n1 = 45)
#> --- Correlation Difference Test (Fisher z) ---
#> Delta r (r2 - r1) : -0.7700
#> Z statistic       : -5.0719
#> P-value (2-sided) : 3.939e-07
#> 95% CI of diff    : [-0.9112, -0.5909]
```
