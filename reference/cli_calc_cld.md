# Compute Kruskal-Wallis Test, Dunn's Post-Hoc Comparisons, and Compact Letters

Performs an omnibus Kruskal-Wallis rank-sum test (with effect size
\\\eta^2 = (H - k + 1) / (N - k)\\), followed by Dunn's pairwise
post-hoc \\z\\-tests with tie correction and multiple-testing adjustment
(default Benjamini-Hochberg FDR). Assigns Compact Letter Display (CLD)
group letters such that groups sharing any letter do not differ
significantly at `alpha`.

## Usage

``` r
cli_calc_cld(y, group, p_adjust_method = "BH", alpha = 0.05)
```

## Arguments

- y:

  Numeric response vector.

- group:

  Factor or character grouping vector (at least 2 groups).

- p_adjust_method:

  Character string passed to
  [`p.adjust`](https://rdrr.io/r/stats/p.adjust.html) (default `"BH"`).

- alpha:

  Numeric significance threshold for separating groups (default 0.05).

## Value

A list of class `"cli_cld"` containing:

- `kruskal`: List with `statistic` (\\H\\), `df`, `p_value`, `eta2`, and
  `n`.

- `pairwise`: Data frame of all pairwise Dunn comparisons with
  `comparison`, `group1`, `group2`, `z`, `p_raw`, `p_adj`, and
  `significant`.

- `letters`: Data frame with `group`, `letter`, `n`, `median`, and
  `max_y`.

## Examples

``` r
res <- cli_calc_cld(iris$Sepal.Length, iris$Species)
print(res)
#> --- Kruskal-Wallis & Dunn Post-Hoc CLD ---
#> Kruskal-Wallis H = 96.94, df = 2, P = 8.919e-22, eta^2 = 0.646 (N = 150)
#> Post-hoc: Dunn's test (BH adjusted, alpha = 0.05)
#> 
#>       group letter  n median max_y
#>      setosa      a 50    5.0   5.8
#>  versicolor      b 50    5.9   7.0
#>   virginica      c 50    6.5   7.9
```
