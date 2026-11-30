# Compute GSEA Running Enrichment Score Walk

Calculates the running enrichment score walk, peak enrichment score
(ES), and leading-edge subset for a target gene set given a pre-ranked
list of gene statistics, matching the Subramanian et al. (PNAS 2005)
algorithm.

## Usage

``` r
cli_calc_gsea_running(stats, gene_set, p = 1)
```

## Arguments

- stats:

  Named numeric vector of gene statistics (e.g. log2FC or t-statistic),
  sorted in descending order, or a data frame with gene identifier and
  score columns.

- gene_set:

  Character vector of gene symbols belonging to the gene set of
  interest.

- p:

  Numeric exponent weight for ranking metric (default 1.0, standard GSEA
  weighting).

## Value

A data frame containing:

- `rank`: Integer gene rank from 1 to N.

- `gene`: Gene identifier symbol.

- `stat`: Ranking statistic value.

- `in_set`: Logical indicating membership in the gene set.

- `running_es`: Running enrichment score at each rank.

- `is_peak`: Logical indicating the maximum deviation peak rank.

- `is_leading_edge`: Logical indicating genes within the leading edge
  subset.

With attributes `es` (peak enrichment score), `peak_rank`, and
`set_size`.

## Examples

``` r
set.seed(42)
all_genes <- paste0("Gene_", 1:1000)
stats <- sort(rnorm(1000, 0, 2), decreasing = TRUE)
names(stats) <- all_genes
pathway_genes <- paste0("Gene_", sample(1:200, 30))
walk_df <- cli_calc_gsea_running(stats, pathway_genes)
head(walk_df)
#>   rank   gene     stat in_set   running_es is_peak is_leading_edge
#> 1    1 Gene_1 6.990609  FALSE -0.001030928   FALSE           FALSE
#> 2    2 Gene_2 6.458139  FALSE -0.002061856   FALSE           FALSE
#> 3    3 Gene_3 6.422398  FALSE -0.003092784   FALSE           FALSE
#> 4    4 Gene_4 5.931731   TRUE  0.067957133   FALSE            TRUE
#> 5    5 Gene_5 5.454393  FALSE  0.066926206   FALSE           FALSE
#> 6    6 Gene_6 5.403782  FALSE  0.065895278   FALSE           FALSE
```
