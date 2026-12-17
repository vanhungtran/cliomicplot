# Over-Representation Analysis (ORA) Calculator

Performs hypergeometric testing (Fisher's exact test) for
over-representation of target genes (e.g. differentially expressed
genes, mass-spec protein hits, single-cell marker modules) in predefined
pathway collections.

## Usage

``` r
cli_calc_ora(
  de_genes,
  pathways,
  background = NULL,
  min_size = 3,
  max_size = 1000,
  p_adjust = "BH"
)
```

## Arguments

- de_genes:

  Character vector of target or differentially expressed genes.

- pathways:

  Named list of character vectors (each containing gene symbols for a
  pathway) or a two-column data frame with columns
  `c("pathway", "gene")`.

- background:

  Character vector of all background / universe genes measured in the
  experiment. If `NULL`, defaults to all unique genes across `pathways`.

- min_size:

  Minimum number of pathway genes present in the background (default 3).

- max_size:

  Maximum number of pathway genes present in the background (default
  1000).

- p_adjust:

  Method for multiple testing correction passed to
  [`p.adjust`](https://rdrr.io/r/stats/p.adjust.html) (default `"BH"`).

## Value

A sorted data frame containing:

- `Pathway`: Pathway or functional gene set name.

- `GeneRatio`: Numeric fraction of target genes in this pathway
  (`k / n`).

- `BgRatio`: Numeric fraction of background genes in this pathway
  (`M / N`).

- `Count`: Number of overlapping genes (`k`).

- `PathwaySize`: Pathway size in background (`M`).

- `FoldEnrichment`: Ratio of `GeneRatio` to `BgRatio`.

- `pvalue`: Hypergeometric p-value (Fisher's exact test).

- `padj`: Adjusted p-value (FDR).

- `Genes`: Comma-separated list of identified overlapping genes.

Sorted ascending by `padj`, then `pvalue`.

## Examples

``` r
pathways <- list(
  "Type 2 Response" = c("IL4R", "IL13RA1", "CCL17", "CCL18", "POSTN"),
  "Epidermal Barrier" = c("FLG", "LOR", "IVL", "LCE3A", "SPRR2G")
)
de_genes <- c("IL4R", "CCL17", "POSTN", "FLG")
bg_genes <- c("IL4R", "IL13RA1", "CCL17", "CCL18", "POSTN", "FLG", "LOR", "IVL", "LCE3A", "SPRR2G", "ACTB", "GAPDH")
ora_res <- cli_calc_ora(de_genes, pathways, background = bg_genes)
ora_res
#>             Pathway GeneRatio   BgRatio Count PathwaySize FoldEnrichment
#> 1   Type 2 Response      0.75 0.4166667     3           5            1.8
#> 2 Epidermal Barrier      0.25 0.4166667     1           5            0.6
#>      pvalue              Genes      padj
#> 1 0.1515152 IL4R, CCL17, POSTN 0.3030303
#> 2 0.9292929                FLG 0.9292929
```
