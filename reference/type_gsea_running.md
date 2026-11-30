# GSEA Running Enrichment Score Composite Plot Type

Creates the publication-standard 3-tier GSEA running enrichment score
plot (Subramanian et al., PNAS 2005) featuring: 1. Running Enrichment
Score curve with horizontal zero line and peak ES marker. 2. Barcode rug
plot indicating positions of gene set members in the ranked list. 3.
Ranked list metric gradient area (e.g. t-statistic or log2FC).

## Usage

``` r
type_gsea_running(
  line_col = "#1B7837",
  line_width = 1.1,
  barcode_col = "#182033",
  show_metric = TRUE,
  peak_color = "#D73027",
  peak_size = 2.8,
  pathway_name = NULL,
  nes = NULL,
  fdr = NULL,
  heights = c(3, 0.7, 1.3)
)
```

## Arguments

- line_col:

  Line color for the running ES curve (default `"#1B7837"`).

- line_width:

  Thickness of the running ES curve line (default 1.1).

- barcode_col:

  Color of barcode vertical tick marks for gene hits (default
  `"#182033"`).

- show_metric:

  Logical; if TRUE, shows the lower panel with ranked metric values
  (default TRUE).

- peak_color:

  Color for the peak ES marker point (default `"#D73027"`).

- peak_size:

  Size for the peak ES marker point (default 2.8).

- pathway_name:

  Optional title or pathway label displayed in the plot header.

- nes:

  Optional pre-calculated Normalized Enrichment Score to display in
  annotation.

- fdr:

  Optional pre-calculated FDR value to display in annotation.

- heights:

  Numeric vector of relative heights for the composite panels (default
  `c(3.0, 0.7, 1.3)`).

## Value

A `cliplot_type` object or composite ggplot object.
