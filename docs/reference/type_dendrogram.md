# Dendrogram Type

Creates a dendrogram (hierarchical clustering tree) from data. Supports
row-wise distance clustering (`"euclidean"`, `"manhattan"`) and
column-wise correlation distance clustering (`"spearman"`, `"pearson"`,
using \\1 - \|r\|\\), in either horizontal or vertical orientation with
category-colored leaf points and angled labels.

## Usage

``` r
type_dendrogram(
  dist_method = "euclidean",
  hclust_method = "complete",
  k = NULL,
  orientation = c("horizontal", "vertical"),
  leaf_groups = NULL,
  leaf_labels = NULL,
  leaf_colors = NULL,
  show_leaf_points = TRUE,
  leaf_angle = 50,
  linewidth = 0.6,
  leaf_size = 3
)
```

## Arguments

- dist_method:

  Distance method: `"euclidean"`, `"manhattan"`, `"spearman"` (column
  correlation distance \\1 - \|r\|\\), or `"pearson"` (column
  correlation distance \\1 - \|r\|\\).

- hclust_method:

  Clustering method: `"complete"`, `"ward.D2"`, etc.

- k:

  Number of clusters to color (default NULL = no coloring).

- orientation:

  Orientation of the tree: `"horizontal"` (default) or `"vertical"`.

- leaf_groups:

  Optional named character vector mapping leaf names to categories for
  coloring points and labels.

- leaf_labels:

  Optional named character vector mapping leaf names to clean display
  labels.

- leaf_colors:

  Optional named color vector for `leaf_groups`.

- show_leaf_points:

  Logical. Draw colored dots at leaf tips in vertical mode (default
  `TRUE`).

- leaf_angle:

  Numeric label rotation angle in vertical mode (default 50).

- linewidth:

  Line width (default 0.6).

- leaf_size:

  Leaf label size (default 3).

## Value

A cliplot_type object
