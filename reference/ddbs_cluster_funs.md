# Spatial clustering

Assign a cluster id to each geometry:

- `ddbs_cluster_dbscan()` - Density-based clustering (DBSCAN)

- `ddbs_cluster_kmeans()` - K-means clustering into `k` clusters

## Usage

``` r
ddbs_cluster_dbscan(
  x,
  eps,
  min_points,
  by = NULL,
  new_column = "cluster_id",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
)

ddbs_cluster_kmeans(
  x,
  k,
  by = NULL,
  new_column = "cluster_id",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
)
```

## Arguments

- x:

  Input spatial data. Can be:

  - A `duckspatial_df` object (lazy spatial data frame via dbplyr)

  - An `sf` object

  - A `tbl_lazy` from dbplyr

  - A character string naming a table/view in `conn`, optionally
    schema-qualified as `"schema.table"` or `c(schema, table)`

  Data is returned from this object.

- eps:

  Numeric. Maximum distance between two geometries for them to be
  neighbours, in the units of the coordinates. Must be `>= 0`.

- min_points:

  Integer. Minimum number of geometries within `eps` (including the
  geometry itself) for a geometry to be a core geometry of a cluster.
  Must be `>= 1`.

- by:

  Character vector of one or more column names. When provided,
  geometries are clustered separately within each group, and cluster ids
  restart at 0 in each group. Default is `NULL` (cluster all geometries
  together).

- new_column:

  Name of the new column with the cluster ids. Default is
  `"cluster_id"`. Ignored with `mode = "sf"`.

- conn:

  A connection object to a DuckDB database. Required when an input is a
  table name. If `NULL` (the default), the connection of a
  `duckspatial_df` input is used when there is one; otherwise the
  default connection from
  [`ddbs_default_conn()`](https://cidree.github.io/duckspatial/reference/ddbs_default_conn.md)
  is used.

- name:

  A character string of length one specifying the name of the table
  (optionally schema-qualified as `"schema.table"`), or a character
  vector of length two, `c(schema, table)`. If `NULL` (the default), no
  table is written and the result is returned as a `duckspatial_df` or
  `sf` object, depending on `mode`

- mode:

  Character. Controls the return type. Options:

  - `"duckspatial"` (default): Lazy spatial data frame backed by
    dbplyr/DuckDB

  - `"sf"`: Eagerly collected sf object (uses memory)

  Can be set globally via
  [`ddbs_options`](https://cidree.github.io/duckspatial/reference/ddbs_options.md)`(mode = "...")`
  or per-function via this argument. Per-function overrides global
  setting.

- overwrite:

  Boolean. whether to overwrite the existing table if it exists.
  Defaults to `FALSE`. This argument is ignored when `name` is `NULL`.

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

- k:

  Integer. Number of clusters. Must be `>= 1`.

## Value

Depends on the `mode` argument (or global preference set by
[`ddbs_options`](https://cidree.github.io/duckspatial/reference/ddbs_options.md)):

- `duckspatial` (default): A `duckspatial_df` (lazy spatial data frame)
  backed by dbplyr/DuckDB.

- `sf`: An eagerly collected object in R memory, that will return the
  same data type as the `sf` equivalent (e.g. `sf` or `units` vector).

When `name` is provided, the result is also written as a table or view
in DuckDB and the function returns `TRUE` (invisibly).

## Details

Clusters are numbered from 0 within each group (see `by`). `NULL` and
empty geometries get `NA`. Distances are planar, in the units of the
input coordinates: with a geographic CRS (e.g. EPSG:4326), `eps` is in
degrees and clusters are computed on longitude/latitude, so consider
projecting the data first with
[`ddbs_transform()`](https://cidree.github.io/duckspatial/reference/ddbs_transform.md).

The output keeps the input row order. Results are deterministic for a
given row order.

### ddbs_cluster_dbscan(x, eps, min_points)

A geometry is added to a cluster if it is either:

- a *core* geometry: within `eps` of at least `min_points` geometries
  (including itself), or

- a *border* geometry: within `eps` of a core geometry.

Clusters are numbered in the order of their first core geometry. A
border geometry near core geometries of several clusters is assigned to
the cluster of the first one. Geometries that are not part of any
cluster (noise) get `NA`.

### ddbs_cluster_kmeans(x, k)

Geometries are clustered by their centroid. The M value of a point (if
any) is used as its weight, and must be larger than 0. Clusters are
numbered in the order of their first geometry. There can be fewer than
`k` clusters if there are fewer distinct geometries. Initial centers are
chosen with k-means++ using a fixed seed.

## Examples

``` r
if (FALSE) { # \dontrun{
library(duckspatial)

## random points in a projected CRS (meters)
set.seed(1)
pts_sf <- sf::st_as_sf(
  data.frame(
    grp = rep(c("a", "b"), each = 100),
    x   = c(rnorm(100, 0, 500), rnorm(100, 5000, 500)),
    y   = c(rnorm(100, 0, 500), rnorm(100, 5000, 500))
  ),
  coords = c("x", "y"),
  crs = 3035
)

## DBSCAN: neighbours within 250 m, at least 5 points per core point
ddbs_cluster_dbscan(pts_sf, eps = 250, min_points = 5)

## K-means with 4 clusters, separately for each group
ddbs_cluster_kmeans(pts_sf, k = 4, by = "grp")

## only the cluster ids
ddbs_cluster_kmeans(pts_sf, k = 2, mode = "sf")
} # }
```
