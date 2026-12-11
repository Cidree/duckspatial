# Spatial clustering

> **Note**
>
> The clustering functions are only available in the development version
> of {duckspatial}, not in the CRAN release yet. Install it from GitHub
> with `pak::pak("Cidree/duckspatial")`.

{duckspatial} can group geometries into clusters with two algorithms:

- [`ddbs_cluster_dbscan()`](https://cidree.github.io/duckspatial/reference/ddbs_cluster_funs.md):
  density-based clustering (DBSCAN). It finds groups of geometries that
  are close to each other, and marks the isolated ones as noise. You
  don’t need to choose the number of clusters.
- [`ddbs_cluster_kmeans()`](https://cidree.github.io/duckspatial/reference/ddbs_cluster_funs.md):
  K-means clustering. It splits the geometries into `k` clusters.

Both add a column with the cluster id of each geometry. Distances are
planar, in the units of the CRS, so use a projected CRS.

``` r

library(duckspatial)
library(dplyr)
library(sf)
```

## Sample data

We simulate 300 points around three centres, plus 30 points scattered
randomly, in a projected CRS (units in metres). Each point belongs to a
`region`:

``` r

set.seed(1)

centres <- data.frame(
  cx = c(0, 30000, 60000),
  cy = c(0, 40000, 0)
)

clustered <- do.call(rbind, lapply(1:3, function(i) {
  data.frame(
    x = rnorm(100, centres$cx[i], 4000),
    y = rnorm(100, centres$cy[i], 4000)
  )
}))

noise <- data.frame(
  x = runif(30, -20000, 80000),
  y = runif(30, -20000, 60000)
)

points_sf <- rbind(clustered, noise) |>
  mutate(region = ifelse(x < 30000, "west", "east")) |>
  st_as_sf(coords = c("x", "y"), crs = 3857)

plot(st_geometry(points_sf), pch = 20)
```

![](clustering_files/figure-html/unnamed-chunk-2-1.png)

## DBSCAN

DBSCAN has two parameters:

- `eps`: the maximum distance between two geometries for them to be
  neighbours.
- `min_points`: the minimum number of neighbours (including the geometry
  itself) for a geometry to be the core of a cluster.

``` r

points_dbscan <- ddbs_cluster_dbscan(
  points_sf,
  eps        = 3000,
  min_points = 5
)
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmpB4H0WM/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.

points_dbscan
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:3857 
#> # ● Geometry column: geometry 
#> # ● Geometry type: POINT 
#> # ● Bounding box: xmin: -16999 ymin: -18516 xmax: 79627 ymax: 57027 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>    region cluster_id geometry                     
#>    <chr>       <int> <wk_wkb>                     
#>  1 west            0 <POINT (-2505.815 -2481.467)>
#>  2 west            0 <POINT (734.5733 168.4635)>  
#>  3 west            0 <POINT (-3342.514 -3643.687)>
#>  4 west            0 <POINT (6381.123 632.1151)>  
#>  5 west            0 <POINT (1318.031 -2618.339)> 
#>  6 west            0 <POINT (-3281.874 7069.149)> 
#>  7 west            0 <POINT (1949.716 2866.83)>   
#>  8 west            0 <POINT (2953.299 3640.697)>  
#>  9 west            0 <POINT (2303.125 1536.741)>  
#> 10 west            0 <POINT (-1221.554 6728.704)> 
#> # ℹ more rows
```

Clusters are numbered from 0. Geometries that don’t belong to any
cluster (noise) get `NA`:

``` r

points_dbscan |>
  count(cluster_id)
#> # A query:  ?? x 2
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   cluster_id     n
#>        <int> <dbl>
#> 1         NA    46
#> 2          0   100
#> 3          1    91
#> 4          2    93
```

``` r

points_dbscan_sf <- st_as_sf(points_dbscan)
points_dbscan_sf$cluster_id <- factor(points_dbscan_sf$cluster_id)

plot(
  points_dbscan_sf["cluster_id"],
  pch = 20,
  main = "DBSCAN clusters (noise in white)"
)
```

![](clustering_files/figure-html/unnamed-chunk-5-1.png)

## K-means

K-means needs the number of clusters, `k`. Unlike DBSCAN, every geometry
is assigned to a cluster:

``` r

points_kmeans <- ddbs_cluster_kmeans(points_sf, k = 3)

points_kmeans |>
  count(cluster_id)
#> # A query:  ?? x 2
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   cluster_id     n
#>        <int> <dbl>
#> 1          0    71
#> 2          1    41
#> 3          2   218
```

``` r

points_kmeans_sf <- st_as_sf(points_kmeans)
points_kmeans_sf$cluster_id <- factor(points_kmeans_sf$cluster_id)

plot(
  points_kmeans_sf["cluster_id"],
  pch = 20,
  main = "K-means clusters"
)
```

![](clustering_files/figure-html/unnamed-chunk-7-1.png)

Here K-means didn’t find the three groups: it split one of them in two,
and merged the other two. K-means can converge to a local optimum,
depending on the initial centres, and it assigns the scattered points to
the nearest cluster. For data like this, with dense groups and noise,
DBSCAN is a better choice. K-means is more useful to split the data into
a fixed number of compact groups, for example to divide a study area
into compact zones.

## Clustering by group

With the `by` argument, the geometries are clustered separately within
each group, and the cluster ids restart at 0 in each group:

``` r

ddbs_cluster_kmeans(points_sf, k = 2, by = "region") |>
  count(region, cluster_id) |>
  arrange(region, cluster_id)
#> # A query:    ?? x 3
#> # Database:   DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#> # Ordered by: region, cluster_id
#>   region cluster_id     n
#>   <chr>       <int> <dbl>
#> 1 east            0    58
#> 2 east            1   109
#> 3 west            0   110
#> 4 west            1    53
```

## From clusters to polygons

The result is a `duckspatial_df`, so we can continue the analysis inside
DuckDB. For example, we can drop the noise, merge the points of each
cluster, and compute the convex hull of each cluster:

``` r

cluster_hulls <- points_dbscan |>
  filter(!is.na(cluster_id)) |>
  ddbs_union_agg(by = "cluster_id") |>
  ddbs_convex_hull() |>
  ddbs_area()

cluster_hulls
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:3857 
#> # ● Geometry column: geometry 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -8858.8 ymin: -7657.4 xmax: 69786 ymax: 47885 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   cluster_id       area geometry                                                
#>        <int>      <dbl> <wk_wkb>                                                
#> 1          0 198982791. <POLYGON ((-658.0944 -7657.438, -6094.267 -5869, -6601.…
#> 2          1 180011202. <POLYGON ((31498.9 32324.36, 26240.68 34546.83, 20843.5…
#> 3          2 170463396. <POLYGON ((58570.8 -5506.077, 58533.48 -5490.845, 56988…
```

``` r

plot(st_geometry(st_as_sf(cluster_hulls)), border = "red", lwd = 2)
plot(st_geometry(points_sf), pch = 20, cex = 0.6, add = TRUE)
```

![](clustering_files/figure-html/unnamed-chunk-10-1.png)

## Output modes

Like the other {duckspatial} functions, the clustering functions accept
`sf` objects, `duckspatial_df` objects or table names, and can write the
result to a table with `name`. With `mode = "sf"`, they return only the
vector of cluster ids, so you can add it to your `sf` object:

``` r

points_sf$cluster_id <- ddbs_cluster_dbscan(
  points_sf,
  eps        = 3000,
  min_points = 5,
  mode       = "sf"
)

head(points_sf)
#> Simple feature collection with 6 features and 2 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: -3342.514 ymin: -3643.687 xmax: 6381.123 ymax: 7069.149
#> Projected CRS: WGS 84 / Pseudo-Mercator
#>   region                    geometry cluster_id
#> 1   west POINT (-2505.815 -2481.467)          0
#> 2   west   POINT (734.5733 168.4635)          0
#> 3   west POINT (-3342.514 -3643.687)          0
#> 4   west   POINT (6381.123 632.1151)          0
#> 5   west  POINT (1318.031 -2618.339)          0
#> 6   west  POINT (-3281.874 7069.149)          0
```
