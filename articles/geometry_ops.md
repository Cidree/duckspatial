# Geometry processing and measurements

This vignette is a tour of the main geometry operations of
{duckspatial}. If you already use {sf}, most of them will look familiar:
{duckspatial} functions are named after their {sf} equivalents,
replacing the `st_` prefix with `ddbs_`. A table with the equivalences
is at the [end of this vignette](#from-sf-to-duckspatial).

``` r

library(duckspatial)
library(dplyr)
library(sf)

countries_ddbs <- ddbs_open_dataset(
  system.file("spatial/countries.geojson", package = "duckspatial")
)

argentina_ddbs <- ddbs_open_dataset(
  system.file("spatial/argentina.geojson", package = "duckspatial")
)

rivers_ddbs <- ddbs_open_dataset(
  system.file("spatial/rivers.geojson", package = "duckspatial")
)
```

All the functions below return a lazy `duckspatial_df` by default. We
collect the results with
[`st_as_sf()`](https://r-spatial.github.io/sf/reference/st_as_sf.html)
only to plot them.

## Coordinate reference systems

[`ddbs_crs()`](https://cidree.github.io/duckspatial/reference/ddbs_crs.md)
returns the CRS of a dataset, and
[`ddbs_transform()`](https://cidree.github.io/duckspatial/reference/ddbs_transform.md)
reprojects it. Many operations, such as buffers, require a projected
CRS, so let’s reproject Argentina to POSGAR 2007 / Argentina 4
(EPSG:5346), which uses metres:

``` r

ddbs_crs(argentina_ddbs)$input
#> [1] "EPSG:4326"

argentina_proj <- ddbs_transform(argentina_ddbs, "EPSG:5346")

ddbs_crs(argentina_proj)$input
#> [1] "EPSG:5346"
```

[`ddbs_set_crs()`](https://cidree.github.io/duckspatial/reference/ddbs_set_crs.md)
assigns a CRS without transforming the coordinates, which is useful when
a file has no CRS or a wrong one.

## Validating geometries

Many operations require valid geometries.
[`ddbs_is_valid()`](https://cidree.github.io/duckspatial/reference/ddbs_geom_validation_funs.md)
adds a logical column, and
[`ddbs_make_valid()`](https://cidree.github.io/duckspatial/reference/ddbs_make_valid.md)
repairs invalid geometries:

``` r

countries_ddbs |>
  ddbs_is_valid() |>
  filter(!is_valid) |>
  select(NAME_ENGL, is_valid)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -178.91 ymin: -89.9 xmax: 180 ymax: -63.281 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   NAME_ENGL  is_valid geom                                                      
#>   <chr>      <lgl>    <wk_wkb>                                                  
#> 1 Antarctica FALSE    <POLYGON ((-57.17601 -63.28141, -56.88297 -63.52578, -56.…

countries_valid <- ddbs_make_valid(countries_ddbs)
```

Other checks are
[`ddbs_is_simple()`](https://cidree.github.io/duckspatial/reference/ddbs_geom_validation_funs.md),
[`ddbs_is_empty()`](https://cidree.github.io/duckspatial/reference/ddbs_geom_validation_funs.md),
[`ddbs_is_closed()`](https://cidree.github.io/duckspatial/reference/ddbs_geom_validation_funs.md)
and
[`ddbs_is_ring()`](https://cidree.github.io/duckspatial/reference/ddbs_geom_validation_funs.md).
[`ddbs_geometry_type()`](https://cidree.github.io/duckspatial/reference/ddbs_geometry_type.md)
returns the geometry type of each feature.

## Measurements

[`ddbs_area()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md),
[`ddbs_length()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md)
and
[`ddbs_perimeter()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md)
add a new column with the measurement. For data in a projected CRS, they
use the units of the CRS. For data in EPSG:4326, they compute it on the
ellipsoid and return metres (or square metres):

``` r

# planar area, in the units of EPSG:5346 (m2)
argentina_proj |>
  ddbs_area() |>
  select(NAME_ENGL, area)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:5346 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: 3.7386e+06 ymin: 4.1805e+06 xmax: 5.4389e+06 ymax: 7.5849e+06 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   NAME_ENGL    area geom                                                        
#>   <chr>       <dbl> <wk_wkb>                                                    
#> 1 Argentina 2.77e12 <POLYGON ((4536573 7540388, 4576354 7508904, 4603704 745632…

# ellipsoidal area, in m2
argentina_ddbs |>
  ddbs_area() |>
  select(NAME_ENGL, area)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -73.525 ymin: -52.398 xmax: -53.624 ymax: -21.818 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   NAME_ENGL    area geom                                                        
#>   <chr>       <dbl> <wk_wkb>                                                    
#> 1 Argentina 2.76e12 <POLYGON ((-62.6452 -22.25047, -62.25779 -22.53346, -61.988…
```

``` r

rivers_ddbs |>
  ddbs_length() |>
  arrange(desc(length)) |>
  select(RIVER_NAME, length) |>
  head(5)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:3035 
#> # ● Geometry column: geom 
#> # ● Geometry type: LINESTRING 
#> # ● Bounding box: xmin: 2.7669e+06 ymin: 2.2812e+06 xmax: 3.088e+06 ymax: 2.412e+06 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   RIVER_NAME  length geom                                                       
#>   <chr>        <dbl> <wk_wkb>                                                   
#> 1 Rio Sil    120300. <LINESTRING (2969767 2313167, 2967741 2311993, 2967099 231…
#> 2 Rio Nalon  106822. <LINESTRING (3087988 2345539, 3087918 2345971, 3087851 234…
#> 3 Rio Tambre  97429. <LINESTRING (2790663 2383709, 2791841 2384321, 2792737 238…
#> 4 Rio Miño    97390. <LINESTRING (2766878 2281189, 2766879 2281189, 2768866 228…
#> 5 Rio Narcea  86470. <LINESTRING (3025826 2402726, 3025160 2402316, 3024519 240…
```

[`ddbs_distance()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md)
computes the distances between all the pairs of geometries of `x` and
`y`. With `mode = "sf"` it returns a matrix, as
[`sf::st_distance()`](https://r-spatial.github.io/sf/reference/geos_measures.html).
For points in EPSG:4326, `dist_type` can be `"haversine"` or
`"spheroid"`:

``` r

cities <- data.frame(
  city = c("Buenos Aires", "Córdoba", "Ushuaia"),
  lon  = c(-58.38, -64.18, -68.30),
  lat  = c(-34.60, -31.42, -54.80)
) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326)

ddbs_distance(cities, cities, dist_type = "spheroid", mode = "sf")
#> Units: [m]
#>           [,1]      [,2]    [,3]
#> [1,]       0.0  646424.3 2372937
#> [2,]  646424.3       0.0 2617884
#> [3,] 2372937.0 2617884.5       0
```

## Geometry processing

### Buffers, centroids and hulls

``` r

argentina_buffer <- ddbs_buffer(argentina_proj, distance = 100000)
argentina_hull   <- ddbs_convex_hull(argentina_proj)
argentina_cent   <- ddbs_centroid(argentina_proj)
```

``` r

plot(st_geometry(st_as_sf(argentina_buffer)), border = "steelblue", lty = 2)
plot(st_geometry(st_as_sf(argentina_hull)), border = "orange", add = TRUE)
plot(st_geometry(st_as_sf(argentina_proj)), col = "grey90", add = TRUE)
plot(st_geometry(st_as_sf(argentina_cent)), pch = 19, col = "red", add = TRUE)
```

![](geometry_ops_files/figure-html/unnamed-chunk-8-1.png)

[`ddbs_concave_hull()`](https://cidree.github.io/duckspatial/reference/ddbs_concave_hull.md),
[`ddbs_envelope()`](https://cidree.github.io/duckspatial/reference/ddbs_envelope.md)
(bounding box),
[`ddbs_minimum_rotated_rectangle()`](https://cidree.github.io/duckspatial/reference/ddbs_minimum_rotated_rectangle.md)
and
[`ddbs_maximum_inscribed_circle()`](https://cidree.github.io/duckspatial/reference/ddbs_maximum_inscribed_circle.md)
are also available.

### Simplifying geometries

[`ddbs_simplify()`](https://cidree.github.io/duckspatial/reference/ddbs_simplify.md)
reduces the number of vertices of a geometry. The `tolerance` is in the
units of the CRS.
[`ddbs_get_npoints()`](https://cidree.github.io/duckspatial/reference/ddbs_get_npoints.md)
counts the vertices:

``` r

argentina_simple <- ddbs_simplify(argentina_proj, tolerance = 20000)

ddbs_get_npoints(argentina_proj) |> pull(npoints)
#> [1] 278
ddbs_get_npoints(argentina_simple) |> pull(npoints)
#> [1] 77
```

``` r

plot(st_geometry(st_as_sf(argentina_proj)), col = "grey90")
plot(st_geometry(st_as_sf(argentina_simple)), border = "red", add = TRUE)
```

![](geometry_ops_files/figure-html/unnamed-chunk-10-1.png)

### Generating points and Voronoi polygons

[`ddbs_generate_points()`](https://cidree.github.io/duckspatial/reference/ddbs_generate_points.md)
generates random points within the bounding box of the data.
[`ddbs_voronoi()`](https://cidree.github.io/duckspatial/reference/ddbs_voronoi.md)
needs a `MULTIPOINT`, so we merge the points with
[`ddbs_combine()`](https://cidree.github.io/duckspatial/reference/ddbs_union_funs.md)
first, and then clip the Voronoi polygons to Argentina with
[`ddbs_intersection()`](https://cidree.github.io/duckspatial/reference/ddbs_binary_funs.md):

``` r

voronoi <- argentina_proj |>
  ddbs_generate_points(n = 50) |>
  ddbs_combine() |>
  ddbs_voronoi() |>
  ddbs_dump() |>
  ddbs_intersection(argentina_proj)
```

``` r

plot(st_geometry(st_as_sf(voronoi)), col = hcl.colors(50, "Set 3"))
```

![](geometry_ops_files/figure-html/unnamed-chunk-12-1.png)

### Lines

{duckspatial} has several functions for `LINESTRING` geometries, under
the `ddbs_line_*()` prefix. For example,
[`ddbs_line_interpolate()`](https://cidree.github.io/duckspatial/reference/ddbs_line_interpolate.md)
returns the point at a given fraction of the length of each line, and
[`ddbs_line_startpoint()`](https://cidree.github.io/duckspatial/reference/ddbs_endpoint_startpoint.md)
and
[`ddbs_line_endpoint()`](https://cidree.github.io/duckspatial/reference/ddbs_endpoint_startpoint.md)
its first and last points:

``` r

river_mid   <- ddbs_line_interpolate(rivers_ddbs, fraction = 0.5)
river_start <- ddbs_line_startpoint(rivers_ddbs)
```

``` r

plot(st_geometry(st_as_sf(rivers_ddbs)), col = "steelblue")
plot(st_geometry(st_as_sf(river_start)), pch = 19, col = "darkgreen", add = TRUE)
plot(st_geometry(st_as_sf(river_mid)), pch = 19, col = "orange", add = TRUE)
```

![](geometry_ops_files/figure-html/unnamed-chunk-14-1.png)

Other line functions are
[`ddbs_line_merge()`](https://cidree.github.io/duckspatial/reference/ddbs_line_merge.md),
[`ddbs_line_substring()`](https://cidree.github.io/duckspatial/reference/ddbs_line_substring.md),
[`ddbs_line_locate_point()`](https://cidree.github.io/duckspatial/reference/ddbs_line_locate_point.md),
[`ddbs_line_node()`](https://cidree.github.io/duckspatial/reference/ddbs_line_node.md)
and
[`ddbs_polygonize()`](https://cidree.github.io/duckspatial/reference/ddbs_polygonize.md).

### Affine transformations

[`ddbs_rotate()`](https://cidree.github.io/duckspatial/reference/ddbs_rotate.md),
[`ddbs_scale()`](https://cidree.github.io/duckspatial/reference/ddbs_scale.md),
[`ddbs_shift()`](https://cidree.github.io/duckspatial/reference/ddbs_shift.md),
[`ddbs_shear()`](https://cidree.github.io/duckspatial/reference/ddbs_shear.md)
and
[`ddbs_flip()`](https://cidree.github.io/duckspatial/reference/ddbs_flip.md)
transform the coordinates of the geometries:

``` r

argentina_rotated <- ddbs_rotate(argentina_proj, angle = 45)
argentina_shifted <- ddbs_shift(argentina_proj, dx = 1500000, dy = 0)
```

``` r

plot(
  st_geometry(st_as_sf(argentina_shifted)),
  xlim = c(3e6, 7.5e6), border = "red"
)
plot(st_geometry(st_as_sf(argentina_proj)), col = "grey90", add = TRUE)
plot(st_geometry(st_as_sf(argentina_rotated)), border = "steelblue", add = TRUE)
```

![](geometry_ops_files/figure-html/unnamed-chunk-16-1.png)

### Dissolving geometries

[`ddbs_union()`](https://cidree.github.io/duckspatial/reference/ddbs_union_funs.md)
merges all the geometries into one, and
[`ddbs_union_agg()`](https://cidree.github.io/duckspatial/reference/ddbs_union_funs.md)
merges them by group:

``` r

world <- ddbs_union(countries_valid)
world
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geom 
#> # ● Geometry type: MULTIPOLYGON 
#> # ● Bounding box: xmin: -178.91 ymin: -89.9 xmax: 180 ymax: 83.652 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 1
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   geom                                                                          
#>   <wk_wkb>                                                                      
#> 1 <MULTIPOLYGON (((-148.8727 -85.21352, -150.1968 -85.49222, -151.2143 -85.4843…
```

## From {sf} to {duckspatial}

This table lists the {duckspatial} equivalents of the most common {sf}
functions. See the
[reference](https://cidree.github.io/duckspatial/reference/index.html)
for the full list.

| {sf} | {duckspatial} |
|----|----|
| [`st_read()`](https://r-spatial.github.io/sf/reference/st_read.html) | [`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md), [`ddbs_read_table()`](https://cidree.github.io/duckspatial/reference/ddbs_read_table.md) |
| [`st_write()`](https://r-spatial.github.io/sf/reference/st_write.html) | [`ddbs_write_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_write_dataset.md), [`ddbs_write_table()`](https://cidree.github.io/duckspatial/reference/ddbs_write_table.md) |
| [`st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html) | [`ddbs_crs()`](https://cidree.github.io/duckspatial/reference/ddbs_crs.md) |
| [`st_transform()`](https://r-spatial.github.io/sf/reference/st_transform.html) | [`ddbs_transform()`](https://cidree.github.io/duckspatial/reference/ddbs_transform.md) |
| [`st_set_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html) | [`ddbs_set_crs()`](https://cidree.github.io/duckspatial/reference/ddbs_set_crs.md) |
| [`st_is_valid()`](https://r-spatial.github.io/sf/reference/valid.html), [`st_make_valid()`](https://r-spatial.github.io/sf/reference/valid.html) | [`ddbs_is_valid()`](https://cidree.github.io/duckspatial/reference/ddbs_geom_validation_funs.md), [`ddbs_make_valid()`](https://cidree.github.io/duckspatial/reference/ddbs_make_valid.md) |
| [`st_area()`](https://r-spatial.github.io/sf/reference/geos_measures.html), [`st_length()`](https://r-spatial.github.io/sf/reference/geos_measures.html), [`st_perimeter()`](https://r-spatial.github.io/sf/reference/geos_measures.html) | [`ddbs_area()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md), [`ddbs_length()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md), [`ddbs_perimeter()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md) |
| [`st_distance()`](https://r-spatial.github.io/sf/reference/geos_measures.html) | [`ddbs_distance()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md) |
| [`st_buffer()`](https://r-spatial.github.io/sf/reference/geos_unary.html) | [`ddbs_buffer()`](https://cidree.github.io/duckspatial/reference/ddbs_buffer.md) |
| [`st_centroid()`](https://r-spatial.github.io/sf/reference/geos_unary.html) | [`ddbs_centroid()`](https://cidree.github.io/duckspatial/reference/ddbs_centroid.md) |
| [`st_convex_hull()`](https://r-spatial.github.io/sf/reference/geos_unary.html), [`st_concave_hull()`](https://r-spatial.github.io/sf/reference/geos_unary.html) | [`ddbs_convex_hull()`](https://cidree.github.io/duckspatial/reference/ddbs_convex_hull.md), [`ddbs_concave_hull()`](https://cidree.github.io/duckspatial/reference/ddbs_concave_hull.md) |
| [`st_simplify()`](https://r-spatial.github.io/sf/reference/geos_unary.html) | [`ddbs_simplify()`](https://cidree.github.io/duckspatial/reference/ddbs_simplify.md) |
| [`st_voronoi()`](https://r-spatial.github.io/sf/reference/geos_unary.html) | [`ddbs_voronoi()`](https://cidree.github.io/duckspatial/reference/ddbs_voronoi.md) |
| [`st_union()`](https://r-spatial.github.io/sf/reference/geos_combine.html) | [`ddbs_union()`](https://cidree.github.io/duckspatial/reference/ddbs_union_funs.md), [`ddbs_union_agg()`](https://cidree.github.io/duckspatial/reference/ddbs_union_funs.md) |
| [`st_combine()`](https://r-spatial.github.io/sf/reference/geos_combine.html) | [`ddbs_combine()`](https://cidree.github.io/duckspatial/reference/ddbs_union_funs.md) |
| [`st_cast()`](https://r-spatial.github.io/sf/reference/st_cast.html) | [`ddbs_dump()`](https://cidree.github.io/duckspatial/reference/ddbs_dump.md), [`ddbs_multi()`](https://cidree.github.io/duckspatial/reference/ddbs_multi.md) |
| [`st_intersection()`](https://r-spatial.github.io/sf/reference/geos_binary_ops.html), [`st_difference()`](https://r-spatial.github.io/sf/reference/geos_binary_ops.html), [`st_sym_difference()`](https://r-spatial.github.io/sf/reference/geos_binary_ops.html) | [`ddbs_intersection()`](https://cidree.github.io/duckspatial/reference/ddbs_binary_funs.md), [`ddbs_difference()`](https://cidree.github.io/duckspatial/reference/ddbs_binary_funs.md), [`ddbs_sym_difference()`](https://cidree.github.io/duckspatial/reference/ddbs_binary_funs.md) |
| [`st_crop()`](https://r-spatial.github.io/sf/reference/st_crop.html) | [`ddbs_crop()`](https://cidree.github.io/duckspatial/reference/ddbs_binary_funs.md) |
| [`st_bbox()`](https://r-spatial.github.io/sf/reference/st_bbox.html) | [`ddbs_bbox()`](https://cidree.github.io/duckspatial/reference/ddbs_bbox.md) |
| [`st_boundary()`](https://r-spatial.github.io/sf/reference/geos_unary.html) | [`ddbs_boundary()`](https://cidree.github.io/duckspatial/reference/ddbs_boundary.md) |
| [`st_coordinates()`](https://r-spatial.github.io/sf/reference/st_coordinates.html) | [`ddbs_x()`](https://cidree.github.io/duckspatial/reference/ddbs_xy.md), [`ddbs_y()`](https://cidree.github.io/duckspatial/reference/ddbs_xy.md) |
| [`st_join()`](https://r-spatial.github.io/sf/reference/st_join.html), [`st_filter()`](https://r-spatial.github.io/sf/reference/st_join.html) | [`ddbs_join()`](https://cidree.github.io/duckspatial/reference/ddbs_join.md), [`ddbs_filter()`](https://cidree.github.io/duckspatial/reference/ddbs_filter.md) |
| [`st_intersects()`](https://r-spatial.github.io/sf/reference/geos_binary_pred.html), [`st_within()`](https://r-spatial.github.io/sf/reference/geos_binary_pred.html), … | [`ddbs_predicate()`](https://cidree.github.io/duckspatial/reference/ddbs_predicate.md), [`ddbs_intersects()`](https://cidree.github.io/duckspatial/reference/ddbs_predicate.md), [`ddbs_within()`](https://cidree.github.io/duckspatial/reference/ddbs_predicate.md), … |
| [`st_interpolate_aw()`](https://r-spatial.github.io/sf/reference/interpolate_aw.html) | [`ddbs_interpolate_aw()`](https://cidree.github.io/duckspatial/reference/ddbs_interpolate_aw.md) |
| [`st_drop_geometry()`](https://r-spatial.github.io/sf/reference/st_geometry.html) | [`ddbs_drop_geometry()`](https://cidree.github.io/duckspatial/reference/ddbs_drop_geometry.md) |
