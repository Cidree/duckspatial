# Using duckspatial with dplyr

A `duckspatial_df` is a lazy table of {dbplyr}, with extra information
about its geometry column and CRS. This means that most {dplyr} verbs
work on it: they are translated to SQL and run inside DuckDB, and the
result is still a `duckspatial_df`. This vignette shows how to combine
{dplyr} with {duckspatial}.

``` r

library(duckspatial)
library(dplyr)

countries_ddbs <- ddbs_open_dataset(
  system.file("spatial/countries.geojson", package = "duckspatial")
)

points_ddbs <- ddbs_open_dataset(
  system.file("spatial/points.gpkg", package = "duckspatial")
)
```

## Supported verbs

The usual single-table verbs keep the spatial information:

``` r

countries_ddbs |>
  filter(substr(NAME_ENGL, 1, 1) == "S") |>
  select(ISO3_CODE, NAME_ENGL) |>
  rename(name = NAME_ENGL) |>
  arrange(name)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -172.81 ymin: -54.87 xmax: 160.85 ymax: 80.059 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>    ISO3_CODE name                                         geom                  
#>    <chr>     <chr>                                        <wk_wkb>              
#>  1 BLM       Saint Barthélemy                             <POLYGON ((-62.8908 1…
#>  2 SHN       Saint Helena, Ascension and Tristan Da Cunha <POLYGON ((-5.67394 -…
#>  3 KNA       Saint Kitts and Nevis                        <POLYGON ((-62.69436 …
#>  4 LCA       Saint Lucia                                  <POLYGON ((-61.07941 …
#>  5 SPM       Saint Pierre and Miquelon                    <POLYGON ((-56.24425 …
#>  6 VCT       Saint Vincent and The Grenadines             <POLYGON ((-61.14376 …
#>  7 WSM       Samoa                                        <POLYGON ((-172.3048 …
#>  8 SMR       San Marino                                   <POLYGON ((12.41759 4…
#>  9 SAU       Saudi Arabia                                 <POLYGON ((46.55304 2…
#> 10 XM        Scarborough Reef                             <POLYGON ((117.7097 1…
#> # ℹ more rows
```

Note that
[`select()`](https://dplyr.tidyverse.org/reference/select.html) always
keeps the geometry column, even if you don’t select it, as
[`select()`](https://dplyr.tidyverse.org/reference/select.html) does
with `sf` objects. To drop it, use
[`ddbs_drop_geometry()`](https://cidree.github.io/duckspatial/reference/ddbs_drop_geometry.md),
which returns a lazy table without geometry:

``` r

countries_ddbs |>
  ddbs_drop_geometry() |>
  select(ISO3_CODE, NAME_ENGL)
#> # A query:  ?? x 2
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>    ISO3_CODE NAME_ENGL           
#>    <chr>     <chr>               
#>  1 ARG       Argentina           
#>  2 ASM       American Samoa      
#>  3 AUT       Austria             
#>  4 ATA       Antarctica          
#>  5 AND       Andorra             
#>  6 ARE       United Arab Emirates
#>  7 AFG       Afghanistan         
#>  8 ATG       Antigua and Barbuda 
#>  9 AIA       Anguilla            
#> 10 ALB       Albania             
#> # ℹ more rows
```

[`count()`](https://dplyr.tidyverse.org/reference/count.html) also
returns a table without geometry.
[`distinct()`](https://dplyr.tidyverse.org/reference/distinct.html)
keeps the geometry only if the geometry column is among the selected
columns.

The supported verbs are
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html),
[`select()`](https://dplyr.tidyverse.org/reference/select.html),
[`rename()`](https://dplyr.tidyverse.org/reference/rename.html),
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html),
[`arrange()`](https://dplyr.tidyverse.org/reference/arrange.html),
[`slice()`](https://dplyr.tidyverse.org/reference/slice.html),
[`head()`](https://rspatial.github.io/terra/reference/headtail.html),
[`distinct()`](https://dplyr.tidyverse.org/reference/distinct.html),
[`count()`](https://dplyr.tidyverse.org/reference/count.html),
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html),
[`ungroup()`](https://dplyr.tidyverse.org/reference/group_by.html),
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html),
and the joins
[`left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html),
[`inner_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html),
[`right_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html)
and
[`full_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html).
Some verbs are not available for lazy tables in {dbplyr}, such as
[`slice_head()`](https://dplyr.tidyverse.org/reference/slice.html); use
[`head()`](https://rspatial.github.io/terra/reference/headtail.html)
instead.

## Mixing verbs and `ddbs_*()` functions

Since `ddbs_*()` functions take and return `duckspatial_df` objects,
they can be used in the same pipe as {dplyr} verbs:

``` r

countries_ddbs |>
  filter(ISO3_CODE %in% c("ESP", "PRT")) |>
  ddbs_transform("EPSG:3035") |>
  ddbs_buffer(distance = 10000) |>
  ddbs_area() |>
  mutate(area_km2 = area / 1e6) |>
  select(NAME_ENGL, area_km2)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:3035 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: 2.6267e+06 ymin: 1.5735e+06 xmax: 3.7758e+06 ymax: 2.4743e+06 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   NAME_ENGL area_km2 geom                                                       
#>   <chr>        <dbl> <wk_wkb>                                                   
#> 1 Spain      531609. <POLYGON ((2767669 2376675, 2763740 2379144, 2762218 23803…
#> 2 Portugal   106490. <POLYGON ((2787964 1743469, 2787860 1741524, 2787380 17396…
```

## Spatial functions inside `mutate()` and `summarise()`

When {duckspatial} creates a connection, it also registers some DuckDB
macros with the same names as their `ddbs_*()` functions. These macros
take a geometry column, so you can use them inside
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html),
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) or
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html),
like you would use
[`sf::st_area()`](https://r-spatial.github.io/sf/reference/geos_measures.html)
inside
[`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html):

``` r

countries_ddbs |>
  mutate(
    area_km2 = ddbs_area(geom) / 1e6,
    centroid = ddbs_centroid(geom)
  ) |>
  filter(area_km2 > 5e6) |>
  select(NAME_ENGL, area_km2, centroid)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -178.91 ymin: -89.9 xmax: 180 ymax: 77.708 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 4
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   NAME_ENGL           area_km2 centroid                      geom               
#>   <chr>                  <dbl> <wk_wkb>                      <wk_wkb>           
#> 1 Antarctica         12383030. <POINT (32.17089 -77.08226)>  <POLYGON ((-57.176…
#> 2 Australia           7610349. <POINT (134.3621 -25.57044)>  <POLYGON ((143.774…
#> 3 Brazil              8481088. <POINT (-53.08635 -10.77059)> <POLYGON ((-56.477…
#> 4 China               9313529. <POINT (103.8954 36.62267)>   <POLYGON ((130.633…
#> 5 Canada              8990324. <POINT (-99.37691 58.67603)>  <POLYGON ((-67.270…
#> 6 Russian Federation 16532227. <POINT (99.13661 61.67159)>   <POLYGON ((130.674…
#> 7 United States       7975463. <POINT (-99.12325 39.52204)>  <POLYGON ((-67.270…
```

[`ddbs_area()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md),
[`ddbs_length()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md)
and
[`ddbs_perimeter()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md)
return metres (or square metres) for data in EPSG:4326, and the units of
the CRS otherwise. The available macros are:

| Category | Macros |
|----|----|
| Validation | `ddbs_is_valid`, `ddbs_is_simple`, `ddbs_is_closed`, `ddbs_is_ring`, `ddbs_is_empty`, `ddbs_geometry_type` |
| Measurement | `ddbs_area`, `ddbs_length`, `ddbs_perimeter` |
| Aggregation | `ddbs_union_agg`, `ddbs_union`, `ddbs_intersection_agg` |
| Coordinates | `ddbs_x`, `ddbs_y`, `ddbs_z`, `ddbs_m`, `ddbs_has_z`, `ddbs_has_m` |
| Formats | `ddbs_as_text`, `ddbs_as_wkb`, `ddbs_as_hexwkb`, `ddbs_as_geojson` |
| Processing | `ddbs_buffer`, `ddbs_centroid`, `ddbs_concave_hull`, `ddbs_convex_hull`, `ddbs_boundary`, `ddbs_exterior_ring`, `ddbs_voronoi`, `ddbs_build_area`, `ddbs_line_node`, `ddbs_reduce_precision`, `ddbs_reverse`, `ddbs_normalize` |
| Extent | `ddbs_bbox` |

Any other function of DuckDB’s spatial extension can be used in the same
way, with its SQL name (e.g. `ST_NPoints(geom)`). See the list of
functions in the [DuckDB
documentation](https://duckdb.org/docs/stable/core_extensions/spatial/functions).

> **Warning**
>
> Don’t reproject the geometry column inside
> [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
> (e.g. `mutate(geom = ST_Transform(geom, ...))`): {duckspatial} cannot
> know the new CRS, so it sets the CRS to `NA` with a warning. Use
> [`ddbs_transform()`](https://cidree.github.io/duckspatial/reference/ddbs_transform.md)
> instead.

### Grouped aggregation

[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) and
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
can aggregate geometries with an aggregation macro. For example, merging
the points of each class into a single `MULTIPOINT` and computing its
convex hull:

``` r

points_ddbs |>
  group_by(class) |>
  summarise(
    n    = n(),
    geom = ddbs_union_agg(geom)
  ) |>
  ddbs_convex_hull()
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -179.91 ymin: -89.933 xmax: 179.46 ymax: 89.957 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   class     n geom                                                              
#>   <chr> <dbl> <wk_wkb>                                                          
#> 1 C       316 <POLYGON ((55.46446 -89.93277, -81.31697 -89.34431, -129.4275 -82…
#> 2 A       337 <POLYGON ((-66.50611 -89.77094, -122.7742 -89.72203, -179.914 -84…
#> 3 B       347 <POLYGON ((146.4993 -89.72391, -92.85908 -88.55464, -149.8697 -87…
```

`ddbs_union_agg(x, by = ...)` does the same in a single call.

## Joining tables

Attribute joins between two `duckspatial_df`, or between a
`duckspatial_df` and a lazy table, work as in {dplyr}. When both tables
have a geometry column with the same name, the result keeps the geometry
of `x`, as
[`sf::st_join()`](https://r-spatial.github.io/sf/reference/st_join.html)
does:

``` r

country_stats <- countries_ddbs |>
  ddbs_area() |>
  ddbs_drop_geometry() |>
  select(ISO3_CODE, area)

countries_ddbs |>
  left_join(country_stats, by = "ISO3_CODE") |>
  select(NAME_ENGL, area)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -178.91 ymin: -89.9 xmax: 180 ymax: 83.652 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>    NAME_ENGL               area geom                                            
#>    <chr>                  <dbl> <wk_wkb>                                        
#>  1 Argentina            2.76e12 <POLYGON ((-62.6452 -22.25047, -62.25779 -22.53…
#>  2 American Samoa       1.24e 8 <POLYGON ((-170.6283 -14.27549, -170.7408 -14.3…
#>  3 Austria              8.39e10 <POLYGON ((16.94028 48.61725, 16.94978 48.53579…
#>  4 Antarctica           1.24e13 <POLYGON ((-57.17601 -63.28141, -56.88297 -63.5…
#>  5 Andorra              3.83e 8 <POLYGON ((1.7258 42.5044, 1.46852 42.44399, 1.…
#>  6 United Arab Emirates 7.08e10 <POLYGON ((56.37424 24.98035, 56.12243 24.75543…
#>  7 Afghanistan          6.42e11 <POLYGON ((74.88986 37.23409, 74.51287 37.23099…
#>  8 Antigua and Barbuda  2.59e 8 <POLYGON ((-61.69023 17.03015, -61.83289 17.002…
#>  9 Anguilla             9.45e 7 <POLYGON ((-63.09693 18.19653, -63.09549 18.236…
#> 10 Albania              2.87e10 <POLYGON ((20.0763 42.55582, 20.26541 42.40026,…
#> # ℹ more rows
```

For joins based on the location of the geometries, use
[`ddbs_join()`](https://cidree.github.io/duckspatial/reference/ddbs_join.md)
(see
[`vignette("spatial_joins")`](https://cidree.github.io/duckspatial/articles/spatial_joins.md)).

## Collecting the result

A `duckspatial_df` is only loaded into R when you collect it.
[`collect()`](https://dplyr.tidyverse.org/reference/compute.html) and
[`ddbs_collect()`](https://cidree.github.io/duckspatial/reference/ddbs_collect.md)
support several output formats with the `as` argument:

| `as`             | Output                                          |
|------------------|-------------------------------------------------|
| `"sf"` (default) | An `sf` object                                  |
| `"tibble"`       | A tibble without the geometry column            |
| `"raw"`          | A tibble with the geometry as WKB (raw vectors) |
| `"geoarrow"`     | A tibble with the geometry as a `geoarrow_vctr` |

``` r

countries_ddbs |>
  filter(ISO3_CODE == "ESP") |>
  ddbs_collect(as = "tibble")
#> # A tibble: 1 × 7
#>   OGC_FID CNTR_ID NAME_ENGL ISO3_CODE CNTR_NAME FID   date      
#>     <dbl> <chr>   <chr>     <chr>     <chr>     <chr> <date>    
#> 1      63 ES      Spain     ESP       España    ES    2021-01-01
```

[`sf::st_as_sf()`](https://r-spatial.github.io/sf/reference/st_as_sf.html)
always returns an `sf` object. The default of `as` can be changed for
the whole session with `ddbs_options(output_type = ...)`.
