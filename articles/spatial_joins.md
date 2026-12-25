# Spatial joins, filters and predicates

This vignette shows how to combine two spatial datasets based on the
spatial relationship between their geometries. {duckspatial} provides
three related functions:

| Function | Equivalent in {sf} | What it returns |
|----|----|----|
| [`ddbs_join()`](https://cidree.github.io/duckspatial/reference/ddbs_join.md) | [`sf::st_join()`](https://r-spatial.github.io/sf/reference/st_join.html) | The rows of `x`, with the attributes of the matching rows of `y` |
| [`ddbs_filter()`](https://cidree.github.io/duckspatial/reference/ddbs_filter.md) | [`sf::st_filter()`](https://r-spatial.github.io/sf/reference/st_join.html) | The rows of `x` that match at least one row of `y` |
| [`ddbs_predicate()`](https://cidree.github.io/duckspatial/reference/ddbs_predicate.md) | [`sf::st_intersects()`](https://r-spatial.github.io/sf/reference/geos_binary_pred.html), [`sf::st_within()`](https://r-spatial.github.io/sf/reference/geos_binary_pred.html), … | The pairs of matching rows (sparse list or dense matrix) |

All three run inside DuckDB and accept the same inputs: `duckspatial_df`
objects, `sf` objects, or names of tables stored in a DuckDB connection.

## Setup

``` r

library(duckspatial)
library(dplyr)
library(sf)

# polygons
countries_ddbs <- ddbs_open_dataset(
  system.file("spatial/countries.geojson", package = "duckspatial")
)

# random points
set.seed(42)
n <- 10000
points_sf <- data.frame(
  id = 1:n,
  x  = runif(n, min = -180, max = 180),
  y  = runif(n, min =  -90, max =  90)
) |>
  st_as_sf(coords = c("x", "y"), crs = 4326)
```

## Spatial join

[`ddbs_join()`](https://cidree.github.io/duckspatial/reference/ddbs_join.md)
adds to each geometry of `x` the attributes of the geometries of `y`
that satisfy a spatial predicate (`join`, `"intersects"` by default).
Here we find in which country each point falls:

``` r

points_countries <- ddbs_join(
  x    = points_sf,
  y    = countries_ddbs,
  join = "within"
)

points_countries
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geometry 
#> # ● Geometry type: POINT 
#> # ● Bounding box: xmin: -165.64 ymin: -85.069 xmax: 179.75 ymax: 82.525 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 9
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2/:memory:]
#>       id geometry OGC_FID CNTR_ID NAME_ENGL ISO3_CODE CNTR_NAME FID   date      
#>    <int> <wk_wkb>   <dbl> <chr>   <chr>     <chr>     <chr>     <chr> <date>    
#>  1   708 <POINT …       0 AR      Argentina ARG       Argentina AR    2021-01-01
#>  2  3041 <POINT …       0 AR      Argentina ARG       Argentina AR    2021-01-01
#>  3  9309 <POINT …       0 AR      Argentina ARG       Argentina AR    2021-01-01
#>  4  2446 <POINT …       0 AR      Argentina ARG       Argentina AR    2021-01-01
#>  5  8456 <POINT …       0 AR      Argentina ARG       Argentina AR    2021-01-01
#>  6  2707 <POINT …       0 AR      Argentina ARG       Argentina AR    2021-01-01
#>  7  2830 <POINT …       0 AR      Argentina ARG       Argentina AR    2021-01-01
#>  8  7438 <POINT …       0 AR      Argentina ARG       Argentina AR    2021-01-01
#>  9  6245 <POINT …       0 AR      Argentina ARG       Argentina AR    2021-01-01
#> 10  6635 <POINT …       0 AR      Argentina ARG       Argentina AR    2021-01-01
#> # ℹ more rows
```

Note that `x` is an `sf` object and `y` a `duckspatial_df`: you can mix
both. The output is a lazy `duckspatial_df`, so we can keep working on
it inside DuckDB. For example, counting how many points fall in each
country:

``` r

points_countries |>
  count(NAME_ENGL, sort = TRUE) |>
  head()
#> # A query:    ?? x 2
#> # Database:   DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2/:memory:]
#> # Ordered by: desc(n)
#>   NAME_ENGL              n
#>   <chr>              <dbl>
#> 1 Antarctica           662
#> 2 Russian Federation   437
#> 3 Canada               220
#> 4 China                150
#> 5 Australia            124
#> 6 United States        111
```

Points that fall in the ocean are not in the result, because
[`ddbs_join()`](https://cidree.github.io/duckspatial/reference/ddbs_join.md)
performs an inner join.

### Getting an `sf` object

To get the result as an `sf` object, collect it with
[`ddbs_collect()`](https://cidree.github.io/duckspatial/reference/ddbs_collect.md)
or use `mode = "sf"`:

``` r

points_countries_sf <- ddbs_join(
  x    = points_sf,
  y    = countries_ddbs,
  join = "within",
  mode = "sf"
)

plot(points_countries_sf["NAME_ENGL"], pch = 20, cex = 0.3, key.pos = NULL)
```

![](spatial_joins_files/figure-html/unnamed-chunk-4-1.png)

### Spatial predicates

The `join` argument accepts the following predicates. For two geometries
`a` (from `x`) and `b` (from `y`):

| `join` | Whether… |
|----|----|
| `"intersects"` | a intersects b |
| `"intersects_extent"` | the bounding boxes of a and b intersect |
| `"contains"` | a contains b |
| `"contains_properly"` | a contains b, and b does not touch the boundary of a |
| `"within"` | a is within b |
| `"within_properly"` | a is within b, and does not touch the boundary of b |
| `"covers"` | a covers b |
| `"covered_by"` | a is covered by b |
| `"overlaps"` | a overlaps b |
| `"touches"` | a touches b |
| `"crosses"` | a crosses b |
| `"equals"` | a is equal to b |
| `"disjoint"` | a and b do not share any point |
| `"dwithin"` | a is within `distance` of b |

The `"dwithin"` predicate needs a `distance`. Its units are metres for
geographic CRSs (lon/lat), and the units of the CRS for projected CRSs.
Note that on a geographic CRS it only supports `POINT` geometries. For
example, to find the pairs of points that are within 50 km of each
other:

``` r

ddbs_join(
  x        = points_sf,
  y        = points_sf,
  join     = "dwithin",
  distance = 50000
) |>
  filter(id != id_1)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geometry 
#> # ● Geometry type: POINT 
#> # ● Bounding box: xmin: -179.75 ymin: -89.995 xmax: 179.94 ymax: 89.999 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2/:memory:]
#>       id geometry                       id_1
#>    <int> <wk_wkb>                      <int>
#>  1   662 <POINT (144.3866 -87.65362)>     21
#>  2   693 <POINT (135.5165 -88.07146)>     21
#>  3   864 <POINT (-105.0288 48.25659)>     38
#>  4  1949 <POINT (170.4508 70.82482)>      49
#>  5  1831 <POINT (-119.1035 -84.45309)>    82
#>  6   583 <POINT (61.99783 88.09943)>      91
#>  7   423 <POINT (172.5025 -88.43336)>    105
#>  8   557 <POINT (149.9216 -88.58379)>    105
#>  9  1886 <POINT (84.18431 -51.98433)>    108
#> 10  1512 <POINT (-178.2881 -86.38619)>   110
#> # ℹ more rows
```

Since both tables have a column called `id`, the column of `y` is
renamed to `id_1`.

## Spatial filter

When you only need to keep the geometries of `x` that match `y`, without
adding the attributes of `y`, use
[`ddbs_filter()`](https://cidree.github.io/duckspatial/reference/ddbs_filter.md).
Here we keep the points that fall in South America:

``` r

south_america <- countries_ddbs |>
  filter(ISO3_CODE %in% c(
    "ARG", "BOL", "BRA", "CHL", "COL", "ECU",
    "GUY", "PRY", "PER", "SUR", "URY", "VEN"
  ))

points_sa <- ddbs_filter(
  x         = points_sf,
  y         = south_america,
  predicate = "intersects"
)

points_sa
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geometry 
#> # ● Geometry type: POINT 
#> # ● Bounding box: xmin: -80.965 ymin: -53.82 xmax: -35.008 ymax: 10.685 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 2
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2/:memory:]
#>       id geometry                     
#>    <int> <wk_wkb>                     
#>  1    78 <POINT (-44.82361 -3.00756)> 
#>  2    90 <POINT (-70.12139 -52.52845)>
#>  3   149 <POINT (-74.29542 7.169709)> 
#>  4   213 <POINT (-58.88911 -4.878843)>
#>  5   225 <POINT (-67.07382 -20.05527)>
#>  6   231 <POINT (-53.60151 -26.79397)>
#>  7   251 <POINT (-59.67672 6.547135)> 
#>  8   304 <POINT (-62.09783 10.68524)> 
#>  9   310 <POINT (-69.49238 -15.26701)>
#> 10   338 <POINT (-65.89794 -21.6752)> 
#> # ℹ more rows
```

Unlike a join, a point is returned only once even if it matches several
geometries of `y`.

## Spatial predicates

[`ddbs_predicate()`](https://cidree.github.io/duckspatial/reference/ddbs_predicate.md)
returns which pairs of geometries satisfy a predicate, like
[`sf::st_intersects()`](https://r-spatial.github.io/sf/reference/geos_binary_pred.html)
and friends. By default it returns a lazy table with the pairs of row
indices (`id_x`, `id_y`):

``` r

ddbs_predicate(
  x         = points_sf,
  y         = countries_ddbs,
  predicate = "within"
)
#> # A query:  ?? x 2
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2/:memory:]
#>     id_x  id_y
#>    <dbl> <dbl>
#>  1   708     1
#>  2  3041     1
#>  3  9309     1
#>  4  2446     1
#>  5  8456     1
#>  6  2707     1
#>  7  2830     1
#>  8  7438     1
#>  9  6245     1
#> 10  6635     1
#> # ℹ more rows
```

With `mode = "sf"` it returns the same output as {sf}: a sparse list
(`sparse = TRUE`, the default), or a logical matrix (`sparse = FALSE`).
The `id_x` and `id_y` arguments use a column as names:

``` r

ddbs_predicate(
  x         = points_sf[1:5, ],
  y         = countries_ddbs,
  predicate = "within",
  id_x      = "id",
  id_y      = "NAME_ENGL",
  mode      = "sf"
)
#> $`1`
#> integer(0)
#> 
#> $`2`
#> integer(0)
#> 
#> $`3`
#> [1] "Canada"
#> 
#> $`4`
#> [1] "Australia"
#> 
#> $`5`
#> [1] "Saudi Arabia"
```

There are also shortcuts for each predicate, such as
[`ddbs_intersects()`](https://cidree.github.io/duckspatial/reference/ddbs_predicate.md),
[`ddbs_within()`](https://cidree.github.io/duckspatial/reference/ddbs_predicate.md)
or
[`ddbs_is_within_distance()`](https://cidree.github.io/duckspatial/reference/ddbs_predicate.md)
(see
[`?ddbs_predicate`](https://cidree.github.io/duckspatial/reference/ddbs_predicate.md)).

## Working with database tables

All the functions above also work with tables stored in a DuckDB
connection: pass the table names to `x` and `y`, and the connection to
`conn`. This is useful when you work with a persistent database, or with
data that does not fit in memory.

``` r

conn <- ddbs_create_conn()

ddbs_write_table(conn, points_sf, "points")
ddbs_write_table(conn, countries_ddbs, "countries")
#> Warning: Imported via collection (materialized to R, then uploaded)

ddbs_join(
  x    = "points",
  y    = "countries",
  join = "within",
  conn = conn
)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geometry 
#> # ● Geometry type: POINT 
#> # ● Bounding box: xmin: -165.64 ymin: -85.069 xmax: 179.75 ymax: 82.525 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 9
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2/:memory:]
#>       id geometry OGC_FID CNTR_ID NAME_ENGL ISO3_CODE CNTR_NAME FID   date      
#>    <int> <wk_wkb>   <dbl> <chr>   <chr>     <chr>     <chr>     <chr> <date>    
#>  1     3 <POINT …      54 CA      Canada    CAN       Canada-C… CA    2021-01-01
#>  2     4 <POINT …      12 AU      Australia AUS       Australia AU    2021-01-01
#>  3     5 <POINT …     186 SA      Saudi Ar… SAU       ????????  SA    2021-01-01
#>  4     6 <POINT …     100 DZ      Algeria   DZA       ???????   DZ    2021-01-01
#>  5    10 <POINT …       3 AQ      Antarcti… ATA       Antarcti… AQ    2021-01-01
#>  6    12 <POINT …     184 RU      Russian … RUS       ??????    RU    2021-01-01
#>  7    13 <POINT …     184 RU      Russian … RUS       ??????    RU    2021-01-01
#>  8    15 <POINT …     235 SN      Senegal   SEN       Sénégal   SN    2021-01-01
#>  9    16 <POINT …     184 RU      Russian … RUS       ??????    RU    2021-01-01
#> 10    28 <POINT …      12 AU      Australia AUS       Australia AU    2021-01-01
#> # ℹ more rows
```

With the `name` argument, the result is written to a new table in the
database instead of being returned:

``` r

ddbs_join(
  x    = "points",
  y    = "countries",
  join = "within",
  conn = conn,
  name = "points_in_countries"
)

ddbs_list_tables(conn)
#>   table_schema                                      table_name      table_type
#> 1         main                                       countries      BASE TABLE
#> 2         main                                          points      BASE TABLE
#> 3         main                             points_in_countries      BASE TABLE
#> 4         main temp_table_58f2572a_7e9d_4c38_a186_865ff737d073 LOCAL TEMPORARY
#>   is_spatial geometry_column       crs geometry_type
#> 1       TRUE            geom EPSG:4326          <NA>
#> 2       TRUE        geometry EPSG:4326          <NA>
#> 3       TRUE        geometry EPSG:4326          <NA>
#> 4       TRUE        geometry EPSG:4326          <NA>
```

The table can be read back as `sf` later:

``` r

ddbs_read_table(conn, "points_in_countries") |>
  head()
#> Simple feature collection with 6 features and 8 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: -76.98977 ymin: -82.55425 xmax: 118.9611 ymax: 65.27606
#> Geodetic CRS:  WGS 84
#>   id OGC_FID CNTR_ID          NAME_ENGL ISO3_CODE     CNTR_NAME FID       date
#> 1  3      54      CA             Canada       CAN Canada-Canada  CA 2021-01-01
#> 2  4      12      AU          Australia       AUS     Australia  AU 2021-01-01
#> 3  5     186      SA       Saudi Arabia       SAU      ????????  SA 2021-01-01
#> 4  6     100      DZ            Algeria       DZA       ???????  DZ 2021-01-01
#> 5 10       3      AQ         Antarctica       ATA    Antarctica  AQ 2021-01-01
#> 6 12     184      RU Russian Federation       RUS        ??????  RU 2021-01-01
#>                     geometry
#> 1 POINT (-76.98977 60.12882)
#> 2 POINT (118.9611 -27.76274)
#> 3  POINT (51.02839 21.91193)
#> 4  POINT (6.874542 29.37515)
#> 5 POINT (73.82332 -82.55425)
#> 6  POINT (78.88041 65.27606)
```

When you are done, close the connection:

``` r

ddbs_stop_conn(conn)
```
