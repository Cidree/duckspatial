# Report duckspatial configuration status

Displays useful information about the current configuration, including
global options and the status of the default DuckDB connection.

## Usage

``` r
ddbs_sitrep()
```

## Value

Invisibly returns a list with the current status configuration.

## Examples

``` r
ddbs_sitrep()
#> 
#> ── duckspatial Status Report ───────────────────────────────────────────────────
#> 
#> ── Global Options ──
#> 
#> • Output Type: "sf"
#> • Mode: "duckspatial (default)"
#> • DuckDB Storage Version: "v2.0.0"
#> • Verbosity: "info"
#> 
#> ── Default Connection ──
#> 
#> ✔ Active DuckDB connection found.
```
