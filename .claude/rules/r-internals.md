---
paths:
  - "R/**"
---

# R internals

### The `duckspatial_df` Class

The central abstraction. Defined in `R/duckspatial_df.R` and given `dplyr` S3 methods in `R/duckspatial_df_dplyr_methods.R`. A `duckspatial_df` is a `tbl_duckdb_connection` with extra metadata (CRS, geometry column name). Operations on it generate temporary tables that live in a default's DuckDB connection, and it's only materialized in R as `sf` with `collect()` or `ddbs_collect()`.

Constructor: `new_duckspatial_df()`. Conversion from sf: `as_duckspatial_df()`. Check: `is_duckspatial_df()`.

### Template System

Spatial operations avoid code duplication via template functions in `R/ddbs_templates.R`. For example, `template_unary_ops()` generates the body for unary geometry operations (buffer, centroid, etc.). When adding a new unary/binary spatial op, use the existing templates rather than writing boilerplate from scratch.

### CRS Handling

CRS is stored natively in DuckDB >= 1.5 via `GEOMETRY` column metadata. The logic is split between:
- `R/ddbs_crs.R` — `ddbs_crs()` S3 generic with methods for all input types
- `R/crs_persistence.R` — persistence, reading, and backwards compatibility logic

Always propagate CRS through operations; inspect these files when debugging CRS round-trip issues.

### SQL Generation

DBI/dbplyr handles lazy query building. `glue::glue()` is used for SQL string interpolation in template functions. All spatial SQL targets DuckDB's spatial extension syntax.

### Function Naming

`.ddbs_*` names are the **exported developer API** for packages that extend duckspatial (documented in the `duckspatial-dev-input`, `duckspatial-dev-output` and `duckspatial-dev-assert` Rd pages and `vignette("extending-duckspatial")`). They are a stable interface: changing a signature or behaviour follows the same deprecation rules as `ddbs_*` functions, and duckh3/duckraster depend on them. Use them when writing new functions (e.g. `.ddbs_assert_logic()`, `.ddbs_get_query_list()`, `.ddbs_handle_query()`). Other unexported helpers use plain names without a dot. Don't add a `.ddbs_*` helper without exporting and documenting it.

`R/dev_api_aliases.R` keeps the pre-rename names (`sql_ident`, `assert_logic`, …) as unexported wrappers for duckh3/duckraster, which still call them via `:::`. Don't use them in new code.
