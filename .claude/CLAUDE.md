# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Working Principles

Apply the **karpathy-guidelines** skill always and **ponytail** at `lite` level. Don't use caveman.

- **Think first**: state assumptions; if a request is ambiguous, ask instead of guessing. Flag anything that changes the public API (`ddbs_*` or `.ddbs_*`), since duckh3/duckraster depend on it.
- **Keep it simple**: no new `Imports`/`Suggests`, exported functions, or arguments unless asked. No helpers for single-use code. Simple never means skipping tests, input assertions or roxygen docs.
- **Surgical changes**: touch only what the task needs. No reformatting, renaming or comment rewrites outside its scope.
- **Verifiable goals**: for a bug fix, write a failing test first, then fix it. A task is done when `devtools::test()` passes and `devtools::check(vignettes = FALSE)` gives 0 errors/warnings/notes.
- **Report**: end each task with what changed, what wasn't checked, and any risk.

## Package Overview

**duckspatial** is an R package that bridges DuckDB's spatial extension with R's spatial ecosystem (primarily `sf`). It exposes 100+ functions under the `ddbs_*` naming convention and introduces a `duckspatial_df` class — a lazy spatial data frame backed by temporary DuckDB tables/views with `dbplyr`.

Key design principle: operations stay in DuckDB until the user explicitly collects results, enabling out-of-memory spatial workflows.

## Common Commands

```r
# Install dependencies
devtools::install_deps(dependencies = TRUE)

# Load package during development
devtools::load_all()

# Run all tests
devtools::test()

# Run a single test file
testthat::test_file("tests/testthat/test-ddbs_measure.R")

# Run a specific test by name
testthat::test_file("tests/testthat/test-ddbs_ops_unary.R", filter = "buffer")

# Check the full package
devtools::check(vignettes = FALSE)

# Regenerate documentation
devtools::document()

# Build pkgdown site
pkgdown::build_site()
```

## Architecture

### The `duckspatial_df` Class

The central abstraction. Defined in `R/duckspatial_df.R` and given `dplyr` S3 methods in `R/duckspatial_df_dplyr_methods.R`. A `duckspatial_df` is a `tbl_duckdb_connection` with extra metadata (CRS, geometry column name). Operations on it generate temporary tables that live in a default's DuckDB connection, and it's only materialized in R as `sf` with `collect()` or `ddbs_collect()`.

Constructor: `new_duckspatial_df()`. Conversion from sf: `as_duckspatial_df()`. Check: `is_duckspatial_df()`.

### Function Naming

User-facing exported functions use the `ddbs_*` prefix (mirrors `st_*` in the `sf` package).

`.ddbs_*` names are the **exported developer API** for packages that extend duckspatial (documented in the `duckspatial-dev-input`, `duckspatial-dev-output` and `duckspatial-dev-assert` Rd pages and `vignette("extending-duckspatial")`). They are a stable interface: changing a signature or behaviour follows the same deprecation rules as `ddbs_*` functions, and duckh3/duckraster depend on them. Use them when writing new functions (e.g. `.ddbs_assert_logic()`, `.ddbs_get_query_list()`, `.ddbs_handle_query()`). Other unexported helpers use plain names without a dot. Don't add a `.ddbs_*` helper without exporting and documenting it.

`R/dev_api_aliases.R` keeps the pre-rename names (`sql_ident`, `assert_logic`, …) as unexported wrappers for duckh3/duckraster, which still call them via `:::`. Don't use them in new code.

### Template System

Spatial operations avoid code duplication via template functions in `R/ddbs_templates.R`. For example, `template_unary_ops()` generates the body for unary geometry operations (buffer, centroid, etc.). When adding a new unary/binary spatial op, use the existing templates rather than writing boilerplate from scratch.

### CRS Handling

CRS is stored natively in DuckDB >= 1.5 via `GEOMETRY` column metadata. The logic is split between:
- `R/ddbs_crs.R` — `ddbs_crs()` S3 generic with methods for all input types
- `R/crs_persistence.R` — persistence, reading, and backwards compatibility logic

Always propagate CRS through operations; inspect these files when debugging CRS round-trip issues.

### SQL Generation

DBI/dbplyr handles lazy query building. `glue::glue()` is used for SQL string interpolation in template functions. All spatial SQL targets DuckDB's spatial extension syntax.

### Key File Map

| Area | Files |
|---|---|
| Class definition | `duckspatial_df.R`, `duckspatial_df_dplyr_methods.R` |
| CRS | `ddbs_crs.R`, `crs_persistence.R` |
| Unary ops (buffer, centroid, …) | `ddbs_ops_unary.R`, `ddbs_ops_unary_line.R` |
| Binary ops (intersection, union, …) | `ddbs_ops_binary.R`, `ddbs_union.R` |
| Measurements (area, distance, …) | `ddbs_measure.R` |
| Affine transforms | `ddbs_affine.R` |
| Spatial joins/predicates | `ddbs_join.R`, `ddbs_predicates.R` |
| Geometry validation | `ddbs_geom_validation.R` |
| Templates (code reuse) | `ddbs_templates.R` |
| DB utilities / assertions | `db_utils.R` |
| Developer API (input/output helpers, assertions) | `utils_not_exported.R`, `utils_assert_fun.R`, `dev_api_aliases.R` |
| Options | `ddbs_options.R` |

## Tests

Tests use **testthat edition 3**. `tests/testthat/setup.R` loads shared spatial fixtures:
- `countries`, `argentina`, `rivers`, `points` — from `inst/spatial/`
- NC dataset from the `sf` package
- Each fixture is available as both `sf` and `duckspatial_df` variants (e.g., `nc` and `nc_ddbs`)

`OMP_THREAD_LIMIT=2` is set in `setup.R` to keep DuckDB parallelism deterministic during tests.

## Adding a New Function

When implementing a new exported function, first write a plan (step 0), get it approved, then complete the remaining steps before considering the task done.

### 0. Plan first (before writing any code)

Present a short, written plan and wait for approval before implementing. The plan should cover:

- **Name**: the proposed `ddbs_*` name, and whether it should follow an existing family convention (e.g. `ddbs_line_*` for linestring ops, `ddbs_get_n*` for counts) rather than a bare mirror of the `ST_*` name.
- **R file**: which `R/` script it goes in (see Key File Map).
- **pkgdown**: which `reference:` section in `_pkgdown.yml` it belongs to.
- **Macro**: whether to also register a DuckDB macro (in `R/utils_not_exported.R`) so it works inside `dplyr::mutate()`/`summarise()`.

Before presenting the plan, verify the DuckDB function empirically (signature, return type, CRS behaviour, edge cases) with a quick query rather than assuming.

### 1. Implementation and documentation

Find the official function's documentation [here](https://duckdb.org/docs/current/core_extensions/spatial/functions).

Write the function in the R file that best matches its category (see Key File Map above). Add full `roxygen2` documentation using the template tags already present in the file (`@template x`, `@template conn_null`, etc.) — reuse them rather than duplicating the parameter prose. Run `devtools::document()` afterwards.

### 2. Unit tests

Create or append to `tests/testthat/test-<file>.R` — use the same filename stem as the R source file. Follow the `describe()` / `it()` pattern used throughout the package. At minimum cover:

- Expected output class for each input type (`duckspatial_df`, `sf`, character table name)
- Each output mode (`duckspatial_df` by default, `sf` when `mode = "sf"`)
- Message behaviour (`quiet = FALSE` / `quiet = TRUE`, `name` triggers a message)
- Any function-specific correctness checks (e.g., CRS is actually set, coordinates match)
- Error cases: wrong `x` type, missing `conn` for character input, bad `overwrite`/`quiet` types, non-existent table name, multi-value `name`

### 3. NEWS.md

Add one bullet under `## NEW FEATURES` of the **topmost** (development) version block in `NEWS.md`. Match the style of existing entries:

```md
* `ddbs_new_function()`: one-sentence description of what it does (#issue_number if applicable).
```

### 4. _pkgdown.yml

Read `_pkgdown.yml` to find the most appropriate `reference:` section and add the function name to its `contents:` list. If no existing section fits, create a new one following the same `title` / `desc` / `contents` structure.

### 5. Git commit

Use a conventional commit with this exact format:

```
feat: New function: ddbs_fun (#issue_number).
```

For a group of related functions introduced together, use the group name instead of individual names:

```
feat: New functions: ddbs_group_name (#issue_number).
```

(e.g. `ddbs_coord_bounds` for `ddbs_xmin`, `ddbs_xmax`, etc.)