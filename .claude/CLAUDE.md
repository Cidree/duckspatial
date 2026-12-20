# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

Detailed guidance lives in `.claude/rules/` (`new-function.md`, `tests.md`, `r-internals.md`). Hooks in `.claude/settings.json` warn on legacy `sql_ident`/`assert_logic` names in `R/*.R` edits and ask before any `git commit`. Use the `r-package-dev-workflow` skill for changes.

## Working Principles

Apply the **karpathy-guidelines** skill always and **ponytail** at `lite` level. Don't use caveman.

- **Public API**: flag anything that changes `ddbs_*` or `.ddbs_*` (signature or behaviour). Both are stable interfaces that duckh3/duckraster depend on.
- **Done**: `devtools::check(vignettes = FALSE)` gives 0 errors/warnings/notes before commit.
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

- `duckspatial_df`: lazy spatial data frame (`tbl_duckdb_connection` + CRS and geometry column metadata), collected to `sf` with `collect()` or `ddbs_collect()`.
- Exported functions use the `ddbs_*` prefix; `.ddbs_*` is the exported developer API. Other unexported helpers have no dot.
- New unary/binary ops use the templates in `R/ddbs_templates.R`.
- Always propagate CRS through operations.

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
