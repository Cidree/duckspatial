---
name: duckspatial-new-function
description: Checklist for adding a new ddbs_* function to duckspatial (plan first, docs, tests, NEWS, commit format). Use whenever adding a new function.
---

# Adding a New Function

Follow the `r-package-dev-workflow` skill. These are the duckspatial specifics. Step 0 takes precedence over the skill's "explore and clarify": write the plan and wait for approval before any code.

## 0. Plan first

Before presenting the plan, verify the DuckDB function empirically (signature, return type, CRS behaviour, edge cases) with a quick query. Official docs: https://duckdb.org/docs/current/core_extensions/spatial/functions

The plan covers:

- **Name**: the proposed `ddbs_*` name, and whether it should follow an existing family convention (e.g. `ddbs_line_*` for linestring ops, `ddbs_get_n*` for counts) rather than a bare mirror of the `ST_*` name.
- **R file**: which `R/` script it goes in (see `R/`).
- **pkgdown**: which `reference:` section in `_pkgdown.yml` it belongs to.
- **Macro**: whether to also register a DuckDB macro (in `R/utils_not_exported.R`) so it works inside `dplyr::mutate()`/`summarise()`.

## Documentation

Use the roxygen template tags already present in the file (`@template x`, `@template conn_null`, etc.) instead of duplicating parameter prose.

## Tests

Follow the `describe()` / `it()` pattern. At minimum cover:

- Expected output class for each input type (`duckspatial_df`, `sf`, character table name)
- Each output mode (`duckspatial_df` by default, `sf` when `mode = "sf"`)
- Message behaviour (`quiet = FALSE` / `quiet = TRUE`, `name` triggers a message)
- Any function-specific correctness checks (e.g., CRS is actually set, coordinates match)
- Error cases: wrong `x` type, missing `conn` for character input, bad `overwrite`/`quiet` types, non-existent table name, multi-value `name`

## NEWS.md

One bullet under `## NEW FEATURES` of the topmost (development) version block:

```md
* `ddbs_new_function()`: one-sentence description of what it does (#issue_number if applicable).
```

## Commit

Run the full `devtools::check(vignettes = FALSE)` first. Commit format:

```
feat: New function: ddbs_fun (#issue_number).
feat: New functions: ddbs_group_name (#issue_number).
```

Use the group form for related functions introduced together (e.g. `ddbs_coord_bounds` for `ddbs_xmin`, `ddbs_xmax`, etc.).
