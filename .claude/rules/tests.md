---
paths:
  - "tests/**"
---

# Tests

Tests use **testthat edition 3**. `tests/testthat/setup.R` loads shared spatial fixtures:
- `countries`, `argentina`, `rivers`, `points` — from `inst/spatial/`
- NC dataset from the `sf` package
- Each fixture is available as both `sf` and `duckspatial_df` variants (e.g., `nc` and `nc_ddbs`)

`OMP_THREAD_LIMIT=2` is set in `setup.R` to keep DuckDB parallelism deterministic during tests.
