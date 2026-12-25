# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

Detailed guidance lives in `.claude/rules/` (`r-internals.md`, `tests.md`). Hooks in `.claude/settings.json` warn on legacy `sql_ident`/`assert_logic` names in `R/*.R` edits and ask before any `git commit`. Use the `r-package-dev-workflow` skill for changes.

## Working Principles

Apply **ponytail** at `lite` level. Don't use caveman.

New functions: use the `duckspatial-new-function` skill. Write the plan and wait for approval before any code. Commit only when asked.

- **Public API**: flag anything that changes `ddbs_*` or `.ddbs_*` (signature or behaviour). Both are stable interfaces that duckh3/duckraster depend on.
- **Done**: `devtools::check(vignettes = FALSE)` gives 0 errors/warnings/notes before commit.
- **Report**: end each task with what changed, what wasn't checked, and any risk.

Operations stay in DuckDB until the user explicitly collects results, enabling out-of-memory spatial workflows.

## Architecture

- Exported functions use the `ddbs_*` prefix; `.ddbs_*` is the exported developer API. Other unexported helpers have no dot.
- New unary/binary ops use the templates in `R/ddbs_templates.R`.
- Always propagate CRS through operations.
