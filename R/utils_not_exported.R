
#' Input helpers for packages extending duckspatial
#'
#' For developers of packages extending duckspatial. These helpers take the
#' `x` (and `y`) argument of a `ddbs_*()`-style function and turn it into a
#' table name that can be used in SQL on a single DuckDB connection. They are
#' part of the developer API described in `vignette("extending-duckspatial")`
#' and follow the same deprecation rules as user-facing functions.
#'
#' The usual sequence inside a function is:
#'
#' 1. `.ddbs_normalize_input()`: coerces a `tbl_duckdb_connection` to
#'    `duckspatial_df` and checks that a table name exists in `conn`. `sf` and
#'    `duckspatial_df` inputs are returned unchanged.
#' 2. `.ddbs_resolve_conn()`: picks the target connection (explicit `conn`,
#'    then the connection of `x`, of `y`, and finally [ddbs_default_conn()])
#'    and imports `x`/`y` into it when they live in another connection.
#' 3. `.ddbs_get_query_list()`: registers `x` in the target connection
#'    (writing `sf` objects, rendering modified lazy tables to a temporary
#'    view, etc.) and returns its names. Use `sql_name` (quoted) in SQL and
#'    `query_name` (unquoted) as the `x` of other helpers.
#' 4. `.ddbs_get_geom_name()`: finds the geometry column (or the other
#'    columns) of that table.
#'
#' **Cleanup**: `.ddbs_resolve_conn()` and `.ddbs_get_query_list()` may create
#' temporary views. Both return a `cleanup` function that you must register
#' in your own function, right after the call:
#' `on.exit(res$cleanup(), add = TRUE)`. Don't call it before your query has
#' run.
#'
#' Other helpers:
#'
#' * `.ddbs_get_mode()`: resolves the output mode. Returns `"duckspatial"`
#'   when `name` is given (a table is written), otherwise `mode` or the
#'   `duckspatial.mode` option (see [ddbs_options()]).
#' * `.ddbs_get_query_name()`: splits a table name (`"table"`,
#'   `"schema.table"` or `c(schema, table)`) into its parts.
#' * `.ddbs_conn_check()`: `TRUE` (invisibly) for a DuckDB connection, `FALSE`
#'   for `NULL`, and an error otherwise.
#' * `.ddbs_crs_equal()`: whether two CRSs are equal (`FALSE` if any is
#'   `NULL`), comparing them with [sf::st_crs()].
#' * `.ddbs_check_extension()`: loads a DuckDB extension if it is installed
#'   and not yet loaded. Returns `FALSE` when it is not installed.
#'
#' @param x Spatial input: `sf`, `duckspatial_df`, `tbl_duckdb_connection`,
#'   `tbl_lazy`, `data.frame` or a table name. For `.ddbs_get_geom_name()`,
#'   a table name (e.g. `query_name` from `.ddbs_get_query_list()`).
#' @param y Second spatial input, or `NULL`.
#' @param conn A DuckDB connection. For `.ddbs_normalize_input()`, required
#'   when `x` is a table name. For `.ddbs_resolve_conn()`, the target
#'   connection, or `NULL` to resolve it from the inputs.
#' @param geom_col Name of the geometry column, used when coercing a
#'   `tbl_duckdb_connection`. `NULL` detects it.
#' @param conn_x,conn_y Source connections of `x` and `y`. `NULL` resolves
#'   them from the inputs.
#' @param rest Logical. If `TRUE`, return the non-geometry columns instead.
#' @param collapse Logical. If `TRUE`, return the columns as a single quoted,
#'   comma-separated string with a trailing comma, ready for
#'   `SELECT {cols} geometry`.
#' @param table_id Table alias to prefix the columns with when
#'   `collapse = TRUE` (e.g. `"v1"`).
#' @param mode Output mode: `"duckspatial"`, `"sf"` or `NULL`.
#' @param name Table name to write the output to, or `NULL`.
#' @param crs1,crs2 CRS objects (or anything accepted by [sf::st_crs()]).
#' @param extension Character. Name of the DuckDB extension.
#' @template quiet
#'
#' @returns
#' * `.ddbs_normalize_input()`: the normalized input.
#' * `.ddbs_resolve_conn()`: a list with `conn` (target connection), `x` and
#'   `y` (possibly replaced by the name of an imported view) and `cleanup`.
#' * `.ddbs_get_query_list()`, `.ddbs_get_query_name()`: a list with
#'   `sql_name` (quoted, schema-qualified name: use this in SQL),
#'   `query_name` (unquoted name, e.g. for `.ddbs_get_geom_name()`),
#'   `table_name`, `schema_name` and, for `.ddbs_get_query_list()`,
#'   `cleanup` (and `owned`, for internal use).
#' * `.ddbs_get_geom_name()`: a character vector of column names, or a single
#'   string when `collapse = TRUE`.
#' * `.ddbs_get_mode()`: `"duckspatial"` or `"sf"`.
#' * `.ddbs_conn_check()`, `.ddbs_crs_equal()`, `.ddbs_check_extension()`:
#'   a logical value.
#'
#' @seealso [duckspatial-dev-output] to build and return the result,
#'   [duckspatial-dev-assert] to validate arguments.
#' @name duckspatial-dev-input
#' @keywords internal
NULL


#' @rdname duckspatial-dev-input
#' @export
.ddbs_conn_check <- function(conn) {  # nocov start
    if (inherits(conn, "duckdb_connection")) {
        return(invisible(TRUE))

    } else if (is.null(conn)) { return(invisible(FALSE))

    } else {
        cli::cli_abort("'conn' must be connection object: <duckdb_connection> from `duckdb`")
    }
}  # nocov end

## Standardizes all input types before spatial operations, so downstream
## code only handles sf, duckspatial_df or character:
## - sf objects / duckspatial_df: passed through unchanged
## - tbl_duckdb_connection: coerced to duckspatial_df (with CRS/source_table attributes)
## - character: verified to exist in connection
#' @rdname duckspatial-dev-input
#' @export
.ddbs_normalize_input <- function(x, conn = NULL, geom_col = NULL) {
  # 1. sf: pass through
  if (inherits(x, "sf")) return(x)
  
  # 2. duckspatial_df: already normalized
  if (inherits(x, "duckspatial_df")) return(x)
  
  # 3. tbl_duckdb_connection: coerce to duckspatial_df
  if (inherits(x, "tbl_duckdb_connection")) {
    return(as_duckspatial_df(x, geom_col = geom_col))
  }
  
  # 4. character: verify table/view exists
  if (is.character(x)) {
    if (is.null(conn)) {
      cli::cli_abort("{.arg conn} required when using character table names.")
    }
    if (!table_exists(conn, x) && !arrow_view_exists(conn, x)) {
      cli::cli_abort(
        "Table or view {.val {paste(x, collapse = '.')}} does not exist in connection."
      )
    }
    return(x)
  }
  
  # Unsupported type - let downstream handle/error
  x
}


table_exists <- function(conn, name, schema = NULL) {
  ## split a schema-qualified name ("schema.table" or c(schema, table))
  if (is.null(schema)) {
    name_list <- .ddbs_get_query_name(name)
    name      <- name_list$table_name
    schema    <- name_list$schema_name
  }
  DBI::dbGetQuery(
    conn,
    glue::glue_sql(
      "SELECT EXISTS (
         SELECT 1 FROM information_schema.tables
         WHERE table_schema = {schema} AND table_name = {name}
       )",
      .con = conn
    )
  )[1, 1]
}


arrow_view_exists <- function(conn, name) {
  ## Arrow views are never schema-qualified
  length(name) == 1 && name %in% duckdb::duckdb_list_arrow(conn)
}

#' Get DuckDB connection from an object
#'
#' Extracts the connection from duckspatial_df, tbl_lazy, or validates a direct connection.
#'
#' @param x A duckspatial_df, tbl_lazy, duckdb_connection, or NULL
#' @return A duckdb_connection or NULL
#' @keywords internal
get_conn_from_input <- function(x) {  # nocov start
  if (is.null(x)) return(NULL)
  
  if (inherits(x, "duckdb_connection")) return(x)
  
  if (inherits(x, c("duckspatial_df", "tbl_lazy"))) {
    return(dbplyr::remote_con(x))
  }
  
  NULL
}  # nocov end

#' @rdname duckspatial-dev-input
#' @export
.ddbs_crs_equal <- function(crs1, crs2) {  # nocov start
  if (is.null(crs1) || is.null(crs2)) return(FALSE)
  isTRUE(sf::st_crs(crs1) == sf::st_crs(crs2))
}  # nocov end

#' Classify a CRS for measurement purposes
#'
#' Single source of truth for "is this CRS geographic, and in which units are
#' measurements returned?". Used by buffer, area/length/perimeter, distance and
#' the dwithin predicate (#161).
#'
#' @param crs crs object (or anything accepted by sf::st_crs())
#' @param call calling environment, for the error message
#'
#' @keywords internal
#' @noRd
#' @returns list with `geographic` (lgl) and `units` (character or NULL): "m"
#'   for geographic CRSs, since the spheroid functions return metres; otherwise
#'   the CRS linear unit (e.g. "US_survey_foot"), or NULL when sf cannot map it
#'   to a known unit, in which case results are returned without units, as in sf
crs_measure_info <- function(crs, call = rlang::caller_env()) {  # nocov start
  crs <- sf::st_crs(crs)
  if (is.na(crs)) {
    cli::cli_abort(c(
      "The input has no CRS, so distances and measurements have no units.",
      "i" = "Set one with {.fn ddbs_set_crs}."
    ), call = call)
  }
  geographic <- isTRUE(sf::st_is_longlat(crs))
  units <- if (geographic) {
    "m"
  } else if (inherits(crs$ud_unit, "units")) {
    units::deparse_unit(crs$ud_unit)
  } else {
    NULL
  }
  list(geographic = geographic, units = units)
}  # nocov end

#' Import a view/table from one connection to another
#'
#' Enables cross-connection operations by importing views using one of three strategies.
#'
#' @param target_conn Target DuckDB connection
#' @param source_conn Source DuckDB connection  
#' @param source_object duckspatial_df, tbl_lazy, or tbl_duckdb_connection from source_conn
#' @param target_name Name for view in target connection (auto-generated if NULL)
#' @template quiet
#' @return List with imported view name and cleanup function
#' @keywords internal
import_view_to_connection <- function(target_conn, source_conn, source_object, target_name = NULL, quiet = FALSE) {
  
  if (is.null(target_name)) {
    target_name <- paste0("imported_", gsub("-", "_", uuid::UUIDgenerate()))
  }
  
  # Track cleanup actions
  cleanup_actions <- list()
  
  # STRATEGY 1: SQL recreation (same DB, direct view reference)
  if (inherits(source_object, c("duckspatial_df", "tbl_duckdb_connection", "tbl_lazy"))) {
    source_table <- dbplyr::remote_name(source_object)
    
    if (!is.null(source_table) && !inherits(source_table, "sql")) {
      source_table_clean <- gsub('^"|"$', "", as.character(source_table))
      
      view_sql <- tryCatch({
        q_sql <- glue::glue(
          "SELECT sql FROM duckdb_views() WHERE view_name = {DBI::dbQuoteString(source_conn, source_table_clean)}"
        )
        result <- DBI::dbGetQuery(source_conn, q_sql)
        if (nrow(result) > 0) result$sql else NULL
      }, error = function(e) NULL)
      
      if (!is.null(view_sql) && length(view_sql) > 0) {
        source_pat_clean <- paste0("VIEW\\s+\"", source_table_clean, "\"")
        source_pat <- paste0("VIEW\\s+", source_table)
        
        if (grepl(source_pat_clean, view_sql, ignore.case = TRUE)) {
          new_sql <- sub(source_pat_clean, paste0("VIEW ", target_name), view_sql, ignore.case = TRUE)
        } else {
          new_sql <- sub(source_pat, paste0("VIEW ", target_name), view_sql, ignore.case = TRUE)
        }
        new_sql <- sub("CREATE VIEW", "CREATE OR REPLACE TEMPORARY VIEW", new_sql, ignore.case = TRUE)
        
        tryCatch({
          DBI::dbExecute(target_conn, new_sql)
          ddbs_debug("Imported view using SQL recreation (zero overhead)", quiet = quiet)
          return(list(name = target_name, method = "sql_recreation", cleanup = function() NULL))
        }, error = function(e) {
          ddbs_debug("Strategy 1 (SQL recreation) failed: {conditionMessage(e)}", quiet = quiet)
        })
      }
    }
  }
  
  # STRATEGY 2: SQL render (same DB, lazy query)
  if (inherits(source_object, c("tbl_lazy", "tbl_duckdb_connection"))) {
    query_sql <- tryCatch({
      as.character(dbplyr::sql_render(source_object, con = source_conn))
    }, error = function(e) NULL)
    
    if (!is.null(query_sql)) {
      view_query <- glue::glue("CREATE OR REPLACE TEMPORARY VIEW {target_name} AS {query_sql}")
      
      tryCatch({
        DBI::dbExecute(target_conn, view_query)
        ddbs_debug("Imported view using SQL query (zero overhead)", quiet = quiet)
        return(list(name = target_name, method = "sql_render", cleanup = function() NULL))
      }, error = function(e) {
        ddbs_debug("Strategy 2 (SQL render) failed: {conditionMessage(e)}", quiet = quiet)
      })
    }
  }
  
  # STRATEGY 3: ATTACH file-based source DB (READ_ONLY)
  # Try multiple ways to get dbdir since dbGetInfo may return NULL
  source_dbdir <- tryCatch({
    info <- DBI::dbGetInfo(source_conn)
    dbdir <- info$dbdir
    if (is.null(dbdir) || length(dbdir) == 0) {
       dbdir <- info$dbname
    }
    
    if (is.null(dbdir) || length(dbdir) == 0) {
      # Fallback: try to query from DuckDB itself
      res <- DBI::dbGetQuery(source_conn, "SELECT current_database()")
      NULL # Still can't get file path from this
    }
    dbdir
  }, error = function(e) NULL)
  
  if (!is.null(source_dbdir) && source_dbdir != ":memory:" && file.exists(source_dbdir)) {
    source_table <- tryCatch(dbplyr::remote_name(source_object), error = function(e) NULL)
    
    if (!is.null(source_table) && !inherits(source_table, "sql")) {
      attach_alias <- paste0("src_", gsub("-", "_", uuid::UUIDgenerate()))
      source_table_clean <- gsub('^"|"$', "", as.character(source_table))
      
      tryCatch({
        DBI::dbExecute(target_conn, glue::glue("ATTACH {.ddbs_sql_string(NULL, source_dbdir)} AS {attach_alias} (READ_ONLY)"))
        
        view_query <- glue::glue("
          CREATE OR REPLACE TEMPORARY VIEW {target_name} AS
          SELECT * FROM {attach_alias}.{source_table_clean}
        ")
        DBI::dbExecute(target_conn, view_query)
        
        ddbs_debug("Imported view using ATTACH (zero-copy, READ_ONLY)", quiet = quiet)
        return(list(
          name = target_name, 
          method = "attach",
          cleanup = function() {
            tryCatch(DBI::dbExecute(target_conn, glue::glue("DETACH {attach_alias}")), error = function(e) NULL)
          }
        ))
      }, error = function(e) {
        ddbs_debug("Strategy 3 (ATTACH) failed: {conditionMessage(e)}", quiet = quiet)
        tryCatch(DBI::dbExecute(target_conn, glue::glue("DETACH IF EXISTS {attach_alias}")), error = function(e) NULL)
      })
    }
  }
  
  # STRATEGY 4: Nanoarrow streaming (cross-DB)
  # Materialize into target to avoid Arrow lifecycle issues
  if (inherits(source_object, c("tbl_lazy", "tbl_duckdb_connection", "duckspatial_df"))) {
    query_sql <- tryCatch({
      as.character(dbplyr::sql_render(source_object, con = source_conn))
    }, error = function(e) NULL)
    
    if (!is.null(query_sql)) {
      tryCatch({
        res <- DBI::dbSendQuery(source_conn, query_sql, arrow = TRUE)
        
        reader <- duckdb::duckdb_fetch_arrow(res)
        stream <- nanoarrow::as_nanoarrow_array_stream(reader)
        
        # Register temporarily, then materialize into a view
        temp_arrow_name <- paste0("temp_arrow_", gsub("-", "_", uuid::UUIDgenerate()))
        duckdb::duckdb_register_arrow(target_conn, temp_arrow_name, stream)
        
        # Create permanent view from Arrow data (materializes)
        DBI::dbExecute(target_conn, glue::glue(
          "CREATE OR REPLACE TEMPORARY VIEW {target_name} AS SELECT * FROM {temp_arrow_name}"
        ))
        
        # Cleanup Arrow registration
        DBI::dbClearResult(res)
        tryCatch(duckdb::duckdb_unregister_arrow(target_conn, temp_arrow_name), error = function(e) NULL)
        
        ddbs_debug("Imported via nanoarrow streaming (zero R materialization)", quiet = quiet)
        return(list(name = target_name, method = "nanoarrow", cleanup = function() NULL))
      }, error = function(e) {
        ddbs_debug("Strategy 4 (nanoarrow) failed: {conditionMessage(e)}", quiet = quiet)
      })
    }
  }
  
  # STRATEGY 5: Collect + register (last resort)
  df <- dplyr::collect(source_object)
  
  if (inherits(df, "sf")) {
    duckspatial::ddbs_write_table(target_conn, df, target_name, temp_view = TRUE, quiet = quiet)
    cli::cli_warn("Imported via collection (materialized to R, then uploaded)")
    return(list(name = target_name, method = "collect_and_write", data = df, cleanup = function() NULL))
  } else if (is.data.frame(df)) {
    # For non-spatial data, use duckdb_register (zero-copy from R)
    duckdb::duckdb_register(target_conn, target_name, df)
    cli::cli_warn("Imported via duckdb_register (collected to R, zero-copy to target)")
    return(list(name = target_name, method = "duckdb_register", data = df, cleanup = function() NULL))
  } else {
    cli::cli_abort("Import failed: Cannot import object of class {.cls {class(df)}}.")
  }
}



#' @rdname duckspatial-dev-input
#' @export
.ddbs_get_geom_name <- function(conn, x, rest = FALSE, collapse = FALSE, table_id = NULL) {  # nocov start

    # check if the table exists (via DESCRIBE which works for temp views too)
    info_tbl <- try(DBI::dbGetQuery(conn, glue::glue("DESCRIBE {.ddbs_sql_table(x)};")), silent = TRUE)
    
    if (inherits(info_tbl, "try-error")) {
        cli::cli_abort("The table <{x}> does not exist.")
    }
    other_cols <- if (rest) {
        info_tbl[!grepl("GEOMETRY", info_tbl$column_type, ignore.case = TRUE), "column_name"]
    } else {
        info_tbl[grepl("GEOMETRY", info_tbl$column_type, ignore.case = TRUE), "column_name"]
    }

    # collapse columns with quoted names
    if (isTRUE(collapse)) {
      if (length(other_cols) > 0) {
        prefix <- if (is.null(table_id)) "" else paste0(table_id, ".")
        other_cols <- paste0(prefix, '"', other_cols, '"', collapse = ', ')
        other_cols <- paste0(other_cols, ", ") # trailing comma for SELECT {rest} something
      } else {
        other_cols <- ""
      }
    }

    return(other_cols)
}  # nocov end


## ST_DWithin_Spheroid (used for geographic CRS) is built with ST_X/ST_Y, which
## only accept POINT geometries
assert_dwithin_points <- function(conn, x_query, y_query) { # nocov start
    geom_type_x <- as.character(ddbs_geometry_type(x_query, FALSE, conn))
    geom_type_y <- as.character(ddbs_geometry_type(y_query, FALSE, conn))
    if (!all(c(geom_type_x, geom_type_y) == "POINT")) {
        cli::cli_abort(c(
            "Distance predicates on a geographic CRS only support POINT geometries.",
            "i" = "Detected types: {.val {unique(c(geom_type_x, geom_type_y))}}.",
            "i" = "Transform the inputs to a projected CRS with {.fn ddbs_transform}."
        ))
    }
} # nocov end



#' @rdname duckspatial-dev-input
#' @export
.ddbs_get_query_name <- function(name) {  # nocov start
    ## split an unquoted "schema.table" string, as `.ddbs_sql_table()` does
    if (is.character(name) && length(name) == 1 && !startsWith(name, '"')) {
        parts <- strsplit(name, ".", fixed = TRUE)[[1]]
        if (length(parts) == 2) name <- parts
    }
    if (length(name) == 2) {
        table_name <- name[2]
        schema_name <- name[1]
        query_name <- paste0(name, collapse = ".")
    } else {
        table_name   <- name
        schema_name <- "main"
        query_name <- name
    }
    list(
        table_name = table_name,
        schema_name = schema_name,
        query_name = query_name,
        sql_name = .ddbs_sql_table(name)
    )
} # nocov end



# IMPORTANT: This function returns a cleanup function instead of using on.exit() internally.
# 
# Why? R's on.exit() runs when the function containing it exits, NOT when the caller exits.
# If we used on.exit() here, the temporary views would be dropped as soon as .ddbs_get_query_list()
# returns, BEFORE the caller can execute their SQL query that references the view.
#
# The caller MUST register the cleanup function with on.exit() in their own scope:
#   result <- .ddbs_get_query_list(x, conn)
#   on.exit(result$cleanup(), add = TRUE)
#   # ... use result$query_name ...
#   # ... use result$query_name ...
#' @rdname duckspatial-dev-input
#' @export
.ddbs_get_query_list <- function(x, conn) {

  if (inherits(x, "sf")) {
    temp_view_name <- .ddbs_temp_view_name()
    duckspatial::ddbs_write_table(conn = conn, data = x, name = temp_view_name,
                                    quiet = TRUE, temp_view = TRUE)
    x_list <- .ddbs_get_query_name(temp_view_name)
    x_list$cleanup <- function() {
      tryCatch(DBI::dbExecute(conn, glue::glue("DROP VIEW IF EXISTS {temp_view_name};")), error = function(e) NULL)
      tryCatch(duckdb::duckdb_unregister_arrow(conn, paste0("__raw_", temp_view_name)), error = function(e) NULL)
    }
    x_list$owned <- FALSE   # created here, caller should not clean up
    return(x_list)

  } else if (inherits(x, "duckspatial_df")) {
    source_table <- attr(x, "source_table")
    if (!is.null(source_table)) {
      remote_name_result <- tryCatch(dbplyr::remote_name(x), error = function(e) NULL)
      if (!is.null(remote_name_result) &&
          !inherits(remote_name_result, "sql") &&
          as.character(remote_name_result) == source_table) {
        result <- .ddbs_get_query_name(source_table)
        result$cleanup <- function() NULL
        result$owned <- TRUE
        return(result)
      }
    }
    ## Modified by dplyr verbs: render to a new temp view
    temp_view_name <- .ddbs_temp_view_name()
    query_sql <- dbplyr::sql_render(x, con = conn)
    DBI::dbExecute(conn, glue::glue(
      "CREATE OR REPLACE TEMPORARY VIEW {temp_view_name} AS {query_sql}"
    ))
    x_list <- .ddbs_get_query_name(temp_view_name)
    x_list$cleanup <- function() {
      tryCatch(DBI::dbExecute(conn, glue::glue("DROP VIEW IF EXISTS {temp_view_name};")), error = function(e) NULL)
    }
    x_list$owned <- TRUE

    return(x_list)

  } else if (inherits(x, "tbl_lazy")) {
    temp_view_name <- .ddbs_temp_view_name()
    query_sql <- dbplyr::sql_render(x)
    DBI::dbExecute(conn, glue::glue(
      "CREATE OR REPLACE TEMPORARY VIEW {temp_view_name} AS {query_sql}"
    ))
    x_list <- .ddbs_get_query_name(temp_view_name)
    x_list$cleanup <- function() {
      tryCatch(DBI::dbExecute(conn, glue::glue("DROP VIEW IF EXISTS {temp_view_name};")), error = function(e) NULL)
    }
    x_list$owned <- TRUE
    return(x_list)

  } else if (inherits(x, "data.frame")) {
    temp_view_name <- .ddbs_temp_view_name()
    duckdb::duckdb_register(conn, temp_view_name, x)
    x_list <- .ddbs_get_query_name(temp_view_name)
    x_list$cleanup <- function() {
      tryCatch(DBI::dbExecute(conn, glue::glue("DROP VIEW IF EXISTS {temp_view_name};")), error = function(e) NULL)
      tryCatch(duckdb::duckdb_unregister(conn, temp_view_name), error = function(e) NULL)
    }
    x_list$owned <- TRUE
    return(x_list)

  } else if (is.character(x) && length(x) %in% 1:2) {
    ## Character table name: pre-existing, never modified. Wrap it in a temp
    ## view so downstream SQL can use a plain identifier, whatever the name
    temp_view_name <- .ddbs_temp_view_name()
    DBI::dbExecute(conn, glue::glue(
      "CREATE OR REPLACE TEMPORARY VIEW {temp_view_name} AS SELECT * FROM {.ddbs_sql_table(x)}"
    ))
    x_list <- .ddbs_get_query_name(temp_view_name)
    x_list$cleanup <- function() {
      tryCatch(DBI::dbExecute(conn, glue::glue("DROP VIEW IF EXISTS {temp_view_name};")), error = function(e) NULL)
    }
    x_list$owned <- TRUE
    return(x_list)

  } else {
    ## Anything else (e.g. a CRS passed as `y`): names only, nothing to clean up
    x_list <- .ddbs_get_query_name(x)
    x_list$cleanup <- function() NULL
    x_list$owned <- TRUE
    return(x_list)
  }
}




#' Gets predicate name
#'
#' Gets a full predicate name from the shorter version
#'
#' @template predicate
#'
#' @keywords internal
#' @returns character
get_st_predicate <- function(predicate) { # nocov start
    switch(predicate,
      "intersects"            = "ST_Intersects",
      "intersects_extent"     = "ST_Intersects_Extent",
      "covers"                = "ST_Covers",
      "touches"               = "ST_Touches",
      "contains"              = "ST_Contains",
      "contains_properly"     = "ST_ContainsProperly",
      "within"                = "ST_Within",
      "within_properly"       = "ST_WithinProperly",
      "disjoint"              = "ST_Disjoint",
      "equals"                = "ST_Equals",
      "overlaps"              = "ST_Overlaps",
      "crosses"               = "ST_Crosses",
      "covered_by"            = "ST_CoveredBy",
      "dwithin"               = "ST_DWithin",
      cli::cli_abort(c(
          "Invalid spatial predicate: {.val {predicate}}",
          "i" = "Valid options: {.val {c('intersects', 'intersects_extent', 'covers', 'touches', 'contains', 'contains_properly', 'within', 'within_properly', 'dwithin', 'disjoint', 'equals', 'overlaps', 'crosses', 'covered_by')}}"
        ))
      )
} # nocov end


#' Converts from data frame to sf using WKB conversion
#'
#' Converts a table that has been read from DuckDB into an sf object.
#'
#' @param data a tibble or data frame
#' @template crs
#' @param x_geom name of geometry column
#'
#' @keywords internal
#' @returns sf
convert_to_sf_wkb <- function(data, crs, x_geom) { # nocov start

  # 1. Resolve CRS
  target_crs <- crs

  # Add warning if still no CRS found
  if (is.null(target_crs)) {
    cli::cli_alert_warning("No CRS found for the imported table.")
  }

  # 2. Check Geometry Type and Convert
  geom_data <- data[[x_geom]]

  if (inherits(geom_data, "blob") || is.list(geom_data)) {
    # --- FAST PATH: Binary Data ---

    # Attempt to use wk directly.
    # We use tryCatch because:
    # 1. It handles lists where the first element is NULL (which is.raw() misses)
    # 2. It safely falls back if the list contains non-WKB data
    
    wk_success <- tryCatch({
      # Strip attributes (like 'blob') to ensure it's a clean list for wk
      attributes(geom_data) <- NULL
      
      # OPTIMIZATION: Zero-copy wrap and convert
      wkb_obj <- wk::new_wk_wkb(geom_data)
      data[[x_geom]] <- sf::st_as_sfc(wkb_obj)
      TRUE
    }, error = function(e) {
      FALSE
    })

    if (!wk_success) {
      # --- FALLBACK PATH ---
      # Used if wk failed (e.g., data is native arrow structure or complex list)
      tryCatch({
        ga_vctr <- geoarrow::as_geoarrow_vctr(geom_data)
        data[[x_geom]] <- sf::st_as_sfc(ga_vctr)
      }, error = function(e) {
        # Final fallback: standard sf blob reading
        data[[x_geom]] <- sf::st_as_sfc(structure(geom_data, class = "WKB"))
      })
    }

  } else if (is.character(geom_data)) {
    # --- SLOW PATH: WKT Strings ---
    # Used if the query explicitly used ST_AsText() or older DuckDB versions
    data[[x_geom]] <- sf::st_as_sfc(geom_data)
  }

  # 3. Construct SF Object
  # Use st_as_sf with the pre-converted geometry column
  # We explicitly set the geometry column name to handle cases where x_geom isn't "geometry"
  sf_obj <- sf::st_as_sf(data, sf_column_name = x_geom)

  # 4. Assign CRS if found
  if (!is.null(target_crs)) {
    sf::st_crs(sf_obj) <- sf::st_crs(target_crs)
  }

  return(sf_obj)
} # nocov end






#' @rdname duckspatial-dev-output
#' @export
.ddbs_overwrite_table <- function(x, conn, quiet, overwrite) { # nocov start
  if (overwrite) {
    name_list <- .ddbs_get_query_name(x)
    is_view <- DBI::dbGetQuery(conn, glue::glue(
      "SELECT COUNT(*) AS n FROM duckdb_views() WHERE NOT internal ",
      "AND schema_name = {DBI::dbQuoteString(conn, name_list$schema_name)} ",
      "AND view_name = {DBI::dbQuoteString(conn, name_list$table_name)}"
    ))$n > 0
    DBI::dbExecute(conn, glue::glue(
      "DROP {if (is_view) 'VIEW' else 'TABLE'} IF EXISTS {.ddbs_sql_table(x)};"
    ))
    ddbs_debug("Table <{x}> dropped", quiet = quiet)
  }
} # nocov end





#' @rdname duckspatial-dev-output
#' @export
.ddbs_feedback <- function(quiet) { # nocov start
  ddbs_success("Query successful", quiet = quiet)
} # nocov end



#' Get the number of rows in a table
#'
#' @template conn
#' @param table name of the table
#'
#' @keywords internal
#' @returns number of rows in the table
get_nrow <- function(conn, table) { # nocov start
  DBI::dbGetQuery(conn, glue::glue("SELECT COUNT(*) as n FROM {.ddbs_sql_table(table)}"))$n
} # nocov end





reframe_predicate_data <- function(
  conn, 
  data, 
  x_list, 
  y_list, 
  id_x, 
  id_y, 
  sparse) { # nocov start

  ## get number of rows
  nrowx <- get_nrow(conn, x_list$query_name)
  nrowy <- get_nrow(conn, y_list$query_name)

  ## `data` holds the (i, j) row indices of the matching pairs only, sorted
  ## by i, j. row_number() is BIGINT (a double in R): convert to integer
  ## first, otherwise factor() labels 100000 as "1e+05" and silently drops
  ## those pairs
  i <- as.integer(data$i)
  j <- as.integer(data$j)

  ## return matrix if sparse = FALSE
  if (isFALSE(sparse)) {
    pred_mat <- matrix(FALSE, nrow = nrowx, ncol = nrowy)
    pred_mat[cbind(i, j)] <- TRUE
    return(pred_mat)
  }

  ## sparse: one integer vector per row of x (empty when no match)
  pred_list <- unname(split(j, factor(i, levels = seq_len(nrowx))))

  ## return if no matches have been found
  if (length(pred_list) == 0) return(NULL)

  ## rename list if id is provided
  if (!is.null(id_x)) {
    idx_names <- DBI::dbGetQuery(conn, glue::glue("SELECT {.ddbs_sql_ident(id_x)} as id FROM {x_list$query_name}"))$id
    names(pred_list) <- idx_names
  }

  ## rename list if id is provided
  if (!is.null(id_y)) {
    idy_names <- DBI::dbGetQuery(conn, glue::glue("SELECT {.ddbs_sql_ident(id_y)} as id FROM {y_list$query_name}"))$id
    pred_list <- lapply(pred_list, function(ind) {
      if (length(ind) == 0) return(ind)
      idy_names[ind]
    })
  }

  return(pred_list)

} # nocov end

#' Convert CRS input to DuckDB SQL literal
#'
#' Helper to format numeric EPSG codes, WKT strings, or `sf::st_crs` objects
#' into a SQL literal string compatible with `ST_Transform`.
#'
#' @param x numeric (EPSG), character (WKT/Proj), or `sf` crs object
#'
#' @keywords internal
#' @noRd
#' @returns character string (e.g. "'EPSG:4326'") or "NULL"
crs_to_sql <- function(x) {  # nocov start
  if (is.null(x)) return("NULL")
  if (inherits(x, "crs") && is.na(x)) return("NULL")
  if (is.atomic(x) && all(is.na(x))) return("NULL")

  if (inherits(x, "crs")) {
    if (!is.na(x$epsg)) return(paste0("'EPSG:", x$epsg, "'"))
    if (!is.null(x$wkt)) {
      # Escape single quotes for SQL
      val_clean <- gsub("'", "''", x$wkt)
      return(paste0("'", val_clean, "'"))
    }
    return("NULL")
  }

  if (is.numeric(x)) {
    return(paste0("'EPSG:", as.integer(x), "'"))
  }

  if (is.character(x)) {
    val_clean <- gsub("'", "''", x)
    return(paste0("'", val_clean, "'"))
  }

  return("NULL")
} # nocov end






#' @rdname duckspatial-dev-output
#' @export
.ddbs_handle_query <- function(
  query, 
  conn, 
  mode = NULL, 
  crs = NULL,
  x_geom = "geometry",
  fun_group = 1,
  units = NULL
) { # nocov start

  # First, handle simple data frames
  crs_is_na <- is.null(crs) || (inherits(crs, "crs") && is.na(crs)) || (is.atomic(crs) && all(is.na(crs)))
  if (crs_is_na && length(x_geom) == 0) {

    ## Create the table
    view_name <- .ddbs_temp_table_name()
    DBI::dbExecute(
      conn, 
      glue::glue("CREATE TEMP TABLE {view_name} AS {query};")
    )

    ## Return a lazy table
    return(dplyr::tbl(conn, view_name))

  }
  
  # Resolve mode type: parameter > global option > default
  if (is.null(mode)) {
    mode <- getOption("duckspatial.mode", "duckspatial")
  }
  
  # Validate mode type
  .ddbs_assert_mode(mode)
  
  # Handle based on mode type
  if (mode == "sf") {

    ## Get the query as a data frame
    data_tbl <- DBI::dbGetQuery(conn, query)

    ## Manage sf output depending on the function group
    ## - Group 1: functions that return a normal {sf} object (most of the funs)
    ## - Group 2: functions that return a vector (units or not units)
    if (fun_group == 1) {

      ## Convert to sf object
      data_sf <- convert_to_sf_wkb(
        data       = data_tbl,
        crs        = crs,
        x_geom     = x_geom
      )
      return(data_sf)

    } else if (fun_group == 2) {
      
      ## Return units/non-units vector
      if (is.null(units)) {
        return(data_tbl[, 1])
      } else {
        return(units::as_units(data_tbl[, 1], units))
      }
      
    }
    
  } else {
    # mode == "duckspatial"
    # Create a view name and the query
    view_name <- .ddbs_temp_table_name()
    query <- glue::glue("
      CREATE TEMP TABLE {view_name} AS
      {query};
    ")
    # on.exit(DBI::dbExecute(conn, glue::glue("DROP TABLE IF EXISTS {view_name}")))

    # Create the view
    DBI::dbExecute(conn, query)

    # Open lazily as duckspatial_df
    lazy_tbl <- duckdb::tbl_function(conn, view_name)

    result <- new_duckspatial_df(
      lazy_tbl, 
      crs = crs, 
      geom_col = x_geom, 
      source_table = view_name,
      source_conn = conn
    )
    
    return(result)
  }
  # nocov end
}



#' Read the layers of a spatial file with ST_Read_Meta()
#'
#' @param path Path to the file
#' @param conn DuckDB connection
#' @return The `layers` data frame of `ST_Read_Meta()` (one row per layer,
#'   zero rows for files GDAL can't open, e.g. GeoParquet)
#' @keywords internal
#' @noRd
read_file_layers <- function(path, conn) {
  meta <- DBI::dbGetQuery(
    conn,
    glue::glue("SELECT layers FROM ST_Read_Meta({.ddbs_sql_string(NULL, path)})")
  )
  if (nrow(meta) == 0) {
    return(data.frame(name = character(0)))
  }
  meta$layers[[1]]
}


#' Get CRS from a spatial file
#'
#' @param path Path to the file
#' @param conn DuckDB connection
#' @param layers The layers of the file, from `read_file_layers()`. Read from
#'   the file when `NULL`; pass them to avoid opening the file again.
#' @param layer Name of the layer whose CRS is returned. The first layer when
#'   `NULL` or not found.
#' @return crs object or NULL
#' @keywords internal
#' @noRd
get_file_crs <- function(path, conn, layers = NULL, layer = NULL) {
    tryCatch({
      if (is.null(layers)) layers <- read_file_layers(path, conn)
      if (nrow(layers) == 0) return(NULL)

      i <- if (!is.null(layer) && layer %in% layers$name) match(layer, layers$name) else 1L
      geom_fields <- layers$geometry_fields[[i]]
      if (is.null(geom_fields) || nrow(geom_fields) == 0) return(NULL)

      crs <- geom_fields$crs
      auth_name <- crs$auth_name[[1]]
      auth_code <- crs$auth_code[[1]]
      if (!is.null(auth_name) && !is.null(auth_code) &&
          !is.na(auth_name) && !is.na(auth_code)) {
        sf::st_crs(paste0(auth_name, ":", auth_code))
      } else {
        NULL
      }
    }, error = function(e) {
      cli::cli_warn("Could not auto-detect CRS from file: {e$message}")
      NULL
    })
}




#' @rdname duckspatial-dev-output
#' @export
.ddbs_temp_view_name <- function() { # nocov start
  paste0("temp_view_", gsub("-", "_", uuid::UUIDgenerate()))
} # nocov end

#' @rdname duckspatial-dev-output
#' @export
.ddbs_temp_table_name <- function() { # nocov start
  paste0("temp_table_", gsub("-", "_", uuid::UUIDgenerate()))
} # nocov end

ddbs_checkpoint_if_possible <- function(conn) {
  if (!DBI::dbIsValid(conn)) {
    return(invisible(FALSE))
  }

  ok <- tryCatch({
    DBI::dbExecute(conn, "FORCE CHECKPOINT")
    TRUE
  }, error = function(e) {
    FALSE
  })

  invisible(ok)
}


#' Create an ephemeral DuckDB connection
#'
#' Creates a DuckDB connection that is automatically closed when the calling
#' function exits (either normally or due to an error). For file-based 
#' connections, the database file can also be automatically deleted on cleanup.
#'
#' @param file If TRUE, creates a file-based temporary database instead of 
#'   in-memory. If a character string, uses that as the database file path.
#'   Default is FALSE (in-memory).
#' @param read_only If TRUE and file is provided, opens the connection as 
#'   read-only. Has no effect on in-memory connections. Default is FALSE.
#' @param cleanup If TRUE (default), the connection will be closed (with 
#'   shutdown = TRUE for file-based) and for file-based connections, the 
#'   database file will be deleted.
#' @param envir The environment in which to schedule cleanup. Default is the
#'   parent frame (the caller's environment).
#' @template threads
#' @template memory_limit_gb
#' @template duckdb_storage_version
#'
#' @returns A `duckdb_connection` that will be automatically closed on exit.
#'   For file-based connections, also returns the file path as an attribute 
#'   `db_file`.
#' @noRd
#' @keywords internal
ddbs_temp_conn <- function(file = FALSE, read_only = FALSE, cleanup = TRUE, 
                            envir = parent.frame(), threads = NULL, memory_limit_gb = NULL,
                            duckdb_storage_version = duckspatial_storage_default()) {

  assert_threads(threads)
  assert_memory_limit_gb(memory_limit_gb)
  duckdb_storage_version <- match_duckdb_storage_version(duckdb_storage_version)

  if (isTRUE(file) || is.character(file)) {
    # File-based connection
    if (is.character(file)) {
      db_file <- file
    } else {
      db_file <- tempfile(fileext = ".duckdb")
    }
    
    # IMPORTANT: DuckDB cannot open non-existent files in read-only mode
    # If creating a new tempfile with read_only=TRUE, we must create it first
    if (isTRUE(read_only) && !file.exists(db_file)) {
      # Create the database file first in writable mode
      conn_init <- ddbs_open_persistent(
        db_file,
        duckdb_storage_version = duckdb_storage_version,
        read_only = FALSE
      )
      ddbs_checkpoint_if_possible(conn_init)
      drv_init <- conn_init@driver
      DBI::dbDisconnect(conn_init)
      if (inherits(drv_init, "duckdb_driver")) {
        duckdb::duckdb_shutdown(drv_init)
      }
    }
    
    conn <- ddbs_open_persistent(
      db_file,
      duckdb_storage_version = duckdb_storage_version,
      read_only = read_only
    )
    
    # Checks and installs the Spatial extension
    # NOTE: These operations work fine on read-only connections:
    # - INSTALL writes to global extension dir (~/.duckdb/extensions), not the database
    # - LOAD just loads extension into session memory
    # - SET operations are session-level settings
    ddbs_install(conn, upgrade = FALSE, quiet = TRUE)
    ddbs_load(conn, quiet = TRUE, create_macros = !read_only)

    # Configure resources
    ddbs_set_resources(conn, threads = threads, memory_limit_gb = memory_limit_gb)

    # Cleanup: disconnect and optionally delete file
    withr::defer({
      if (DBI::dbIsValid(conn)) {
        if (!isTRUE(read_only)) {
          ddbs_checkpoint_if_possible(conn)
        }
        drv <- conn@driver
        tryCatch(suppressWarnings(DBI::dbDisconnect(conn)), error = function(e) NULL)
        if (inherits(drv, "duckdb_driver")) {
          tryCatch(duckdb::duckdb_shutdown(drv), error = function(e) NULL)
        }
      }
      if (isTRUE(cleanup) && file.exists(db_file)) unlink(db_file)
    }, envir = envir)
  } else {
    # In-memory connection
    conn <- ddbs_create_conn(
      dbdir = "memory",
      threads = threads,
      memory_limit_gb = memory_limit_gb,
      duckdb_storage_version = duckdb_storage_version
    )
    withr::defer({
      if (DBI::dbIsValid(conn)) {
        drv <- conn@driver
        tryCatch(suppressWarnings(DBI::dbDisconnect(conn)), error = function(e) NULL)
        if (inherits(drv, "duckdb_driver")) {
          tryCatch(duckdb::duckdb_shutdown(drv), error = function(e) NULL)
        }
      }
    }, envir = envir)
  }
  
  conn
}

#' @rdname duckspatial-dev-input
#' @export
.ddbs_resolve_conn <- function(
  x, 
  y = NULL,
  conn = NULL, 
  conn_x = NULL, 
  conn_y = NULL, 
  quiet = FALSE) {
    
    cleanup_funs <- list()
    add_cleanup <- function(fn) {
        cleanup_funs <<- c(cleanup_funs, list(fn))
    }
    
    # 1. Resolve source connections
    # If not provided, try to extract from objects
    # Note: Character inputs will return NULL from get_conn_from_input
    source_conn_x <- conn_x %||% get_conn_from_input(x)
    source_conn_y <- conn_y %||% get_conn_from_input(y)
    source_conn_ds <- attr(x, "source_conn")
    
    # 2. Determine target connection
    # Priority: explicit conn > conn_x > conn_y > default
    target_conn <- if (!is.null(conn)) {
        conn
    } else if (!is.null(source_conn_x)) {
        source_conn_x
    } else if (!is.null(source_conn_y)) {
        source_conn_y
    } else if (!is.null(source_conn_ds)) {
      source_conn_ds
    } else {
      ddbs_default_conn()
    }
  
    
    # 2.1 Validate target connection
    if (!DBI::dbIsValid(target_conn)) {
        cli::cli_abort("Target connection is not valid. Please provide a valid DuckDB connection.")
    }
    
    # 2.2 Warn if conn_x and conn_y differ but no explicit conn was provided
    if (is.null(conn) && 
        !is.null(source_conn_x) && 
        !is.null(source_conn_y) && 
        !identical(source_conn_x, source_conn_y)) {
        cli::cli_warn(c(
            "{.arg x} and {.arg y} come from different DuckDB connections.",
            "i" = "Using {.arg x}'s connection as the target. Provide {.arg conn} to override."
        ))
    }
    
    # 3. Handle imports if source connections differ from target
    
    # Check x
    # We only import x if it HAS a source connection that is different from target
    if (!is.null(source_conn_x) && !identical(target_conn, source_conn_x)) {
         # Need to import x
         cli::cli_warn(c(
            "{.arg x} and the target connection are different.",
            "i" = "Importing {.arg x} to the target connection.",
            "i" = "This may require materializing data."
         ))
         
         x_to_import <- x
         if (is.character(x)) {
             x_to_import <- tryCatch({
                 tbl_obj <- dplyr::tbl(source_conn_x, x)
                 suppressWarnings(as_duckspatial_df(tbl_obj))
             }, error = function(e) {
                 tryCatch(dplyr::tbl(source_conn_x, x), error = function(ex) x)
             })
         }
         
         res_x <- import_view_to_connection(target_conn, source_conn_x, x_to_import, quiet = quiet)
         x <- res_x$name
         
         add_cleanup(function() {
             tryCatch(DBI::dbExecute(target_conn, glue::glue("DROP VIEW IF EXISTS {res_x$name}")), error = function(e) NULL)
             if (is.function(res_x$cleanup)) tryCatch(res_x$cleanup(), error = function(e) NULL)
         })
    }
    
    # Check y
    # We only import y if it HAS a source connection that is different from target
    if (!is.null(source_conn_y) && !identical(target_conn, source_conn_y)) {
         # Need to import y
         cli::cli_warn(c(
            "{.arg y} and the target connection are different.",
            "i" = "Importing {.arg y} to the target connection.",
            "i" = "This may require materializing data."
         ))
         
         y_to_import <- y
         if (is.character(y)) {
             y_to_import <- tryCatch({
                 tbl_obj <- dplyr::tbl(source_conn_y, y)
                 suppressWarnings(as_duckspatial_df(tbl_obj))
             }, error = function(e) {
                 tryCatch(dplyr::tbl(source_conn_y, y), error = function(ex) y)
             })
         }
         
         res_y <- import_view_to_connection(target_conn, source_conn_y, y_to_import, quiet = quiet)
         y <- res_y$name
         
         add_cleanup(function() {
             tryCatch(DBI::dbExecute(target_conn, glue::glue("DROP VIEW IF EXISTS {res_y$name}")), error = function(e) NULL)
             if (is.function(res_y$cleanup)) tryCatch(res_y$cleanup(), error = function(e) NULL)
         })
    }
    
    list(
        conn = target_conn,
        x = x,
        y = y,
        cleanup = function() {
            for (fn in cleanup_funs) fn()
        }
    )
}



#' @rdname duckspatial-dev-output
#' @export
.ddbs_sql_geom <- function(fun, name, crs, mode) { # nocov start
  ## Get mode
  if (is.null(name) && identical(mode, "sf")) {
    ## If not creating a table, fallback to BLOB
    glue::glue("ST_AsWKB({fun})")
  } else {
    ## When creating a table in a connection, we preserve the CRS
    ## in the geometry column
    geom_field <- duckdb_geometry_type(conn = NULL, crs)
    glue::glue("{fun}::{geom_field}")
  }
} # nocov end


#' @rdname duckspatial-dev-input
#' @export
.ddbs_get_mode <- function(mode, name) { # nocov start

  ## Validate the argument before anything else, so it errors even with name
  .ddbs_assert_mode(mode)

  ## If name is not NULL, the geospatial operations will create a new table,
  ## so we are interested in the duckspatial version (i.e. not add ST_AsWKB())
  ## This is the same as ignoring the option
  if (!is.null(name)) {
    return("duckspatial")
  } 

  ## Get the current option
  if (is.null(mode)) {
    mode <- getOption("duckspatial.mode", "duckspatial")
    .ddbs_assert_mode(mode, ref = "duckspatial.mode option")
  }

  return(mode)

} # nocov end



#' Builds verbose query of ddbs_union
#'
#' @keywords internal
#' @noRd
build_union_sql <- function(
  by_feature, 
  x_geom, 
  y_geom = NULL,
  x_query, 
  y_query = NULL) { # nocov start
  if (!is.null(y_query)) {
    if (by_feature) {
      list(
        geom_call = glue::glue("ST_Union(v1.{.ddbs_sql_ident(x_geom)}, v2.{.ddbs_sql_ident(y_geom)})"),
        geom_alias = x_geom,
        from      = glue::glue(
          "(SELECT ROW_NUMBER() OVER () as rn, * FROM {x_query}) v1
           JOIN (SELECT ROW_NUMBER() OVER () as rn, * FROM {y_query}) v2
           ON v1.rn = v2.rn"
        )
      )
    } else {
      list(
        geom_call  = glue::glue("ST_Union_Agg(geom)"),
        geom_alias = x_geom,
        from       = glue::glue(
          "(SELECT {.ddbs_sql_ident(x_geom)} as geom FROM {x_query}
            UNION ALL
            SELECT {.ddbs_sql_ident(y_geom)} as geom FROM {y_query}) v1"
        )
      )
    }
  } else {
    list(
      geom_call  = glue::glue("ST_Union_Agg({.ddbs_sql_ident(x_geom)})"),
      geom_alias = x_geom,
      from       = x_query
    )
  }
} # nocov end





#' Builds verbose query of ddbs_union
#'
#' @keywords internal
#' @noRd
build_union_query <- function(
  by_feature, 
  name,
  crs,
  mode, 
  name_query,
  x_geom, 
  y_geom = NULL, 
  x_query, 
  y_query = NULL) { # nocov start

  parts     <- build_union_sql(by_feature, x_geom, y_geom, x_query, y_query)
  geom_expr <- glue::glue("{.ddbs_sql_geom(parts$geom_call, name, crs, mode)} as {.ddbs_sql_ident(parts$geom_alias)}")

  if (!is.null(y_query)) {
    row_id  <- if (by_feature) "ROW_NUMBER() OVER () as row_id," else "1 as row_id,"
  } else {
    row_id  <- ""
  }

  prefix <- if (!is.null(name_query)) {
    glue::glue("CREATE TABLE {name_query} AS")
  } else {
    ""
  }

  glue::glue("
    {prefix}
    SELECT {row_id} {geom_expr}
    FROM {parts$from};
  ")
} # nocov end


#' Gets the CRS of a table's geometry column
#' 
#' @param conn DuckDB connection
#' @param geom_name Name of the geometry column
#' @param table_name Name of the table
#' 
#' @return CRS object or NULL if not found
#'
#' @keywords internal
#' @noRd
get_table_crs <- function(conn, geom_name, table_name) { # nocov start

  DBI::dbGetQuery(
    conn,
    glue::glue("
        SELECT 
            ST_CRS({.ddbs_sql_ident(geom_name)}) AS crs 
        FROM 
            {.ddbs_sql_table(table_name)}
        LIMIT 1;")
    )$crs

} # nocov end


#' Formats the geometry type for DuckDB queries based on the CRS of the data
#' 
#' @param x An sf object or CRS object to extract the CRS from
#' 
#' @return A character string representing the geometry type for DuckDB
#'
#' @keywords internal
#' @noRd
get_geometry_type_duckdb <- function(x, conn = NULL) { # nocov start
  duckdb_geometry_type(conn, x)
} # nocov end




#' @rdname duckspatial-dev-output
#' @export
.ddbs_create_table <- function(
  conn,
  name,
  query,
  overwrite = FALSE,
  quiet = FALSE
) { # nocov start
  ## Convenient names of table and/or schema.table
  name_list <- .ddbs_get_query_name(name)

  ## Overwrite handling
  .ddbs_overwrite_table(name_list$query_name, conn, quiet, overwrite)

  ## Create and execute the query
  tmp.query <- glue::glue("
      CREATE TABLE {name_list$sql_name} AS
      {query}
  ")
  DBI::dbExecute(conn, tmp.query)
  .ddbs_feedback(quiet)
  return(invisible(TRUE))
} # nocov end



#' Write a non-spatial query result to `name`, or to a temporary table
#'
#' Used by functions that return a plain lazy table (e.g. predicates,
#' distances). When `name` is provided the result is written with
#' `.ddbs_create_table()` and `TRUE` is returned invisibly; otherwise a
#' temporary table is created and a lazy `tbl` pointing to it is returned.
#'
#' @param conn DuckDB connection
#' @param query SELECT query (without CREATE)
#' @param name NULL, table name, "schema.table" or c(schema, table)
#' @param overwrite,quiet logical
#'
#' @keywords internal
#' @noRd
write_or_temp_table <- function(conn, query, name, overwrite, quiet) { # nocov start
  if (!is.null(name)) {
    return(.ddbs_create_table(
      conn      = conn,
      name      = name,
      query     = query,
      overwrite = overwrite,
      quiet     = quiet
    ))
  }
  view_name <- .ddbs_temp_table_name()
  DBI::dbExecute(conn, glue::glue("CREATE TEMP TABLE {view_name} AS {query}"))
  dplyr::tbl(conn, view_name)
} # nocov end




#' Helper to create a the predicate clause for a spatial join/filter
#' 
#' @returns A character string with the predicate clause
#'
#' @keywords internal
#' @noRd
generate_predicate_clause <- function(
  predicate,
  conn,
  x_list,
  y_list,
  x_geom,
  y_geom,
  distance,
  crs_x
) { # nocov start

  ## For ST_Dwithin we have an extra distance argument, and the duckdb functions
  ## differ based on the CRS units (ST_DWithin vs ST_DWithin_Spheroid)
  if (predicate == "ST_DWithin") {

      ## if distance is not specified, it will fall back to a distance of 0
      if (is.null(distance)) {
          cli::cli_warn("{.val distance} wasn't specified. Using {.code distance = 0}.")
          distance <- 0
      }

      ## geographic CRS: spheroid (distance in metres);
      ## projected CRS: planar (distance in CRS units)
      if (crs_measure_info(crs_x, call = rlang::caller_env())$geographic) {

          ## When using Spheroid version, only point geometry is allowed
          assert_dwithin_points(conn, x_list$query_name, y_list$query_name)

          # st_predicate <- glue::glue("ST_DWithin_Spheroid(v1.{.ddbs_sql_ident(x_geom)}, v2.{.ddbs_sql_ident(y_geom)}, {distance})")
          st_predicate <- glue::glue("
              ST_DWithin_Spheroid(
                  ST_Point(ST_X(v1.{.ddbs_sql_ident(x_geom)}), ST_Y(v1.{.ddbs_sql_ident(x_geom)})), 
                  ST_Point(ST_X(v2.{.ddbs_sql_ident(y_geom)}), ST_Y(v2.{.ddbs_sql_ident(y_geom)})), 
                  {distance})
              ")
          if (!.ddbs_crs_equal(crs_x, 4326)) {
              cli::cli_warn(c(
                "Inputs are in {.val {crs_x$input}}, not {.val EPSG:4326}.",
                "i" = "Distance calculations may be less accurate.",
                "i" = "Consider transforming to {.val EPSG:4326} or a projected CRS."
              ))
          }
      } else {
          st_predicate <- glue::glue("ST_DWithin(v1.{.ddbs_sql_ident(x_geom)}, v2.{.ddbs_sql_ident(y_geom)}, {distance})")
      }

  } else {
      ## In every other case, it's a simple binary predicate with no extra arguments
      st_predicate <- glue::glue("{predicate}(v1.{.ddbs_sql_ident(x_geom)}, v2.{.ddbs_sql_ident(y_geom)})")
  }

  return(st_predicate)
} # nocov end



#' Helper to validate that the CRS of two tables match before a spatial operation
#'
#' @keywords internal
#' @noRd
validate_xy_crs <- function(
  crs_x,
  crs_y,
  conn,
  x_list,
  y_list
) { # nocov start
  if (!is.null(crs_x) && !is.null(crs_y)) {
       if (!.ddbs_crs_equal(crs_x, crs_y)) {
         cli::cli_abort("The Coordinates Reference System of {.arg x} and {.arg y} is different.")
       }
    } else {
       assert_crs(conn, x_list$query_name, y_list$query_name)
    }
} # nocov end




#' SQL statements that create the duckspatial macros
#'
#' @keywords internal
#' @noRd
duckspatial_macro_sql <- function() { # nocov start

  list(
    
    # --- geometry validation
    "CREATE OR REPLACE MACRO ddbs_is_simple(geom) AS ST_IsSimple(geom);",
    "CREATE OR REPLACE MACRO ddbs_is_valid(geom) AS ST_IsValid(geom);",
    "CREATE OR REPLACE MACRO ddbs_is_closed(geom) AS ST_IsClosed(geom);",
    "CREATE OR REPLACE MACRO ddbs_is_ring(geom) AS ST_IsRing(geom);",
    "CREATE OR REPLACE MACRO ddbs_is_empty(geom) AS ST_IsEmpty(geom);",
    "CREATE OR REPLACE MACRO ddbs_geometry_type(geom) AS ST_GeometryType(geom);",

    # --- measure functions
    "CREATE OR REPLACE MACRO ddbs_area(geom) AS (
      CASE 
        WHEN ST_CRS(geom) = 'EPSG:4326' THEN ST_Area_Spheroid(geom)
        ELSE ST_Area(geom)
      END
    );",

    "CREATE OR REPLACE MACRO ddbs_length(geom) AS (
      CASE 
        WHEN ST_CRS(geom) = 'EPSG:4326' THEN ST_Length_Spheroid(geom)
        ELSE ST_Length(geom)
      END
    );",

    "CREATE OR REPLACE MACRO ddbs_perimeter(geom) AS (
      CASE 
        WHEN ST_CRS(geom) = 'EPSG:4326' THEN ST_Perimeter_Spheroid(geom)
        ELSE ST_Perimeter(geom)
      END
    );",

    # --- aggregation functions
    "CREATE OR REPLACE MACRO ddbs_union_agg(geom) AS ST_Union_Agg(geom);",
    "CREATE OR REPLACE MACRO ddbs_union(geom) AS ST_Union_Agg(geom);",
    "CREATE OR REPLACE MACRO ddbs_intersection_agg(geom) AS ST_Intersection_Agg(geom);",

    # --- coordinate operations
    "CREATE OR REPLACE MACRO ddbs_x(geom) AS ST_X(geom);",
    "CREATE OR REPLACE MACRO ddbs_y(geom) AS ST_Y(geom);",
    "CREATE OR REPLACE MACRO ddbs_m(geom) AS ST_M(geom);",
    "CREATE OR REPLACE MACRO ddbs_z(geom) AS ST_Z(geom);",

    # --- dimension operations
    "CREATE OR REPLACE MACRO ddbs_has_z(geom) AS ST_HasZ(geom);",
    "CREATE OR REPLACE MACRO ddbs_has_m(geom) AS ST_HasM(geom);",

    # --- format conversion
    "CREATE OR REPLACE MACRO ddbs_as_text(geom) AS ST_AsText(geom);",
    "CREATE OR REPLACE MACRO ddbs_as_wkb(geom) AS ST_AsWKB(geom);",
    "CREATE OR REPLACE MACRO ddbs_as_hexwkb(geom) AS ST_AsHexWKB(geom);",
    "CREATE OR REPLACE MACRO ddbs_as_geojson(geom) AS ST_AsGeoJSON(geom);",

    # --- extent functions
    "CREATE OR REPLACE MACRO ddbs_bbox(geom) AS (
      SELECT {
        xmin: ST_XMin(ST_Extent(geom)),
        ymin: ST_YMin(ST_Extent(geom)),
        xmax: ST_XMax(ST_Extent(geom)),
        ymax: ST_YMax(ST_Extent(geom))
      }
    );",

    # --- geometry processing general
    "CREATE OR REPLACE MACRO ddbs_boundary(geom) AS ST_Boundary(geom);",
    "CREATE OR REPLACE MACRO 
      ddbs_buffer(geometry, distance, num_triangles := 8, cap_style := 'CAP_ROUND', join_style := 'JOIN_ROUND', mitre_limit := 1) AS 
      ST_Buffer(geometry, distance::DOUBLE, num_triangles::INTEGER, cap_style::VARCHAR, join_style::VARCHAR, mitre_limit::DOUBLE);
    ",
    "CREATE OR REPLACE MACRO ddbs_centroid(geom) AS ST_Centroid(geom);",
    "CREATE OR REPLACE MACRO 
      ddbs_concave_hull(geom, ratio := 0.5, allow_holes := TRUE) AS 
      ST_ConcaveHull(geom, ratio, allow_holes);
    ",
    "CREATE OR REPLACE MACRO ddbs_convex_hull(geom) AS ST_ConvexHull(geom);",
    "CREATE OR REPLACE MACRO ddbs_exterior_ring(geom) AS ST_ExteriorRing(geom);",
    "CREATE OR REPLACE MACRO ddbs_voronoi(geom) AS ST_VoronoiDiagram(geom);",
    "CREATE OR REPLACE MACRO ddbs_build_area(geom) AS ST_BuildArea(geom);",
    "CREATE OR REPLACE MACRO ddbs_line_node(geom) AS ST_Node(geom);",
    "CREATE OR REPLACE MACRO ddbs_reduce_precision(geom, grid_size) AS ST_ReducePrecision(geom, grid_size::DOUBLE);",
    "CREATE OR REPLACE MACRO ddbs_reverse(geom) AS ST_Reverse(geom);",
    "CREATE OR REPLACE MACRO ddbs_normalize(geom) AS ST_Normalize(geom);"


  )

} # nocov end


#' Helper to create macros for duckspatial functions
#'
#' Also creates the macro `duckspatial_macros_version()`, which returns a hash
#' of the macro definitions, so that `duckspatial_macros_current()` can tell
#' whether a connection already has this version of the macros.
#'
#' @keywords internal
#' @noRd
create_duckspatial_macros <- function(conn) { # nocov start

  macros <- duckspatial_macro_sql()
  invisible(lapply(macros, DBI::dbExecute, conn = conn))
  DBI::dbExecute(conn, glue::glue(
    "CREATE OR REPLACE MACRO duckspatial_macros_version() AS '{rlang::hash(macros)}';"
  ))
  invisible(TRUE)

} # nocov end


#' Whether a connection already has the current duckspatial macros
#'
#' Calls the `duckspatial_macros_version()` macro, which is much faster than
#' re-creating the macros or looking them up in `duckdb_functions()`.
#'
#' @keywords internal
#' @noRd
duckspatial_macros_current <- function(conn) {
  version <- tryCatch(
    DBI::dbGetQuery(conn, "SELECT duckspatial_macros_version() AS v")$v,
    error = function(e) NULL
  )
  identical(version, rlang::hash(duckspatial_macro_sql()))
}




#' Checks if a extension is installed
#'
#' @keywords internal
#' @noRd
check_installed_extension <- function(conn = NULL, extension) {

  ## Resolve connection
  conn <- conn %||% ddbs_default_conn()
  .ddbs_conn_check(conn)
  .ddbs_assert_character_scalar(extension, "extension")

  ## Get connection information
  ext_info <- DBI::dbGetQuery(
    conn,
    "SELECT * FROM duckdb_extensions() WHERE extension_name = ?",
    params = list(tolower(extension))
  )

  ## Error if extension is not installed
  if (isFALSE(ext_info$installed) || nrow(ext_info) == 0) {
    return(FALSE)
  } else {
    return(TRUE)
  }

}



#' @rdname duckspatial-dev-input
#' @export
.ddbs_check_extension <- function(conn = NULL, extension) {

  ## Resolve connection
  conn <- conn %||% ddbs_default_conn()
  .ddbs_conn_check(conn)
  assert_extension_name(extension)

  ## Must be installed before it can be loaded
  if (isFALSE(check_installed_extension(conn, extension))) {
    return(FALSE)
  }

  ## Load it if it is not already loaded
  ext_info <- DBI::dbGetQuery(
    conn,
    "SELECT * FROM duckdb_extensions() WHERE extension_name = ?",
    params = list(tolower(extension))
  )

  if (isFALSE(ext_info$loaded)) {
    suppressMessages(DBI::dbExecute(conn, glue::glue("LOAD {extension};")))
  }

  TRUE

}



#' Convert an sfc to a plain list of WKB raw vectors
#'
#' Uses `wk::as_wkb()` (much faster than `sf::st_as_binary()`), falling back to
#' sf when wk cannot handle the input. No EWKB/SRID: the CRS is set through
#' the DuckDB column type.
#'
#' @keywords internal
#' @noRd
ddbs_sfc_to_wkb <- function(x) { # nocov start
  wkb <- tryCatch(wk::as_wkb(x), error = function(e) sf::st_as_binary(x))
  attributes(wkb) <- NULL
  wkb
} # nocov end

#' @rdname duckspatial-dev-output
#' @export
.ddbs_sql_ident <- function(x) { # nocov start
  paste0('"', gsub('"', '""', x, fixed = TRUE), '"')
} # nocov end

#' @rdname duckspatial-dev-output
#' @export
.ddbs_sql_table <- function(x) { # nocov start
  x <- as.character(x)
  ## already quoted ("t" or "s"."t"): kept as is. Only well-formed quoted
  ## names, so that e.g. '"a"; DROP TABLE b' is quoted as a whole
  quoted <- '"([^"]|"")*"'
  if (length(x) == 1 && grepl(paste0("^", quoted, "(\\.", quoted, ")?$"), x)) return(x)
  parts <- if (length(x) == 2) x else strsplit(x, ".", fixed = TRUE)[[1]]
  paste(.ddbs_sql_ident(parts), collapse = ".")
} # nocov end



#' SQL and output helpers for packages extending duckspatial
#'
#' For developers of packages extending duckspatial. These helpers build the
#' SQL of a spatial operation and return its result the same way `ddbs_*()`
#' functions do. They are part of the developer API described in
#' `vignette("extending-duckspatial")` and follow the same deprecation rules
#' as user-facing functions.
#'
#' Building SQL:
#'
#' * `.ddbs_sql_ident()`: quotes identifiers (column, table or schema names).
#' * `.ddbs_sql_table()`: quotes a table name, splitting `"schema.table"` or
#'   `c(schema, table)`. Quoted names are returned as they are.
#' * `.ddbs_sql_string()`: quotes a string literal, with
#'   [DBI::dbQuoteString()] when `conn` is given.
#' * `.ddbs_sql_geom()`: wraps the geometry expression `fun` for output. For
#'   `mode = "sf"` without `name` it returns WKB (`ST_AsWKB()`); otherwise it
#'   casts to `GEOMETRY` carrying `crs`, so the CRS is stored in the column.
#' * `.ddbs_temp_view_name()`, `.ddbs_temp_table_name()`: unique names for
#'   temporary views and tables.
#'
#' Returning the result:
#'
#' * `.ddbs_create_table()`: writes `query` to the table `name`, dropping it
#'   first if `overwrite = TRUE`. Use it when the user gives `name`.
#' * `.ddbs_handle_query()`: otherwise, returns `query` as a `duckspatial_df`
#'   (backed by a temporary table) or as `sf`, depending on `mode`. Without
#'   `crs` and geometry column (`x_geom = character(0)`) it returns a lazy
#'   table.
#' * `.ddbs_overwrite_table()`: drops the table or view `x` if
#'   `overwrite = TRUE`.
#' * `.ddbs_feedback()`: prints the "Query successful" message, shown only
#'   with `ddbs_options(verbosity = "debug")`.
#'
#' @param x For `.ddbs_sql_ident()`, a character vector of unquoted
#'   identifiers. For `.ddbs_sql_table()` and `.ddbs_overwrite_table()`, a
#'   table name.
#' @param conn A DuckDB connection. For `.ddbs_sql_string()`, can be `NULL`.
#' @param fun Character. SQL expression returning a geometry, e.g.
#'   `"ST_Centroid(geom)"`.
#' @param name Table name to write the output to, or `NULL`.
#' @param crs CRS of the output: a `crs` object, anything accepted by
#'   [sf::st_crs()], or `NULL`.
#' @param mode Output mode, as returned by [.ddbs_get_mode()].
#' @param query Character. A `SELECT` query (without `CREATE` or trailing
#'   `;`).
#' @param x_geom Name of the geometry column of the output.
#' @param fun_group Integer. `1` (default) returns a spatial object; `2`
#'   returns the first column of the result as a vector, for `mode = "sf"`.
#' @param units Units to give the vector when `fun_group = 2`, or `NULL`.
#' @template overwrite
#' @template quiet
#'
#' @returns
#' * `.ddbs_sql_*()`, `.ddbs_temp_*_name()`: a character vector.
#' * `.ddbs_create_table()`: `TRUE`, invisibly.
#' * `.ddbs_handle_query()`: a `duckspatial_df`, an `sf` object, a vector or a
#'   lazy table (see above).
#' * `.ddbs_overwrite_table()`, `.ddbs_feedback()`: called for their side
#'   effects.
#'
#' @seealso [duckspatial-dev-input] to prepare the inputs,
#'   [duckspatial-dev-assert] to validate arguments.
#' @name duckspatial-dev-output
#' @keywords internal
#' @examples
#' duckspatial::.ddbs_sql_ident("my column")
#' duckspatial::.ddbs_sql_table("main.my_table")
#' duckspatial::.ddbs_sql_geom("ST_Centroid(geom)", name = NULL,
#'                             crs = "EPSG:4326", mode = "duckspatial")
NULL
