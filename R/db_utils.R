#' Check and create schema
#'
#' @template conn
#' @param name A character string with the name of the schema to be created
#' @template quiet
#'
#' @returns TRUE (invisibly) for successful schema creation
#' @export
#'
#' @examples
#' ## load packages
#' \dontrun{
#' library(duckspatial)
#' library(duckdb)
#'
#' ## connect to in memory database
#' conn <- ddbs_create_conn(dbdir = "memory")
#'
#' ## create a new schema
#' ddbs_create_schema(conn, "new_schema")
#'
#' ## check schemas
#' dbGetQuery(conn, "SELECT * FROM information_schema.schemata;")
#'
#' ## disconnect from db
#' ddbs_stop_conn(conn)
#' }
ddbs_create_schema <- function(conn, name, quiet = FALSE) {

    # 1. Checks
    ## Check if connection is correct
    .ddbs_conn_check(conn)
    .ddbs_assert_name(name, allow_schema = FALSE)
    .ddbs_assert_logic(quiet, "quiet")
    ## Check if schema already exists
    namechar  <- DBI::dbQuoteString(conn,name)
    tmp.query <- paste0("SELECT EXISTS(SELECT 1 FROM pg_namespace WHERE nspname = ",
                        namechar, ");")
    schema    <- DBI::dbGetQuery(conn, tmp.query)[1, 1]
    ## If it exists return TRUE, otherwise, create the schema
    if (schema) {
        cli::cli_abort("Schema <{name}> already exists.")
    } else {
        DBI::dbExecute(
            conn,
            glue::glue("CREATE SCHEMA {.ddbs_sql_ident(name)};")
        )

        ddbs_success("Schema {name} created", quiet = quiet)
    }
    return(invisible(TRUE))

}





#' Create a spatial index on a table
#'
#' Creates an R-tree index on a geometry column of a DuckDB table, so that
#' selective spatial queries on it (e.g. [ddbs_filter()] or [ddbs_join()]
#' with a small area) only read the matching rows instead of the whole table.
#'
#' The index is used by `ST_Intersects()`, `ST_Within()`, `ST_Contains()`,
#' `ST_DWithin()`, `ST_Intersects_Extent()` and the other spatial predicates
#' when one side is the indexed column, also through plain views of the table.
#' It is not used by the `&&` operator. DuckDB keeps it up to date on
#' `INSERT`, and drops it with the table.
#'
#' Building the index takes about as long as a few full scans of the table,
#' and the index is kept in memory: it pays off for tables that are queried
#' many times. It can be combined with `ddbs_write_table(sort = "hilbert")`.
#' The index can be created on persistent and temporary tables, but not on
#' views.
#'
#' @template conn
#' @param name A character string with the name of the table, or
#'   `"schema.table"`.
#' @param geom_col Name of the geometry column to index. If `NULL` (default),
#'   the only `GEOMETRY` column of the table.
#' @param index_name Name of the index. If `NULL` (default),
#'   `"{table}_{geom_col}_rtree"`.
#' @param overwrite Boolean. If `TRUE`, an existing index with the same name
#'   is dropped first. Defaults to `FALSE`.
#' @template quiet
#'
#' @returns TRUE (invisibly) for successful index creation
#' @export
#'
#' @examples
#' \dontrun{
#' library(duckspatial)
#'
#' conn <- ddbs_create_conn(dbdir = "memory")
#'
#' countries <- ddbs_open_dataset(
#'   system.file("spatial/countries.geojson", package = "duckspatial")
#' )
#' ddbs_write_table(conn, countries, "countries")
#'
#' ## create the index
#' ddbs_create_index(conn, "countries")
#'
#' ## check the indexes of the database
#' DBI::dbGetQuery(conn, "SELECT index_name, table_name FROM duckdb_indexes()")
#'
#' ddbs_stop_conn(conn)
#' }
ddbs_create_index <- function(conn,
                              name,
                              geom_col = NULL,
                              index_name = NULL,
                              overwrite = FALSE,
                              quiet = FALSE) {

    # 1. Checks
    .ddbs_conn_check(conn)
    if (is.null(name)) cli::cli_abort("{.arg name} must be a character string.")
    .ddbs_assert_name(name)
    .ddbs_assert_name(geom_col, ref = "geom_col", allow_schema = FALSE)
    .ddbs_assert_name(index_name, ref = "index_name", allow_schema = FALSE)
    .ddbs_assert_logic(overwrite, "overwrite")
    .ddbs_assert_logic(quiet, "quiet")

    ## The table, resolved as DuckDB does: temporary tables first
    name_list <- .ddbs_get_query_name(name)
    params    <- list(name_list$schema_name, name_list$table_name)
    table_db  <- DBI::dbGetQuery(conn, "
        SELECT database_name FROM duckdb_tables()
        WHERE schema_name = ? AND table_name = ?
          AND database_name IN ('temp', current_database())
        ORDER BY database_name = 'temp' DESC
        LIMIT 1
    ", params = params)$database_name
    if (length(table_db) == 0) {
        is_view <- DBI::dbGetQuery(conn, "
            SELECT 1 FROM duckdb_views() WHERE schema_name = ? AND view_name = ?
        ", params = params)
        if (nrow(is_view) > 0) {
            cli::cli_abort("{.val {name_list$query_name}} is a view. An index can only be created on a table.")
        }
        cli::cli_abort("The table {.val {name_list$query_name}} does not exist.")
    }

    ## The geometry column
    geom_cols <- .ddbs_get_geom_name(conn, name_list$query_name)
    if (is.null(geom_col)) {
        if (length(geom_cols) == 0) {
            cli::cli_abort("The table {.val {name_list$query_name}} has no geometry column.")
        }
        if (length(geom_cols) > 1) {
            cli::cli_abort(c(
                "The table {.val {name_list$query_name}} has several geometry columns.",
                "i" = "Choose one with {.arg geom_col}: {.val {geom_cols}}."
            ))
        }
        geom_col <- geom_cols
    } else if (!geom_col %in% geom_cols) {
        cli::cli_abort("{.arg geom_col} must be a GEOMETRY column of {.val {name_list$query_name}}.")
    }

    ## The index name, unique within the schema of the table
    index_name <- index_name %||% paste0(name_list$table_name, "_", geom_col, "_rtree")
    index_exists <- nrow(DBI::dbGetQuery(conn, "
        SELECT 1 FROM duckdb_indexes()
        WHERE database_name = ? AND schema_name = ? AND index_name = ?
    ", params = list(table_db, name_list$schema_name, index_name))) > 0
    if (index_exists && !overwrite) {
        cli::cli_abort("The index {.val {index_name}} already exists. Use {.code overwrite = TRUE} to replace it.")
    }

    # 2. Create the index
    if (index_exists) {
        DBI::dbExecute(conn, glue::glue(
            "DROP INDEX {.ddbs_sql_ident(table_db)}.{.ddbs_sql_ident(name_list$schema_name)}.{.ddbs_sql_ident(index_name)}"
        ))
    }
    DBI::dbExecute(conn, glue::glue(
        "CREATE INDEX {.ddbs_sql_ident(index_name)} ON {name_list$sql_name} USING RTREE ({.ddbs_sql_ident(geom_col)})"
    ))

    ddbs_success("Index {index_name} created on {name_list$query_name}", quiet = quiet)
    return(invisible(TRUE))

}





#' Check tables and schemas inside a database
#'
#' @template conn
#' @param geom_type If `TRUE`, scans each spatial table to get the distinct
#'   geometry types (POINT, POLYGON, ...). This reads the data, so it can be
#'   slow on large tables or views over remote files. Default `FALSE`.
#'
#' @returns `data.frame`
#' @export
#'
#' @examples
#' \dontrun{
#' ## load packages
#' library(duckspatial)
#' 
#' ## create a duckdb database in memory (with spatial extension)
#' conn <- ddbs_create_conn(dbdir = "memory")
#' 
#' ## read some data
#' countries_ddbs <- ddbs_open_dataset(
#'   system.file("spatial/countries.geojson", 
#'   package = "duckspatial")
#' )
#' 
#' argentina_ddbs <- ddbs_open_dataset(
#'   system.file("spatial/argentina.geojson", 
#'   package = "duckspatial")
#' )
#' 
#' ## insert into the database
#' ddbs_write_table(conn, argentina_ddbs, "argentina")
#' ddbs_write_table(conn, countries_ddbs, "countries")
#' 
#' ## list tables in the database
#' ddbs_list_tables(conn)
#' }
ddbs_list_tables <- function(conn, geom_type = FALSE) {

  if (!.ddbs_conn_check(conn)) cli::cli_abort("{.arg conn} must be a {.cls duckdb_connection}.")

  ## 1. One metadata query: tables + geometry columns
  meta <- DBI::dbGetQuery(conn, "
      SELECT
        t.table_schema,
        t.table_name,
        t.table_type,
        c.column_name AS geom_col,
        c.data_type   AS geom_data_type
      FROM information_schema.tables t
      LEFT JOIN information_schema.columns c
        ON  t.table_catalog = c.table_catalog
        AND t.table_schema  = c.table_schema
        AND t.table_name    = c.table_name
        AND c.data_type ILIKE 'GEOMETRY%'
      ORDER BY t.table_schema, t.table_name, c.ordinal_position
    ")

  ## 2. CRS lives in the type itself: GEOMETRY('EPSG:4326') -> EPSG:4326
  crs_match <- regmatches(
    meta$geom_data_type,
    regexec("^GEOMETRY\\('((?:''|[^'])*)'\\)$", meta$geom_data_type,
            perl = TRUE, ignore.case = TRUE)
  )
  meta$crs <- vapply(
    crs_match,
    \(m) if (length(m) == 2L) gsub("''", "'", m[[2]], fixed = TRUE) else NA_character_,
    character(1)
  )

  ## 3. One row per table (several geometry columns are joined with ", ")
  key <- paste(meta$table_schema, meta$table_name, sep = "\r")
  out <- meta[!duplicated(key), c("table_schema", "table_name", "table_type")]
  out_key <- key[!duplicated(key)]
  collapse <- \(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0) NA_character_ else paste(x, collapse = ", ")
  }
  out$geometry_column <- vapply(out_key, \(k) collapse(meta$geom_col[key == k]), character(1), USE.NAMES = FALSE)
  out$crs             <- vapply(out_key, \(k) collapse(unique(meta$crs[key == k])), character(1), USE.NAMES = FALSE)
  out$is_spatial      <- !is.na(out$geometry_column)

  ## 4. Optional: geometry types need a scan of the data
  out$geometry_type <- rep(NA_character_, nrow(out))
  if (isTRUE(geom_type)) {
    for (i in which(out$is_spatial)) {
      ## first geometry column only
      g_col   <- meta$geom_col[key == out_key[i] & !is.na(meta$geom_col)][1]
      q_geom  <- DBI::dbQuoteIdentifier(conn, g_col)
      q_table <- DBI::dbQuoteIdentifier(
        conn, DBI::Id(schema = out$table_schema[i], table = out$table_name[i])
      )
      res <- tryCatch(
        DBI::dbGetQuery(conn, glue::glue("
          SELECT string_agg(DISTINCT ST_GeometryType({q_geom})::VARCHAR, ', ') AS gt
          FROM {q_table}
        ")),
        error = function(e) NULL
      )
      if (!is.null(res)) out$geometry_type[i] <- res$gt[[1]]
    }
  }

  rownames(out) <- NULL
  out[, c("table_schema", "table_name", "table_type",
          "is_spatial", "geometry_column", "crs", "geometry_type")]
}




#' Check first rows of the data 
#' 
#' Prints a transposed table of the first rows of a DuckDB table, similarly
#' as the S3 [dplyr::glimpse] method.
#'
#' @template conn
#' @template name
#' @template quiet
#'
#' @returns Invisibly `duckspatial_df` object
#' @export
#'
#' @examples
#' \dontrun{
#' library(duckspatial)
#'
#' # create a duckdb database in memory (with spatial extension)
#' conn <- ddbs_create_conn(dbdir = "memory")
#'
#' ## read data
#' argentina_sf <- ddbs_open_dataset(system.file("spatial/argentina.geojson", package = "duckspatial"))
#'
#' ## store in duckdb
#' ddbs_write_table(conn, argentina_sf, "argentina")
#'
#' ## glimpse the inserted table
#' ddbs_glimpse(conn, "argentina")
#' }
ddbs_glimpse <- function(
  conn,
  name,
  quiet = FALSE) {

  
  ## 1. Handle errors
  .ddbs_conn_check(conn)
  .ddbs_assert_name(name)
  .ddbs_assert_logic(quiet, "quiet")


  # 2. Prepare parameters for the query

  ## 2.1. Convenient names of table and/or schema.table
  name_list <- .ddbs_get_query_name(name)

  ## 2.2. Get column names
  x_geom    <- .ddbs_get_geom_name(conn, name_list$query_name)
  no_geom_cols <- .ddbs_get_geom_name(conn, name_list$query_name, rest = TRUE, collapse = TRUE)

  ## 2.3. Get the CRS
  crs <- ddbs_crs(name, conn)

  # 4. Get data

  ## 4.1. Build the query and retrieve the results
  data_tbl <- DBI::dbGetQuery(conn, glue::glue("
    SELECT
    {no_geom_cols}
    ST_AsWKB({.ddbs_sql_ident(x_geom)}) AS {.ddbs_sql_ident(x_geom)}
    FROM {name_list$sql_name}
    LIMIT 10;
  "))

  ## 4.2. Convert to sf
  data_sf <- convert_to_sf_wkb(
      data   = data_tbl,
      crs    = crs,
      x_geom = x_geom
  )
  
  ## 4.4. Convert sf to duckspatial_df
  result <- as_duckspatial_df(
    x        = data_sf,
    conn     = conn,
    crs      = crs,
    geom_col = x_geom
  )
  
  ## 4.5. Return glimpse.duckspatial.df() and the result
  glimpse(result)
  return(invisible(result))

}



#' Create a DuckDB connection with spatial extension
#'
#' It creates a DuckDB connection, and then it installs and loads the
#' spatial extension
#'
#' @param dbdir String. Either `"tempdir"`, `"memory"`, or a DuckDB database
#' file path with `.duckdb`, `.db`, or `.ddb` extension. Defaults to `"memory"`.
#' @template threads
#' @template memory_limit_gb
#' @param upgrade if TRUE, it upgrades the DuckDB extension to the latest version
#' @param ... Additional parameters to be passed to \code{\link[DBI]{dbConnect}}
#' @template duckdb_storage_version
#' 
#' @returns A `duckdb_connection`
#' @export
#'
#' @examples
#' \dontrun{
#' # load packages
#' library(duckspatial)
#'
#' # create a duckdb database in memory (with spatial extension)
#' conn <- ddbs_create_conn(dbdir = "memory")
#'
#' # create a duckdb database in disk  (with spatial extension)
#' conn <- ddbs_create_conn(dbdir = "tempdir")
#'
#' # create a connection with 1 thread and 2GB memory limit
#' conn <- ddbs_create_conn(threads = 1, memory_limit_gb = 2)
#' ddbs_stop_conn(conn)
#' }
ddbs_create_conn <- function(
  dbdir = "memory", 
  threads = NULL, 
  memory_limit_gb = NULL,
  upgrade = FALSE,
  ...,
  duckdb_storage_version = duckspatial_storage_default()) {

    duckdb_storage_version <- match_duckdb_storage_version(duckdb_storage_version)

    if (!dbdir %in% c("tempdir", "memory") && !has_duckdb_file_extension(dbdir)) {
      cli::cli_abort(
        "{.arg dbdir} should be {.val tempdir}, {.val memory}, or a file path with {.file .duckdb}, {.file .db}, or {.file .ddb} extension."
      )
    }

    assert_threads(threads)
    assert_memory_limit_gb(memory_limit_gb)

    # this creates a local database which allows DuckDB to
    # perform **larger-than-memory** workloads
    if(dbdir == 'tempdir'){
      
      db_path <- tempfile(pattern = 'duckspatial', fileext = '.duckdb')
      conn <- ddbs_open_persistent(
        db_path,
        duckdb_storage_version = duckdb_storage_version,
        read_only = FALSE,
        ...
      )
    } else if (dbdir == 'memory') {
      conn <- duckdb::dbConnect(
        duckdb::duckdb(
          dbdir = ":memory:"
          #, bigint = "integer64" ## in case the data includes big int
        ),
        geometry = "wk",
        ...
      )
    } else {
      conn <- ddbs_open_persistent(
        dbdir,
        duckdb_storage_version = duckdb_storage_version,
        read_only = FALSE,
        ...
      )
    }

    # Checks and installs the Spatial extension
    ddbs_install(conn, upgrade = upgrade, quiet = TRUE)
    ddbs_load(conn, quiet = TRUE)

    # Configure resources if requested
    ddbs_set_resources(conn, threads = threads, memory_limit_gb = memory_limit_gb)

    return(conn)
}





#' Get list of GDAL drivers and file formats
#'
#' @template conn_default
#'
#' @returns `data.frame`
#' @export
#'
#' @examples
#' \dontrun{
#' ## load package
#' library(duckspatial)
#'
#' ## database setup
#' conn <- ddbs_create_conn()
#'
#' ## check drivers
#' ddbs_drivers(conn)
#' }
ddbs_drivers <- function(conn = NULL) {
  if (is.null(conn)) {
    conn <- ddbs_default_conn()
    if (is.null(conn)) {
       conn <- ddbs_create_conn(dbdir = "memory")
       on.exit(ddbs_stop_conn(conn), add = TRUE)
    }
  }
  DBI::dbGetQuery(conn, "
      SELECT * FROM ST_Drivers()
    ")
}

#' Close a DuckDB connection
#'
#' @template conn
#'
#' @returns TRUE (invisibly) for successful disconnection
#' @export
#'
#' @examples
#' \dontrun{
#' ## load packages
#' library(duckspatial)
#'
#' ## create an in-memory duckdb database
#' conn <- ddbs_create_conn(dbdir = "memory")
#'
#' ## close the connection
#' ddbs_stop_conn(conn)
#' }
ddbs_stop_conn <- function(conn) {
    # Check if connection is correct
    .ddbs_conn_check(conn)

    # Disconnect from database and shutdown driver
    # Explicit driver shutdown is required on Windows to release file locks
    ddbs_checkpoint_if_possible(conn)
    drv <- conn@driver
    DBI::dbDisconnect(conn)
    if (inherits(drv, "duckdb_driver")) {
        duckdb::duckdb_shutdown(drv)
    }

    return(invisible(TRUE))
}
