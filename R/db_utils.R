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
