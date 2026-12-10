

#' Template for unary functions without extra arguments (e.g. ST_Centroid)
#'
#' @template x
#' @template conn_null
#' @template name
#' @template mode
#' @template overwrite
#' @template quiet
#' @param fun The duckdb function to use
#' @param other_params string with other function-specific parameters
#' 
#' @template returns_mode
#' @keywords internal
#' @noRd
template_unary_ops <- function(
  x,
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE,
  fun,
  other_args = NULL,
  additional_clauses = NULL,
  drop_crs = FALSE) {

  # 0. Validate inputs
  .ddbs_assert_xy(x, "x")
  .ddbs_assert_conn_x_name(conn, x, name)
  .ddbs_assert_conn_character(conn, x)
  .ddbs_assert_name(name)
  .ddbs_assert_mode(mode)
  .ddbs_assert_logic(overwrite, "overwrite")
  .ddbs_assert_logic(quiet, "quiet")


  # 1. Prepare inputs
  
  ## 1.1. Normalize inputs (coerce tbl_duckdb_connection to duckspatial_df, 
  ## validate character table names)
  x <- .ddbs_normalize_input(x, conn)

  ## 1.2. Pre-extract attributes
  crs_x    <- ddbs_crs(x, conn)
  sf_col_x <- attr(x, "sf_column")
  mode     <- .ddbs_get_mode(mode, name)

  ## 1.3. Resolve spatial connections and handle imports
  resolve_conn <- .ddbs_resolve_conn(x, y = NULL, conn = conn, quiet = quiet)
  target_conn  <- resolve_conn$conn
  x            <- resolve_conn$x
  ## register cleanup of the connection
  on.exit(resolve_conn$cleanup(), add = TRUE)

  ## 1.4. Get list with query names for the input data
  x_list <- .ddbs_get_query_list(x, target_conn)
  on.exit(x_list$cleanup(), add = TRUE)


  # 2. Prepare the query

  ## 2.1. Get the geometry column name (try to extract from attributes, if not 
  ## available get it from the database)
  x_geom <- sf_col_x %||% .ddbs_get_geom_name(target_conn, x_list$query_name)
  .ddbs_assert_geometry_column(x_geom, x_list)

  ## 2.2. Build the function arguments
  ## if other_args is NULL, use only the geometry column name
  ## if is not NULL, append the rest of the function arguments
  if (is.null(other_args)) {
    args <- .ddbs_sql_ident(x_geom)
  } else {
    args <- sprintf(
      "%s, %s",
      .ddbs_sql_ident(x_geom),
      other_args
    )
  }

  ## Additional clauses for some functions
  additional_clauses <- if (is.function(additional_clauses)) {
    additional_clauses(.ddbs_sql_ident(x_geom))
  } else {
    additional_clauses %||% ""
  }

  ## 2.3. Other function-specific handling
  ## - ST_Buffer, check the units and warn if they aren't in meters
  if (tolower(fun) == "st_buffer") {
    crs_measure_info(crs_x, call = rlang::caller_env()) # aborts if there is no CRS
    crs_units <- crs_x$units_gdal
    if (!identical(crs_units, "metre")) cli::cli_warn("The input CRS is in {crs_units}s. This function calculates the buffer in those units.")
  }

  ## 2.4. Build the base query (depends on the output type - sf, duckspatial_df, table)
  ## When the operation moves geometries out of their CRS (e.g. ST_AsMVTGeom,
  ## which maps to tile pixel coordinates), the output must not carry the source
  ## CRS metadata.
  out_crs <- if (drop_crs) sf::st_crs(NA) else crs_x
  st_function <- glue::glue("{fun}({args})")
  base.query <- glue::glue("
    SELECT *
    REPLACE ({.ddbs_sql_geom(st_function, name, out_crs, mode)} AS {.ddbs_sql_ident(x_geom)})
    FROM {x_list$query_name}
    {additional_clauses};
  ")


  # 3. Table creation if name is provided, or
  # create duckspatial_df or sf object if name is NULL
  if (!is.null(name)) {
    .ddbs_create_table(
      conn      = target_conn,
      name      = name,
      query     = base.query,
      overwrite = overwrite,
      quiet     = quiet
    )
  } else {
    .ddbs_handle_query(
      query  = base.query,
      conn   = target_conn,
      mode   = mode,
      crs    = out_crs,
      x_geom = x_geom
    )
  }

}






#' Template for geom converstion funs (e.g. ST_AsWKB)
#'
#' @template x
#' @template conn_null
#' @param fun The duckdb function to use
#' 
#' @returns Character vector or list
#' @keywords internal
#' @noRd
template_geometry_conversion <- function(
  x,
  conn = NULL,
  fun
) {

  # 0. Validate inputs
  .ddbs_assert_xy(x, "x")
  .ddbs_assert_conn_character(conn, x)


  # 1. Prepare inputs
  
  ## 1.1. Normalize inputs (coerce tbl_duckdb_connection to duckspatial_df, 
  ## validate character table names)
  x <- .ddbs_normalize_input(x, conn)

  ## 1.2. Pre-extract attributes
  sf_col_x <- attr(x, "sf_column")

  ## 1.3. Resolve spatial connections and handle imports
  resolve_conn <- .ddbs_resolve_conn(x, y = NULL, conn = conn, quiet = TRUE)
  target_conn  <- resolve_conn$conn
  x            <- resolve_conn$x
  ## register cleanup of the connection
  on.exit(resolve_conn$cleanup(), add = TRUE)

  ## 1.4. Get list with query names for the input data
  x_list <- .ddbs_get_query_list(x, target_conn)
  on.exit(x_list$cleanup(), add = TRUE)


  # 2. Prepare the query

  ## 2.1. Get the geometry column name (try to extract from attributes, if not 
  ## available get it from the database)
  x_geom <- sf_col_x %||% .ddbs_get_geom_name(target_conn, x_list$query_name)
  .ddbs_assert_geometry_column(x_geom, x_list)


  # 3. Create the query and retrieve the results

  ## 3.1. create query
  tmp.query <- glue::glue("
      SELECT {fun}({.ddbs_sql_ident(x_geom)}) as geometry
      FROM {x_list$query_name};
  ")

  ## 3.2. retrieve results from the query
  data_tbl <- DBI::dbGetQuery(target_conn, tmp.query)
  data_vec <- data_tbl$geometry

  return(data_vec)

}





#' Template for parsing serialized geometries into a spatial object
#'
#' Inverse of \code{template_geometry_conversion()}: takes an R vector of
#' serialized geometries (WKT, HEXWKB, GeoJSON or a list of raw WKB vectors)
#' and builds a geometry column via a DuckDB \code{ST_GeomFrom*} function.
#'
#' @param x Character vector (or list of raw vectors for WKB) of serialized
#'   geometries.
#' @param crs CRS to assign to the resulting geometries.
#' @param ... Named vectors of additional attribute columns.
#' @param geom_col Name of the output geometry column.
#' @template conn_null
#' @template name
#' @template mode
#' @template overwrite
#' @template quiet
#' @param fun The DuckDB \code{ST_GeomFrom*} function to use.
#' @param input Either \code{"character"} (text input) or \code{"blob"} (raw WKB).
#'
#' @keywords internal
#' @noRd
template_geom_from <- function(
  x,
  crs = NULL,
  ...,
  geom_col = "geometry",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE,
  fun,
  input = c("character", "blob")) {

  input <- match.arg(input)

  # 0. Validate inputs
  .ddbs_assert_name(name)
  .ddbs_assert_mode(mode)
  .ddbs_assert_logic(overwrite, "overwrite")
  .ddbs_assert_logic(quiet, "quiet")
  .ddbs_assert_character_scalar(geom_col, "geom_col")

  if (input == "character") {
    if (!is.character(x)) {
      cli::cli_abort("{.arg x} must be a character vector of serialized geometries.")
    }
  } else {
    if (!is.list(x) || !all(vapply(x, is.raw, logical(1)))) {
      cli::cli_abort("{.arg x} must be a list of raw vectors (WKB).")
    }
  }

  n <- length(x)

  dots <- list(...)
  if (length(dots) > 0) {
    if (is.null(names(dots)) || any(names(dots) == "")) {
      cli::cli_abort("All arguments passed via {.arg ...} must be named.")
    }
    conflict <- intersect(names(dots), geom_col)
    if (length(conflict) > 0) {
      cli::cli_abort(
        "Column name{?s} {.val {conflict}} in {.arg ...} conflict with the geometry column name."
      )
    }
    bad_len <- names(dots)[vapply(dots, length, integer(1)) != n]
    if (length(bad_len) > 0) {
      cli::cli_abort(
        "Extra column{?s} {.val {bad_len}} must have the same length as {.arg x} ({n})."
      )
    }
  }

  if (!is.null(name) && is.null(conn)) {
    cli::cli_abort(
      "If {.arg name} is provided, {.arg conn} must be a valid DuckDB connection."
    )
  }

  # 1. Resolve connection and mode
  target_conn <- conn %||% ddbs_default_conn()
  mode        <- .ddbs_get_mode(mode, name)

  # 2. Build a data frame with the serialized column (+ extras) and write a temp
  #    table. Use an index column to guarantee the right number of rows when the
  #    serialized column is a list of raw vectors.
  scol <- ".ddbs_serialized"
  df   <- data.frame(.ddbs_idx = seq_len(n))
  df[[scol]] <- x
  for (nm in names(dots)) df[[nm]] <- dots[[nm]]
  df[[".ddbs_idx"]] <- NULL

  tmp_name <- .ddbs_temp_table_name()
  DBI::dbWriteTable(target_conn, tmp_name, df, temporary = TRUE)
  on.exit(DBI::dbRemoveTable(target_conn, tmp_name), add = TRUE)

  # 3. Build the ST_GeomFrom* expression (cast to GEOMETRY so .ddbs_sql_geom
  #    can further annotate it with the CRS)
  st_fun    <- glue::glue('({fun}("{scol}")::GEOMETRY)')
  geom_expr <- .ddbs_sql_geom(st_fun, name, crs, mode)

  # 4. Build the SELECT clause, dropping the serialized column and keeping extras
  select_clause <- if (length(dots) > 0) {
    glue::glue('SELECT * EXCLUDE ("{scol}"),')
  } else {
    "SELECT"
  }
  base_query <- glue::glue(
    '{select_clause} {geom_expr} AS "{geom_col}" FROM "{tmp_name}";'
  )

  # 5. Handle output
  if (!is.null(name)) {
    .ddbs_create_table(
      conn      = target_conn,
      name      = name,
      query     = base_query,
      overwrite = overwrite,
      quiet     = quiet
    )
  } else {
    .ddbs_handle_query(
      query  = base_query,
      conn   = target_conn,
      mode   = mode,
      crs    = crs,
      x_geom = geom_col
    )
  }

}





#' Template for measure functions that return a vector (e.g. ST_Area)
#'
#' @template x
#' @template conn_null
#' @template name
#' @template new_column
#' @template mode
#' @template overwrite
#' @template quiet
#' @param fun The duckdb function to use
#' 
#' @returns When `new_column = NULL` it returns a `units` vector in \eqn{m^2}. When `new_column` is not NULL, the
#' output depends on the \code{mode} argument (or global preference set by \code{\link{ddbs_options}}):
#'   \itemize{
#'     \item \code{duckspatial} (default): A \code{duckspatial_df} (lazy spatial data frame) backed by dbplyr/DuckDB.
#'     \item \code{sf}: An eagerly collected \code{sf} object in R memory.
#' }
#' When \code{name} is provided, the result is also written as a table or view in DuckDB and the function returns \code{TRUE} (invisibly).
#' 
#' @keywords internal
#' @noRd
template_measure <- function(
  x,
  conn = NULL,
  name = NULL,
  new_column = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE,
  fun = c("ST_Area", "ST_Length", "ST_Perimeter")) {
  
  # Match and validate fun
  fun <- match.arg(fun)

  # 0. Validate inputs
  .ddbs_assert_xy(x, "x")
  .ddbs_assert_conn_x_name(conn, x, name)
  .ddbs_assert_conn_character(conn, x)
  .ddbs_assert_name(name)
  .ddbs_assert_character_scalar(new_column, "new_column")
  .ddbs_assert_mode(mode)
  .ddbs_assert_logic(overwrite, "overwrite")
  .ddbs_assert_logic(quiet, "quiet")
  
  if (!is.null(name) && is.null(new_column)) {
      cli::cli_abort("Please, specify the {.arg new_column} name.")
  }

  # 1. Prepare inputs
  
  ## 1.1. Normalize inputs (coerce tbl_duckdb_connection to duckspatial_df, 
  ## validate character table names)
  x <- .ddbs_normalize_input(x, conn)

  ## 1.2. Pre-extract attributes
  crs_x     <- ddbs_crs(x, conn)
  sf_col_x  <- attr(x, "sf_column")
  mode      <- .ddbs_get_mode(mode, name)
  crs_info  <- crs_measure_info(crs_x, call = rlang::caller_env())

  ## 1.3. Resolve spatial connections and handle imports
  resolve_conn <- .ddbs_resolve_conn(x, y = NULL, conn = conn, quiet = quiet)
  target_conn  <- resolve_conn$conn
  x            <- resolve_conn$x
  ## register cleanup of the connection
  on.exit(resolve_conn$cleanup(), add = TRUE)

  ## 1.4. Get list with query names for the input data
  x_list <- .ddbs_get_query_list(x, target_conn)
  on.exit(x_list$cleanup(), add = TRUE)


  # 2. Prepare the query

  ## 2.1. Get the geometry column name (try to extract from attributes, if not 
  ## available get it from the database)
  x_geom <- sf_col_x %||% .ddbs_get_geom_name(target_conn, x_list$query_name)
  .ddbs_assert_geometry_column(x_geom, x_list)

  ## 3.2. Geographic CRS: ST_*_Spheroid uses the WGS84 ellipsoid and returns
  ## metres. Warn when the CRS is geographic but not WGS84
  if (crs_info$geographic && !.ddbs_crs_equal(crs_x, 4326)) {
      cli::cli_warn(
        "Input is in {.val {crs_x$input}}, not {.val EPSG:4326}. {fun} calculations may be less accurate. Consider transforming to {.val EPSG:4326} or a projected CRS."
      )
  }

  ## 3.3. Build the appropriate ST function based on fun and CRS
  ## Use spheroid version for geographic coordinates
  if (!crs_info$geographic) {
    st_function <- glue::glue("{fun}({.ddbs_sql_ident(x_geom)})")
  } else {
    st_function <- glue::glue("{fun}_Spheroid({.ddbs_sql_ident(x_geom)})")
  }
  
  ## 3.4. Determine units for output: metres for geographic CRSs, the CRS
  ## units otherwise (NULL, i.e. no units, when sf cannot identify them)
  output_units <- crs_info$units
  if (!is.null(output_units) && fun == "ST_Area") output_units <- paste0(output_units, "^2")

  ## 3.5. Build the base query. For sf we will return an units vector
  if (mode == "sf") {
    base.query <- glue::glue("
      SELECT {st_function} AS {.ddbs_sql_ident(new_column)}
      FROM {x_list$query_name};
    ")
  } else {
    base.query <- glue::glue("
      SELECT 
        * EXCLUDE {.ddbs_sql_ident(x_geom)},
        {st_function} AS {.ddbs_sql_ident(new_column)},
        {.ddbs_sql_geom(.ddbs_sql_ident(x_geom), name, crs_x, mode)} AS {.ddbs_sql_ident(x_geom)}
      FROM 
        {x_list$query_name};
    ")
  }


  # 3. Table creation if name is provided, or 
  # create duckspatial_df or sf object if name is NULL
  if (!is.null(name)) {
    .ddbs_create_table(
      conn      = target_conn,
      name      = name,
      query     = base.query,
      overwrite = overwrite,
      quiet     = quiet
    )
  } else {
    .ddbs_handle_query(
      query      = base.query,
      conn       = target_conn,
      mode       = mode,
      crs        = crs_x,
      x_geom     = x_geom,
      fun_group  = 2,
      units      = output_units
    )
  }

}






#' Template for unary functions without extra arguments (e.g. ST_IsValid)
#'
#' @template x
#' @template by_feature
#' @template conn_null
#' @template name
#' @template new_column
#' @template mode
#' @template overwrite
#' @template quiet
#' @param fun The duckdb function to use
#' 
#' @returns
#' \itemize{
#'   \item \code{mode = "duckspatial"} (default): A \code{duckspatial_df} (lazy spatial data frame) backed by dbplyr/DuckDB.
#'   \item \code{mode = "sf"}: An eagerly collected vector in R memory.
#'   \item When \code{name} is provided: writes the table in the DuckDB connection and returns \code{TRUE} (invisibly).
#' }
#' 
#' @keywords internal
#' @noRd
template_new_column <- function(
  x,
  by_feature = TRUE,
  conn = NULL,
  name = NULL,
  new_column = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE,
  fun) {

  # 0. Validate inputs
  .ddbs_assert_xy(x, "x")
  .ddbs_assert_logic(by_feature, "by_feature")
  .ddbs_assert_name(name)
  .ddbs_assert_character_scalar(new_column, "new_column")
  .ddbs_assert_mode(mode)
  .ddbs_assert_logic(overwrite, "overwrite")
  .ddbs_assert_logic(quiet, "quiet")
  .ddbs_assert_conn_x_name(conn, x, name)
  .ddbs_assert_conn_character(conn, x)

  if (!is.null(name) && is.null(new_column)) cli::cli_abort("Please, specify the {.arg new_column} name.")


  # 1. Prepare inputs
  
  ## 1.1. Normalize inputs (coerce tbl_duckdb_connection to duckspatial_df, 
  ## validate character table names)
  x <- .ddbs_normalize_input(x, conn)

  ## 1.2. Pre-extract attributes
  crs_x    <- ddbs_crs(x, conn)
  sf_col_x <- attr(x, "sf_column")
  mode     <- .ddbs_get_mode(mode, name)

  ## 1.3. Resolve spatial connections and handle imports
  resolve_conn <- .ddbs_resolve_conn(x, y = NULL, conn = conn, quiet = quiet)
  target_conn  <- resolve_conn$conn
  x            <- resolve_conn$x
  ## register cleanup of the connection
  on.exit(resolve_conn$cleanup(), add = TRUE)

  ## 1.4. Get list with query names for the input data
  x_list <- .ddbs_get_query_list(x, target_conn)
  on.exit(x_list$cleanup(), add = TRUE)


  # 2. Prepare the query

  ## 2.1. Get the geometry column name (try to extract from attributes, if not 
  ## available get it from the database)
  x_geom <- sf_col_x %||% .ddbs_get_geom_name(target_conn, x_list$query_name)
  .ddbs_assert_geometry_column(x_geom, x_list)

  ## 2.2. Compute if by_feature = FALSE (returns always a single value)
  ## - For functions ST_Has*() - if 1 is TRUE, return TRUE
  ## - For functions ST_is_*() - if 1 is FALSE, return FALSE
  ## - For coordinate bound functions - aggregate in SQL, return global max/min
  if (isFALSE(by_feature)) {
    if (!is.null(name)) {
      cli::cli_warn("{.arg name} is ignored when {.code by_feature = FALSE}.")
    }
    fun_lower <- tolower(fun)

    ## For coordinate max functions: return the global maximum across all features
    if (fun_lower %in% c("st_xmax", "st_ymax", "st_zmax", "st_mmax")) {
      tmp.query <- glue::glue("
        SELECT MAX({fun}({.ddbs_sql_ident(x_geom)})) as {.ddbs_sql_ident(new_column)}
        FROM {x_list$query_name};
      ")
      data_tbl <- DBI::dbGetQuery(target_conn, tmp.query)
      return(max(data_tbl[1, ]))
    }

    ## For coordinate min functions: return the global minimum across all features
    if (fun_lower %in% c("st_xmin", "st_ymin", "st_zmin", "st_mmin")) {
      tmp.query <- glue::glue("
        SELECT MIN({fun}({.ddbs_sql_ident(x_geom)})) as {.ddbs_sql_ident(new_column)}
        FROM {x_list$query_name};
      ")
      data_tbl <- DBI::dbGetQuery(target_conn, tmp.query)
      return(min(data_tbl[1, ]))
    }

    ## Original behavior for logical functions
    tmp.query <- glue::glue("
      SELECT {fun}({.ddbs_sql_ident(x_geom)}) as {.ddbs_sql_ident(new_column)}
      FROM {x_list$query_name};
    ")
    data_tbl <- DBI::dbGetQuery(target_conn, tmp.query)

    ## Return TRUE if any is TRUE
    if (fun_lower %in% c("st_hasz", "st_hasm")) {
      return(any(data_tbl[[1]], na.rm = TRUE))
    } else {
      return(all(data_tbl[1, ]))
    }
  }

  ## 2.3. Build the base query (depends on the output type - sf, duckspatial_df, table)
  st_function <- glue::glue("{.ddbs_sql_ident(x_geom)}")

  if (mode == "sf") {
    base.query <- glue::glue("
      SELECT {fun}({.ddbs_sql_ident(x_geom)}) as {.ddbs_sql_ident(new_column)},
      FROM {x_list$query_name};
    ")
  } else {
    base.query <- glue::glue("
      SELECT 
        * EXCLUDE {.ddbs_sql_ident(x_geom)},
        {fun}({.ddbs_sql_ident(x_geom)}) AS {.ddbs_sql_ident(new_column)},
        {.ddbs_sql_geom(.ddbs_sql_ident(x_geom), name, crs_x, mode)} AS {.ddbs_sql_ident(x_geom)}
      FROM 
        {x_list$query_name};
    ")
  }


  # 3. Table creation if name is provided, or 
  # create duckspatial_df or sf object if name is NULL
  if (!is.null(name)) {
    .ddbs_create_table(
      conn      = target_conn,
      name      = name,
      query     = base.query,
      overwrite = overwrite,
      quiet     = quiet
    )
  } else {
    .ddbs_handle_query(
      query  = base.query,
      conn   = target_conn,
      mode   = mode,
      crs    = crs_x,
      x_geom = x_geom,
      fun_group  = 2,
      units      = NULL
    )
  }

}




#' Template for spatial clustering window functions
#'
#' Adds a cluster id column computed with a DuckDB clustering window function
#' (e.g. `ST_ClusterDBSCAN`, `ST_ClusterKMeans`). Rows are numbered first, the
#' window is ordered by that number (so results are deterministic for the input
#' order), and the output is returned in the input order.
#'
#' @template x
#' @param by Character vector of columns to partition by, or `NULL`.
#' @template new_column
#' @template conn_null
#' @template name
#' @template mode
#' @template overwrite
#' @template quiet
#' @param fun_sql A function taking the quoted geometry column name and
#' returning the window function call without the `OVER` clause, e.g.
#' `function(geom) glue::glue("ST_ClusterKMeans({geom}, 3)")`.
#'
#' @returns
#' \itemize{
#'   \item \code{mode = "duckspatial"} (default): A \code{duckspatial_df} with the new column.
#'   \item \code{mode = "sf"}: An eagerly collected vector in R memory.
#'   \item When \code{name} is provided: writes the table in the DuckDB connection and returns \code{TRUE} (invisibly).
#' }
#'
#' @keywords internal
#' @noRd
template_cluster <- function(
  x,
  by = NULL,
  new_column = "cluster_id",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE,
  fun_sql) {

  # 0. Validate inputs
  .ddbs_assert_xy(x, "x")
  if (!is.null(by) && (!is.character(by) || length(by) == 0)) {
    cli::cli_abort("{.arg by} must be a character vector of column names or {.code NULL}.")
  }
  .ddbs_assert_character_scalar(new_column, "new_column")
  .ddbs_assert_name(name)
  .ddbs_assert_mode(mode)
  .ddbs_assert_logic(overwrite, "overwrite")
  .ddbs_assert_logic(quiet, "quiet")
  .ddbs_assert_conn_x_name(conn, x, name)
  .ddbs_assert_conn_character(conn, x)


  # 1. Prepare inputs
  x <- .ddbs_normalize_input(x, conn)

  crs_x    <- ddbs_crs(x, conn)
  sf_col_x <- attr(x, "sf_column")
  mode     <- .ddbs_get_mode(mode, name)

  resolve_conn <- .ddbs_resolve_conn(x, y = NULL, conn = conn, quiet = quiet)
  target_conn  <- resolve_conn$conn
  x            <- resolve_conn$x
  on.exit(resolve_conn$cleanup(), add = TRUE)

  x_list <- .ddbs_get_query_list(x, target_conn)
  on.exit(x_list$cleanup(), add = TRUE)


  # 2. Prepare the query
  x_geom <- sf_col_x %||% .ddbs_get_geom_name(target_conn, x_list$query_name)
  .ddbs_assert_geometry_column(x_geom, x_list)
  if (!is.null(by)) .ddbs_assert_col_exists(target_conn, x_list$query_name, by, "x")

  ## 2.1. Window clause: partition by `by`, ordered by the input row number,
  ## so the clustering is deterministic for the input order
  rn_col    <- .ddbs_sql_ident("__ddbs_rn__")
  partition <- if (is.null(by)) "" else paste0("PARTITION BY ", paste0(.ddbs_sql_ident(by), collapse = ", "), " ")
  cluster_expr <- glue::glue("({fun_sql(.ddbs_sql_ident(x_geom))} OVER ({partition}ORDER BY {rn_col}))::INTEGER")

  ## 2.2. Number rows, compute the clusters, and restore the input order
  src.query <- glue::glue("SELECT *, row_number() OVER () AS {rn_col} FROM {x_list$query_name}")

  if (mode == "sf") {
    base.query <- glue::glue("
      SELECT {cluster_expr} AS {.ddbs_sql_ident(new_column)}
      FROM ({src.query})
      ORDER BY {rn_col};
    ")
  } else {
    base.query <- glue::glue("
      SELECT
        * EXCLUDE ({.ddbs_sql_ident(x_geom)}, {rn_col}),
        {cluster_expr} AS {.ddbs_sql_ident(new_column)},
        {.ddbs_sql_geom(.ddbs_sql_ident(x_geom), name, crs_x, mode)} AS {.ddbs_sql_ident(x_geom)}
      FROM ({src.query})
      ORDER BY {rn_col};
    ")
  }


  # 3. Output
  if (!is.null(name)) {
    .ddbs_create_table(
      conn      = target_conn,
      name      = name,
      query     = base.query,
      overwrite = overwrite,
      quiet     = quiet
    )
  } else {
    .ddbs_handle_query(
      query  = base.query,
      conn   = target_conn,
      mode   = mode,
      crs    = crs_x,
      x_geom = x_geom,
      fun_group = 2,
      units     = NULL
    )
  }

}
