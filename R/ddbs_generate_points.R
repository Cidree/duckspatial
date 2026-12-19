
#' Generate random points within the bounding box of the input
#'
#' Creates `n` random points within the bounding box of the whole input (all
#' geometries together), which may fall outside the geometries themselves.
#'
#' @template x
#' @param n Total number of random points to generate within the bounding box
#' @param seed A number for the random number generator
#' @template conn_null
#' @template name
#' @template mode
#' @template overwrite
#' @template quiet
#'
#' @template returns_mode
#' @export
#'
#' @examples
#' \dontrun{
#' ## load packages
#' library(duckspatial)
#'
#' # create a duckdb database in memory (with spatial extension)
#' conn <- ddbs_create_conn(dbdir = "memory")
#'
#' ## read data
#' argentina_ddbs <- ddbs_open_dataset(
#'   system.file("spatial/argentina.geojson", 
#'   package = "duckspatial")
#' )
#' 
#' ## store in duckdb
#' ddbs_write_table(conn, argentina_ddbs, "argentina")
#'
#' ## generate 100 random points within the bounding box
#' ddbs_generate_points("argentina", n = 100, conn)
#'
#' ## generate points without using a connection
#' ddbs_generate_points(argentina_ddbs, n = 100)
#' }
ddbs_generate_points <- function(
  x,
  n,
  seed = NULL,
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
) {

  # 0. Validate inputs
  .ddbs_assert_xy(x, "x")
  .ddbs_assert_numeric(n, "n")
  if (is.na(n) || n < 0 || n != round(n)) {
    cli::cli_abort("{.arg n} must be a non-negative whole number.")
  }
  if (!is.null(seed)) {
    .ddbs_assert_numeric(seed, "seed")
    if (is.na(seed) || seed != round(seed)) {
      cli::cli_abort("{.arg seed} must be a whole number.")
    }
  }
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
  crs_x <- ddbs_crs(x, conn)
  mode  <- .ddbs_get_mode(mode, name)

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
  
  ## 2.1. Get the bounding box of the input geometries
  bbox <- ddbs_bbox(x_list$query_name, by_feature = FALSE, conn = target_conn, quiet = TRUE)

  ## 2.2. Create the table and store it as a view
  view_name_tbl <- .ddbs_temp_view_name()
  ## write integers in full (1e6 is "1e+06" otherwise, a DOUBLE for DuckDB)
  n_sql <- sprintf("%.0f", n)
  generate_points_query <- if (is.null(seed)) {
    glue::glue("ST_GeneratePoints({{min_x: {bbox$xmin}, min_y: {bbox$ymin}, max_x: {bbox$xmax}, max_y: {bbox$ymax}}}::BOX_2D, {n_sql}) as geometry")
  } else {
    glue::glue("ST_GeneratePoints({{min_x: {bbox$xmin}, min_y: {bbox$ymin}, max_x: {bbox$xmax}, max_y: {bbox$ymax}}}::BOX_2D, {n_sql}, {sprintf('%.0f', seed)}) as geometry")
  }
  tmp.query   <- glue::glue("
    CREATE TEMP VIEW {.ddbs_sql_ident(view_name_tbl)} AS 
    SELECT
      ST_X(point) AS x,
      ST_Y(point) AS y,
    FROM 
       {generate_points_query};
  ")
  DBI::dbExecute(target_conn, tmp.query)

  ## 2.3. Build base query  
  st_function <- "ST_Point(x, y)"
  base.query <- glue::glue("
    SELECT {.ddbs_sql_geom(st_function, name, crs_x, mode)} as geometry
    FROM {view_name_tbl};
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
      query      = base.query,
      conn       = target_conn,
      mode       = mode,
      crs        = crs_x,
      x_geom     = "geometry"
    )
  }

}



#' Create a regular grid covering the input geometries
#'
#' Creates a regular grid of rectangular cells that cover the input geometries,
#' returning either the cells as polygons or their center points. It is the
#' DuckDB counterpart of [sf::st_make_grid()], built on `ST_AsGrid`.
#'
#' @template x
#' @param cellsize Numeric vector of length 1 or 2 with the cell size in the
#'   units of the CRS. A single value creates square cells; `c(x_size, y_size)`
#'   sets the width and height separately. Must be positive. If `NULL`
#'   (default), it is computed from `n`.
#' @param n Integer vector of length 1 or 2 with the number of cells in x and
#'   y over the bounding box of the whole input. Default is `10` (a 10 x 10
#'   grid). Ignored if `cellsize` is given.
#' @param what Character. `"polygons"` (default) returns each cell as a
#'   rectangle; `"centers"` returns the center point of each cell.
#' @param origin Numeric vector of length 2 (`c(x, y)`) with the bottom-left
#'   corner of the grid. If `NULL` (default), the bottom-left corner of the
#'   bounding box of the whole input is used, so the grids of all features are
#'   aligned.
#' @param all_touch Logical. If `TRUE` (default), every cell that intersects
#'   the geometry is returned. If `FALSE`, only cells whose center point is
#'   strictly inside the geometry are returned.
#' @template conn_null
#' @template name
#' @template mode
#' @template overwrite
#' @template quiet
#'
#' @details
#' The grid is computed for each feature, so the output has one row per cell
#' and feature, with the attributes of the input feature repeated on each of
#' its cells. A cell that intersects several features is returned once for
#' each of them.
#'
#' With `n`, the bounding box of the whole input is split into `n` cells in x
#' and y, but only the cells that touch each feature are returned, so the
#' output usually has fewer rows than the grid has cells.
#'
#' Point geometries are not supported. Empty geometries return no cells.
#'
#' @template returns_mode
#' @export
#'
#' @examples
#' \dontrun{
#' ## load packages
#' library(duckspatial)
#'
#' ## read data
#' argentina_ddbs <- ddbs_open_dataset(
#'   system.file("spatial/argentina.geojson",
#'   package = "duckspatial")
#' ) |>
#'   ddbs_transform("EPSG:3857")
#'
#' ## grid of 200 km cells covering Argentina
#' ddbs_make_grid(argentina_ddbs, cellsize = 200000)
#'
#' ## 20 x 30 grid over the bounding box of Argentina
#' ddbs_make_grid(argentina_ddbs, n = c(20, 30))
#'
#' ## center points of the cells fully within Argentina
#' ddbs_make_grid(
#'   argentina_ddbs,
#'   cellsize  = 200000,
#'   what      = "centers",
#'   all_touch = FALSE
#' )
#' }
ddbs_make_grid <- function(
  x,
  cellsize = NULL,
  n = 10,
  what = c("polygons", "centers"),
  origin = NULL,
  all_touch = TRUE,
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
) {

  # 0. Validate inputs
  .ddbs_assert_xy(x, "x")
  if (!is.null(cellsize) && (!is.numeric(cellsize) || !length(cellsize) %in% 1:2 || anyNA(cellsize) || any(cellsize <= 0))) {
    cli::cli_abort("{.arg cellsize} must be one or two positive numeric values.")
  }
  if (is.null(cellsize) && (!is.numeric(n) || !length(n) %in% 1:2 || anyNA(n) || any(n < 1) || any(n != round(n)))) {
    cli::cli_abort("{.arg n} must be one or two positive whole numbers.")
  }
  what <- match.arg(what)
  if (!is.null(origin) && (!is.numeric(origin) || length(origin) != 2 || anyNA(origin))) {
    cli::cli_abort("{.arg origin} must be a numeric vector of length 2, {.code c(x, y)}.")
  }
  if (!is.logical(all_touch) || length(all_touch) != 1 || is.na(all_touch)) {
    cli::cli_abort("{.arg all_touch} must be either TRUE or FALSE.")
  }
  .ddbs_assert_conn_x_name(conn, x, name)
  .ddbs_assert_conn_character(conn, x)
  .ddbs_assert_name(name)
  .ddbs_assert_name(mode, "mode")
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

  ## 2.1. Get the geometry column name
  x_geom <- sf_col_x %||% .ddbs_get_geom_name(target_conn, x_list$query_name)
  .ddbs_assert_geometry_column(x_geom, x_list)

  ## 2.2. Grid parameters: cell size (given, or from `n` over the bbox of
  ## the whole input) and origin (bottom-left corner of the whole input by
  ## default, so all features share the same grid)
  if (is.null(origin) || is.null(cellsize)) {
    bbox <- ddbs_bbox(x_list$query_name, by_feature = FALSE, conn = target_conn, quiet = TRUE)
  }
  if (is.null(cellsize)) {
    cellsize <- c(bbox$xmax - bbox$xmin, bbox$ymax - bbox$ymin) / rep_len(n, 2)
    if (any(!is.finite(cellsize) | cellsize <= 0)) {
      cli::cli_abort(c(
        "Cannot compute the cell size from {.arg n}: the bounding box of {.arg x} has zero width or height.",
        "i" = "Use {.arg cellsize} instead."
      ))
    }
  }
  cellsize <- rep_len(as.numeric(cellsize), 2)
  if (is.null(origin)) {
    origin <- c(bbox$xmin, bbox$ymin)
  }
  fmt <- function(v) format(v, digits = 17, scientific = FALSE, trim = TRUE)
  sx  <- fmt(cellsize[1])
  sy  <- fmt(cellsize[2])
  ox  <- fmt(origin[1])
  oy  <- fmt(origin[2])

  ## 2.3. Cell geometry: rectangle around the center, or the center itself
  st_function <- if (what == "polygons") {
    glue::glue(
      "ST_MakeEnvelope(cell.x - {sx}::DOUBLE / 2, cell.y - {sy}::DOUBLE / 2, ",
      "cell.x + {sx}::DOUBLE / 2, cell.y + {sy}::DOUBLE / 2)"
    )
  } else {
    "ST_Point(cell.x, cell.y)"
  }

  ## 2.4. Build the base query
  geom_ident <- .ddbs_sql_ident(x_geom)
  base.query <- glue::glue("
    WITH cells AS (
      SELECT
        * EXCLUDE ({geom_ident}),
        UNNEST(ST_AsGrid(
          {geom_ident},
          {ox}::DOUBLE, {oy}::DOUBLE,
          {sx}::DOUBLE, {sy}::DOUBLE,
          {tolower(all_touch)}
        )) AS cell
      FROM {x_list$query_name}
    )
    SELECT
      * EXCLUDE (cell),
      {.ddbs_sql_geom(st_function, name, crs_x, mode)} AS {geom_ident}
    FROM cells;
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
      crs    = crs_x,
      x_geom = x_geom
    )
  }

}
