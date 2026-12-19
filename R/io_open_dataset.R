#' Open spatial dataset lazily via DuckDB
#'
#' Reads spatial data directly from disk using DuckDB's spatial extension or 
#' native Parquet reader, returning a \code{duckspatial_df} object for lazy processing.
#'
#' @param path Path to spatial file. Supports Parquet (`.parquet`, with optional GeoParquet metadata),
#'   GeoJSON, GeoPackage, Shapefile, FlatGeoBuf, OSM PBF, DuckDB database files
#'   (`.duckdb`, `.db`, and `.ddb`), and other GDAL-supported formats.
#' @param crs Coordinate reference system. Can be an EPSG code (e.g., 4326),
#'   a CRS string, or an \code{sf} crs object. If \code{NULL} (default),
#'   attempts to auto-detect from the file, including native DuckDB CRS metadata
#'   and duckspatial-managed column-comment metadata for compatibility
#'   `.duckdb` files.
#' @param layer Layer name or index to read (ST_Read). For DuckDB database
#'   files, this is required and specifies the table name to read. Default is
#'   NULL (first layer for ST_Read, with a warning naming it when the file
#'   has more than one layer).
#' @param geom_col Name of the geometry column. Default is \code{NULL}, which attempts 
#'   auto-detection.
#' @param conn DuckDB connection to use. If NULL, uses the default connection.
#' 
#' @param parquet_binary_as_string Logical. (Parquet) If TRUE, load binary columns as strings.
#' @param parquet_file_row_number Logical. (Parquet) If TRUE, include a `file_row_number` column.
#' @param parquet_filename Logical. (Parquet) If TRUE, include a `filename` column.
#' @param parquet_hive_partitioning Logical. (Parquet) If TRUE, interpret path as Hive partitioned.
#' @param parquet_union_by_name Logical. (Parquet) If TRUE, unify columns by name.
#' @param parquet_encryption_config Not supported yet. Must be `NULL`.
#' 
#' @param read_shp_mode Mode for reading Shapefiles. "ST_ReadSHP" (default, fast native reader) or "GDAL" (ST_Read).
#' @param read_osm_mode Mode for reading OSM PBF files. "GDAL" (default, ST_Read) or "ST_ReadOSM" (fast native reader, no geometry).
#' @param shp_encoding Encoding for Shapefiles when using "ST_ReadSHP" (e.g., "UTF-8", "ISO-8859-1").
#' 
#' @param spatial_filter Optional WKB geometry (as raw vector or hex
#'   string). Only rows whose geometry intersects it are kept. Works for Parquet
#'   and for files read with ST_Read (see Details).
#' @param spatial_filter_box Optional bounding box as a numeric vector
#'   \code{c(xmin, ymin, xmax, ymax)}. Only rows whose bounding box intersects
#'   it are kept. Works for Parquet and for files read with ST_Read (see Details).
#' @param gdal_spatial_filter,gdal_spatial_filter_box `r lifecycle::badge("deprecated")`
#'   Use `spatial_filter` and `spatial_filter_box` instead.
#' @param gdal_keep_wkb Logical. If TRUE, return WKB blobs instead of GEOMETRY type (ST_Read only).
#' @param gdal_max_batch_size Integer. Maximum batch size for reading (ST_Read only).
#' @param gdal_sibling_files Character vector. List of sibling files (ST_Read only).
#' @param gdal_allowed_drivers Character vector. List of allowed GDAL drivers (ST_Read only).
#' @param gdal_open_options Character vector. Driver-specific open options (ST_Read only).
#'
#' @details
#' \code{spatial_filter} and \code{spatial_filter_box} are applied lazily as a
#' \code{WHERE} clause directly on the file scan, so the dataset only contains
#' the rows in that area:
#' \itemize{
#'   \item With \code{ST_Read()} (GDAL formats), DuckDB pushes the filter down
#'     to GDAL, which can use the format's spatial index (e.g. the R-tree of a
#'     GeoPackage).
#'   \item With Parquet files that use the native geometry type (e.g. written
#'     with \code{ddbs_write_dataset(geoparquet_version = "v2")}), DuckDB skips
#'     the row groups whose bounding box is outside the filter. This works best
#'     when rows are spatially sorted (\code{sort = "hilbert"}), and for remote
#'     files the skipped row groups are never downloaded. GeoParquet 1.0 files
#'     are filtered too, but every row group is read, unless the file declares
#'     a bounding-box column (GeoParquet 1.1 \code{covering}, as in Overture
#'     Maps files): the filter is then also checked against that column, which
#'     lets DuckDB skip row groups.
#' }
#' They are ignored (with a warning) for Shapefiles read with
#' \code{read_shp_mode = "ST_ReadSHP"} and for DuckDB database files.
#'
#' @returns A \code{duckspatial_df} object, or a lazy \code{tbl_duckdb_connection}
#' when no geometry column is found (e.g. a non-spatial Parquet or CSV file).
#' 
#' @references 
#' This function is inspired by the dataset opening logic in the 
#' \code{duckdbfs} package (\url{https://github.com/cboettig/duckdbfs}).
#' 
#' @export
ddbs_open_dataset <- function(path, 
                                   # Common
                                   crs = NULL, 
                                   layer = NULL,
                                   geom_col = NULL,
                                   conn = NULL,
                                   
                                   # Parquet Options
                                   parquet_binary_as_string = NULL,
                                   parquet_file_row_number = NULL,
                                   parquet_filename = NULL,
                                   parquet_hive_partitioning = NULL,
                                   parquet_union_by_name = NULL,
                                   parquet_encryption_config = NULL,
                                   
                                   # Dedicated Reader Modes
                                   read_shp_mode = c("ST_ReadSHP", "GDAL"),
                                   read_osm_mode = c("GDAL", "ST_ReadOSM"),
                                   shp_encoding = NULL,
                                   
                                   # Spatial filters (ST_Read and Parquet)
                                   spatial_filter = NULL,
                                   spatial_filter_box = NULL,

                                   # GDAL / ST_Read Options
                                   gdal_keep_wkb = NULL,
                                   gdal_max_batch_size = NULL,
                                   gdal_sibling_files = NULL,
                                   gdal_allowed_drivers = NULL,
                                   gdal_open_options = NULL,

                                   # Deprecated
                                   gdal_spatial_filter = lifecycle::deprecated(),
                                   gdal_spatial_filter_box = lifecycle::deprecated()) {
  
  ddbs_assert_duckdb_crs_support()

  # Capture the call for error reporting
  fn_call <- rlang::current_call()
  spatial_filter <- deprecated_spatial_filter_arg(
    gdal_spatial_filter, spatial_filter, "gdal_spatial_filter", "spatial_filter", fn_call
  )
  spatial_filter_box <- deprecated_spatial_filter_arg(
    gdal_spatial_filter_box, spatial_filter_box, "gdal_spatial_filter_box", "spatial_filter_box", fn_call
  )
  validate_spatial_filters(spatial_filter, spatial_filter_box, fn_call)
  crs_override <- crs
  geom_col_override <- geom_col
  
  # Get or create connection
  if (is.null(conn)) {
    conn <- ddbs_default_conn()
  }
  
  # Ensure spatial extension
  ddbs_install(conn, quiet = TRUE)
  ddbs_load(conn, quiet = TRUE)
  
  # Determine format
  fmt <- get_file_format(path)
  
  # Resolve modes
  read_shp_mode <- match.arg(read_shp_mode)
  read_osm_mode <- match.arg(read_osm_mode)
  
  # Check for dedicated readers dispatch
  is_dedicated_shp <- (fmt == "shp" && read_shp_mode == "ST_ReadSHP")
  is_dedicated_osm <- (fmt == "osm.pbf" || grepl("\\.osm\\.pbf$", path)) && read_osm_mode == "ST_ReadOSM"
  
  # Support opening DuckDB files natively for explicit DuckDB file extensions.
  # Magic bytes are still the source of truth for whether a candidate is valid.
  duckdb_ext <- has_duckdb_file_extension(path)
  duckdb_info <- duckdb_file_info(path)
  if (duckdb_ext) {
    if (!duckdb_info$exists) {
      cli::cli_abort("File {.file {path}} does not exist.")
    }

    if (!isTRUE(duckdb_info$valid) && !isTRUE(duckdb_info$locked)) {
      if (isTRUE(duckdb_info$empty) || tolower(tools::file_ext(path)) %in% c("duckdb", "ddb")) {
        cli::cli_abort(c(
          "File {.file {path}} is not a valid DuckDB database.",
          "x" = "The file is missing the DuckDB magic bytes."
        ))
      }
      # Non-DuckDB .db files are common in the wild. Let GDAL/ST_Read attempt
      # them instead of treating the extension alone as authoritative.
    } else {
      if (!is.null(spatial_filter) || !is.null(spatial_filter_box)) {
        cli::cli_warn("{.arg spatial_filter} and {.arg spatial_filter_box} are ignored for DuckDB database files.")
      }
      if (is.null(layer)) {
        cli::cli_abort(c(
          "You must specify the {.arg layer} (table name) when opening a DuckDB database file.",
          "i" = "Example: {.code ddbs_open_dataset('{path}', layer = 'my_table')}"
        ))
      }

      local_conn <- withCallingHandlers(
        ddbs_create_conn(path),
        duckspatial_storage_mismatch = function(w) {
          invokeRestart("muffleWarning")
        }
      )

      result <- tryCatch({
        name_list <- .ddbs_get_query_name(layer)
        if (!table_exists(local_conn, name_list$table_name, name_list$schema_name)) {
          cli::cli_abort("Table {.val {layer}} is not present in DuckDB database {.file {path}}.")
        }
        as_duckspatial_df(layer, conn = local_conn, crs = crs_override, geom_col = geom_col)
      }, error = function(e) {
        ddbs_stop_conn(local_conn)
        stop(e)
      })

      return(result)
    }
  }
    
  # Helper for temporary table construction
  # As for duckdb v1.5 we cannot work with views as the geometry type is not recognized
  # and we need to alter it (column modification is not allowed in views)
  create_temp_table <- function(name, from) {
      glue::glue("
            CREATE OR REPLACE TEMPORARY VIEW {name} AS 
            SELECT * FROM {from};
        ")
  }
  
  view_name <- .ddbs_temp_view_name()
  
  # -- QUERY CONSTRUCTION --
  
  # Helper to format args for SQL
  fmt_arg <- function(x, quote = TRUE) {
     if (is.null(x)) return("NULL")
     if (is.character(x) && quote) return(paste0("'", x, "'"))
     if (is.logical(x)) return(ifelse(x, "TRUE", "FALSE"))
     if (is.numeric(x)) return(as.character(x))
     return("NULL") 
  }
  
  fmt_list_arg <- function(x) {
     if (is.null(x)) return("NULL")
     if (length(x) == 0) return("[]")
     items <- paste0("'", x, "'", collapse = ", ")
     paste0("[", items, "]")
  }
  
  # Strategy for "unknown" format (auto-detection):
  # 1. Attempt Native Parquet first (efficient, but extension-less parquet fails ST_Read)
  # 2. Fallback to ST_Read (generic GDAL)
  
  # Layers of a GDAL file, read once (see warn_default_layer())
  file_layers <- NULL

  force_parquet <- (fmt == "parquet")
  is_likely_parquet <- force_parquet
  
  if (fmt == "unknown") {
      # Probing: check if it's parquet
      # We check by trying to read the first row with read_parquet
      # We use tryCatch to detect failure (bad magic bytes)
      is_parquet_check <- tryCatch({
          DBI::dbGetQuery(conn, glue::glue("SELECT 1 FROM read_parquet({.ddbs_sql_string(NULL, path)}) LIMIT 1"))
          TRUE
      }, error = function(e) FALSE)
      
      if (is_parquet_check) {
          is_likely_parquet <- TRUE
      }
  }

  if (is_likely_parquet) {
      # WARN on mismatched arguments if user provided GDAL specifics
      if (!is.null(layer) || !is.null(gdal_max_batch_size) ||
          !is.null(gdal_sibling_files) || !is.null(gdal_allowed_drivers) || !is.null(gdal_open_options)) {
          cli::cli_warn("Arguments specific to ST_Read (gdal_*) and 'layer' are ignored for Parquet files.")
      }
      
      if (!is.null(parquet_encryption_config)) {
          cli::cli_abort("{.arg parquet_encryption_config} is not supported yet.")
      }

      # Build read_parquet args
      p_args <- c()
      if (!is.null(parquet_binary_as_string)) p_args <- c(p_args, glue::glue("binary_as_string := {fmt_arg(parquet_binary_as_string)}"))
      if (!is.null(parquet_file_row_number)) p_args <- c(p_args, glue::glue("file_row_number := {fmt_arg(parquet_file_row_number)}"))
      if (!is.null(parquet_filename)) p_args <- c(p_args, glue::glue("filename := {fmt_arg(parquet_filename)}"))
      if (!is.null(parquet_hive_partitioning)) p_args <- c(p_args, glue::glue("hive_partitioning := {fmt_arg(parquet_hive_partitioning)}"))
      if (!is.null(parquet_union_by_name)) p_args <- c(p_args, glue::glue("union_by_name := {fmt_arg(parquet_union_by_name)}"))
      
      p_args_str <- ""
      if (length(p_args) > 0) {
          p_args_str <- paste0(", ", paste(p_args, collapse = ", "))
      }
      
      scan_query <- glue::glue("read_parquet({.ddbs_sql_string(NULL, path)}{p_args_str})")
      
      # Resolve geometry column
      try_cols <- tryCatch({
          DBI::dbGetQuery(conn, glue::glue("DESCRIBE SELECT * FROM {scan_query}"))
      }, error = function(e) NULL)

      # GeoParquet `geo` metadata (only the file footer), kept for the
      # spatial filters below
      geo_meta <- NULL
      if (is.null(geom_col)) {
         # GeoParquet declares its primary geometry column, which need not
         # be the first one
         geo_meta <- get_parquet_geometry_metadata(path, conn)
         primary <- geo_meta$primary_column
         if (!is.null(primary) && !is.null(try_cols) &&
             primary %in% try_cols$column_name) {
             geom_col <- ddbs_describe_geometry_col(try_cols, primary)
         }
         if (is.null(geom_col)) {
             geom_col <- ddbs_describe_geometry_col(try_cols)
         }
      }

      view_from <- scan_query

      # Native GeoArrow encodings (nested lists of coordinates, e.g. from
      # arrow::write_parquet() with geoarrow) are not read as GEOMETRY by
      # DuckDB: rebuild the geometries lazily in SQL
      has_geometry <- !is.null(try_cols) &&
          any(grepl("^GEOMETRY(\\(|$)", try_cols$column_type, ignore.case = TRUE))
      native <- if (has_geometry && is.null(geom_col_override)) {
          NULL
      } else {
          geoarrow_native_info(path, conn, try_cols, geom_col_override)
      }
      if (!is.null(native)) {
          if (is.null(native$encoding)) {
              cli::cli_abort(c(
                  "Cannot tell the geometry type of the native GeoArrow column {.val {native$col}}.",
                  "x" = "The file has no GeoParquet or GeoArrow metadata, and its nesting is ambiguous (e.g. polygon or multilinestring).",
                  "i" = "Rewrite the geometry column as WKB GeoParquet, for example with {.code duckspatial::ddbs_write_dataset(data, path)}."
              ), call = fn_call)
          }
          geom_expr <- geoarrow_native_to_sql(native, conn)
          q_native <- DBI::dbQuoteIdentifier(conn, native$col)
          view_from <- glue::glue(
              "(SELECT * REPLACE ({geom_expr} AS {q_native}) FROM {scan_query})"
          )
          geom_col <- native$col
      } else if (!is.null(geom_col) && !is.null(try_cols)) {
          # Nested coordinates that are not a known GeoArrow layout
          col_type <- try_cols$column_type[try_cols$column_name == geom_col]
          if (length(col_type) > 0 && grepl("^STRUCT|\\]$", toupper(col_type[1]))) {
              cli::cli_abort(c(
                  "The geometry column {.val {geom_col}} uses a nested encoding ({.val {col_type[1]}}) that cannot be converted to DuckDB geometries.",
                  "i" = "Rewrite the geometry column as WKB GeoParquet, for example with {.code duckspatial::ddbs_write_dataset(data, path)}."
              ), call = fn_call)
          }
      }

      # Spatial filters go directly on the scan, so DuckDB can skip the row
      # groups outside them (a filter on top of a view cannot, for
      # ST_Intersects() in DuckDB 2.0.1)
      if (!is.null(spatial_filter) || !is.null(spatial_filter_box)) {
          geom_type <- if (!is.null(native) || is.null(try_cols)) {
              "GEOMETRY"
          } else {
              try_cols$column_type[try_cols$column_name == geom_col][1]
          }
          # A bounding-box column declared by GeoParquet 1.1 (`covering`, as
          # in Overture) has min/max statistics, so comparing it lets DuckDB
          # skip row groups of files without native geometry statistics.
          # Not with union_by_name: files without the column would give NULL
          # bounds and lose their rows
          covering <- NULL
          if (!isTRUE(parquet_union_by_name)) {
              geo_meta <- geo_meta %||% get_parquet_geometry_metadata(path, conn)
              covering <- parquet_covering_bbox(geo_meta, geom_col, try_cols$column_name)
          }
          spatial_where <- spatial_filter_sql(
              conn = conn,
              geom_col = geom_col,
              filter = spatial_filter,
              box = spatial_filter_box,
              keep_wkb = grepl("BLOB", geom_type %||% "", ignore.case = TRUE),
              call = fn_call,
              covering = covering
          )
          view_from <- glue::glue("(SELECT * FROM {view_from} WHERE {spatial_where})")
      }

  } else if (is_dedicated_shp) {      
      geom_col <- "geom" # Standard for ST_ReadSHP
      if (!is.null(spatial_filter) || !is.null(spatial_filter_box)) {
          cli::cli_warn(c(
              "{.arg spatial_filter} and {.arg spatial_filter_box} are ignored when {.code read_shp_mode = \"ST_ReadSHP\"}.",
              "i" = "Use {.code read_shp_mode = \"GDAL\"} to filter the Shapefile spatially."
          ))
      }
      # Dedicated ST_ReadSHP path
      if (!is.null(shp_encoding)) {
        view_from <- glue::glue("ST_ReadSHP({.ddbs_sql_string(NULL, path)}, encoding := {.ddbs_sql_string(NULL, shp_encoding)})")
      } else {
        view_from <- glue::glue("ST_ReadSHP({.ddbs_sql_string(NULL, path)})")
      }

  } else if (is_dedicated_osm) {
       # Dedicated ST_ReadOSM path
        geom_col <- NA_character_ # Signal no geometry
        view_from <- glue::glue("ST_ReadOSM({.ddbs_sql_string(NULL, path)})")

  } else {
      # Standard ST_Read (GDAL)
      # WARN on mismatched arguments
      if (!is.null(parquet_binary_as_string) || !is.null(parquet_file_row_number) || 
          !is.null(parquet_filename) || !is.null(parquet_hive_partitioning) || 
          !is.null(parquet_union_by_name) || !is.null(parquet_encryption_config)) {
          cli::cli_warn("Arguments specific to Parquet (parquet_*) are ignored for this format.")
      }
      
      if (!is.null(shp_encoding)) {
          cli::cli_warn("Argument `shp_encoding` is ignored when `read_shp_mode` is not 'ST_ReadSHP'.")
      }

      # ST_Read ARGS
      # Spatial filters are no longer ST_Read() parameters (removed in DuckDB
      # spatial for v2.0): they are applied below as a WHERE clause, which
      # DuckDB pushes down to GDAL (duckdb/duckdb-spatial#802).
      args_list <- c()
      if (!is.null(gdal_keep_wkb)) args_list <- c(args_list, glue::glue("keep_wkb := {fmt_arg(gdal_keep_wkb)}"))
      if (!is.null(gdal_max_batch_size)) args_list <- c(args_list, glue::glue("max_batch_size := {fmt_arg(gdal_max_batch_size)}"))
      if (!is.null(layer)) args_list <- c(args_list, glue::glue("layer := {fmt_arg(layer)}"))
      if (!is.null(gdal_sibling_files)) args_list <- c(args_list, glue::glue("sibling_files := {fmt_list_arg(gdal_sibling_files)}"))
      
      if (!is.null(gdal_allowed_drivers)) args_list <- c(args_list, glue::glue("allowed_drivers := {fmt_list_arg(gdal_allowed_drivers)}"))
      if (!is.null(gdal_open_options)) args_list <- c(args_list, glue::glue("open_options := {fmt_list_arg(gdal_open_options)}"))
      
      args_str <- ""
      if (length(args_list) > 0) {
          args_str <- paste0(", ", paste(args_list, collapse = ", "))
      }
      
      query_str <- glue::glue("ST_Read({.ddbs_sql_string(NULL, path)}{args_str})")

      # Tell the user which layer is opened when the file has several. The
      # layers are kept to read the CRS later without opening the file again
      file_layers <- if (is.null(layer)) warn_default_layer(conn, path)

      # Each query on ST_Read() opens the file again (GeoJSON is parsed in
      # full), so the columns are only probed here when a spatial filter needs
      # the geometry column before the view exists. Otherwise it is resolved
      # from the view below
      needs_geom_col <- !is.null(spatial_filter) || !is.null(spatial_filter_box)
      if (is.null(geom_col) && needs_geom_col) {
         try_cols <- tryCatch({
             DBI::dbGetQuery(conn, glue::glue("DESCRIBE SELECT * FROM {query_str}"))
         }, error = function(e) {
             # Catch ST_Read errors gracefully and provide user-friendly message
             msg <- e$message
             
             # Check if it's a format recognition error
             if (grepl("not recognized as a supported file format", msg, ignore.case = TRUE) || 
                 grepl("No extension found", msg, ignore.case = TRUE) ||
                 grepl("Could not open", msg, ignore.case = TRUE)) {
                 
                 # Extract the GDAL error message if present
                 gdal_match <- regexpr("GDAL Error \\([0-9]+\\): .*", msg)
                 gdal_msg <- if (gdal_match > 0) {
                     regmatches(msg, gdal_match)
                 } else {
                     "File format not recognized"
                 }
                 
                 # Clean, user-friendly error with technical details preserved
                 cli::cli_abort(c(
                     "Unable to open file {.path {basename(path)}}",
                     "x" = "The file format could not be detected or is not supported.",
                     "i" = "Supported formats include: Parquet, GeoJSON, GeoPackage, Shapefile, FlatGeoBuf, and other GDAL formats.",
                     "i" = "GDAL error: {gdal_msg}"
                 ), call = fn_call)
             }
             
             # For other errors, just return NULL to continue
             NULL
         })
         
         if (!is.null(try_cols)) {
             geom_col <- ddbs_describe_geometry_col(try_cols)
         }
      }

      view_from <- query_str

      spatial_where <- spatial_filter_sql(
          conn = conn,
          geom_col = geom_col,
          filter = spatial_filter,
          box = spatial_filter_box,
          keep_wkb = isTRUE(gdal_keep_wkb),
          call = fn_call
      )
      if (!is.null(spatial_where)) {
          view_from <- glue::glue("(SELECT * FROM {query_str} WHERE {spatial_where})")
      }

  }

  view_query <- create_temp_table(name = view_name, from = view_from)

  # -- EXECUTE VIEW CREATION --
  tryCatch({
    # We use dbExecute here to ensure the view is created successfully.
    # This is where most file-opening and format errors will surface.
    DBI::dbExecute(conn, view_query)
  }, error = function(e) {
    msg <- e$message
    
    # 1. Format recognition error (DuckDB or GDAL)
    if (grepl("not recognized as a supported file format|No extension found|Could not open", msg, ignore.case = TRUE)) {
        # Extract the GDAL error message if present
        gdal_match <- regexpr("GDAL Error \\([0-9]+\\): .*", msg)
        gdal_msg <- if (gdal_match > 0) regmatches(msg, gdal_match) else "File format not recognized"
        
        cli::cli_abort(c(
            "Unable to open file {.path {basename(path)}}",
            "x" = "The file format could not be detected or is not supported.",
            "i" = "Supported formats include: Parquet, GeoJSON, GeoPackage, Shapefile, FlatGeoBuf, and other GDAL formats.",
            "i" = "GDAL error: {gdal_msg}"
        ), call = fn_call)
    }
    
    # 2. File not found error (IO Error)
    if (grepl("Cannot open file|No such file|IO Error.*No such file", msg, ignore.case = TRUE)) {
        cli::cli_abort(c(
            "Unable to open file {.path {basename(path)}}",
            "x" = "The file does not exist or cannot be accessed.",
            "i" = "Please check if the file path is correct and the file is not moved or deleted."
        ), call = fn_call)
    }
    
    # 3. Generic error fallback
    cli::cli_abort(c(
        "Failed to open dataset at {.path {path}}",
        "x" = msg
    ), call = fn_call)
  })
    
    # Columns of the view from the catalog: unlike DESCRIBE, this does not
    # open the file again
    view_cols <- view_columns(conn, view_name)

    # Lazy table reference. I() and `vars` skip the queries that duckdb and
    # dbplyr would otherwise run on the view to check it and get its columns
    duck_tbl <- dplyr::tbl(conn, I(view_name), vars = view_cols$column_name)

    # Resolve geometry column: uses user-supplied name if valid, 
    # otherwise falls back to auto-detection heuristic.
    geom_col <- ddbs_describe_geometry_col(view_cols, geom_col)

    # Return already if there's no geometry
    if (is.null(geom_col)) return(duck_tbl)

    crs <- ddbs_open_dataset_crs(
      crs = crs_override,
      conn = conn,
      view_name = view_name,
      geom_col = geom_col,
      path = path,
      fmt = if (is_likely_parquet) "parquet" else fmt,
      geom_type = view_cols$column_type[view_cols$column_name == geom_col][1],
      layers = file_layers,
      layer = layer
    )

    # Record the resolved CRS on the geometry column itself (e.g. ST_ReadSHP
    # returns a bare GEOMETRY even when a .prj exists, and a `crs` override
    # must replace the file's CRS), so that SQL-level consumers such as
    # GeoParquet export see the same CRS as the R attribute
    crs_wrapped <- ddbs_set_view_geometry_crs(
      conn = conn,
      view_name = view_name,
      view_from = view_from,
      view_cols = view_cols,
      geom_col = geom_col,
      crs = crs
    )

    # Return duckspatial if there's geometry col
    result <- new_duckspatial_df(
      duck_tbl,
      crs = crs,
      geom_col = geom_col,
      source_table = view_name,
      source_conn = conn
    )

    # A plain Parquet scan with a GEOMETRY column: ddbs_filter() puts its
    # filter directly on the scan, as DuckDB only checks it against the
    # row-group statistics there (see parquet_scan_filter_sql())
    geom_type <- view_cols$column_type[view_cols$column_name == geom_col][1]
    if (is_likely_parquet && identical(as.character(view_from), as.character(scan_query)) &&
        grepl("^GEOMETRY(\\(|$)", geom_type, ignore.case = TRUE)) {
      attr(result, "parquet_scan") <- list(scan = scan_query, crs_wrapped = isTRUE(crs_wrapped))
    }

    return(result)
}

#' Resolve a deprecated spatial filter argument of ddbs_open_dataset()
#'
#' @param old,new Values of the deprecated and the new argument.
#' @param old_name,new_name Their names.
#' @param call Call used in error messages.
#' @return The value to use.
#' @noRd
deprecated_spatial_filter_arg <- function(old, new, old_name, new_name, call) {
  if (!lifecycle::is_present(old)) return(new)
  lifecycle::deprecate_warn(
    "1.5.0",
    paste0("ddbs_open_dataset(", old_name, ")"),
    paste0("ddbs_open_dataset(", new_name, ")"),
    details = "It now also works for Parquet files."
  )
  if (!is.null(new)) {
    cli::cli_abort("Use {.arg {new_name}} only, not together with {.arg {old_name}}.", call = call)
  }
  old
}

#' Validate the spatial filters of ddbs_open_dataset()
#'
#' @param filter `spatial_filter`: a WKB raw vector or a hex string.
#' @param box `spatial_filter_box`: `c(xmin, ymin, xmax, ymax)`.
#' @param call Call used in error messages.
#' @noRd
validate_spatial_filters <- function(filter, box, call) {
  if (!is.null(filter)) {
    valid_raw <- is.raw(filter) && length(filter) > 0
    valid_hex <- is.character(filter) && length(filter) == 1 && !is.na(filter) &&
      nchar(filter) > 0 && nchar(filter) %% 2 == 0 && grepl("^[0-9A-Fa-f]+$", filter)
    if (!valid_raw && !valid_hex) {
      cli::cli_abort(c(
        "{.arg spatial_filter} must be a WKB geometry, as a raw vector or a single hex string.",
        "i" = "For example: {.code duckspatial::ddbs_as_wkb(x)[[1]]}."
      ), call = call)
    }
  }

  if (!is.null(box)) {
    if (!is.numeric(box) || length(box) != 4 || any(!is.finite(box))) {
      cli::cli_abort(
        "{.arg spatial_filter_box} must be a numeric vector {.code c(xmin, ymin, xmax, ymax)} with 4 finite values.",
        call = call
      )
    }
    if (box[1] > box[3] || box[2] > box[4]) {
      cli::cli_abort(c(
        "{.arg spatial_filter_box} must be ordered as {.code c(xmin, ymin, xmax, ymax)}.",
        "x" = "Got xmin = {box[1]}, ymin = {box[2]}, xmax = {box[3]}, ymax = {box[4]}."
      ), call = call)
    }
  }

  invisible(TRUE)
}

#' Build the WHERE clause for the spatial filters of ddbs_open_dataset()
#'
#' The box keeps rows whose bounding box intersects it (`&&`), the geometry
#' filter keeps rows that intersect it (`ST_Intersects`). DuckDB pushes both
#' down to GDAL when reading with `ST_Read()`, and checks them against the
#' row-group statistics of native-geometry Parquet files.
#'
#' @param geom_col Name of the geometry column of the scan.
#' @param keep_wkb Whether the geometry column is WKB (`gdal_keep_wkb = TRUE`,
#'   or a plain BLOB column in Parquet).
#' @param covering Bounding-box columns of a GeoParquet 1.1 file, from
#'   `parquet_covering_bbox()`, or `NULL`. When given, each filter is preceded
#'   by a comparison of these columns with its extent, which DuckDB checks
#'   against their row-group statistics. The exact filter is kept after it.
#' @return SQL condition (character), or `NULL` when no filter is set.
#' @noRd
spatial_filter_sql <- function(conn, geom_col, filter, box, keep_wkb, call,
                               covering = NULL) {
  if (is.null(filter) && is.null(box)) return(NULL)

  if (is.null(geom_col) || is.na(geom_col)) {
    cli::cli_abort(
      "{.arg spatial_filter} and {.arg spatial_filter_box} need a geometry column, but none was found.",
      call = call
    )
  }

  g <- as.character(DBI::dbQuoteIdentifier(conn, geom_col))
  g <- if (keep_wkb) glue::glue("ST_GeomFromWKB({g})") else glue::glue("{g}::GEOMETRY")

  # Comparison of the covering columns with a c(xmin, ymin, xmax, ymax) extent
  covering_cond <- function(ext) {
    if (is.null(covering) || length(ext) != 4 || !all(is.finite(ext))) return(NULL)
    col <- vapply(covering, function(p) {
      paste(DBI::dbQuoteIdentifier(conn, p), collapse = ".")
    }, character(1))
    xy <- sprintf("%.17g", ext)
    glue::glue(
      "{col['xmin']} <= {xy[3]} AND {col['xmax']} >= {xy[1]} AND ",
      "{col['ymin']} <= {xy[4]} AND {col['ymax']} >= {xy[2]}"
    )
  }

  conds <- character()
  if (!is.null(box)) {
    xy <- sprintf("%.17g", box)
    conds <- c(conds, covering_cond(box))
    conds <- c(conds, glue::glue("{g} && ST_MakeEnvelope({xy[1]}, {xy[2]}, {xy[3]}, {xy[4]})"))
  }
  if (!is.null(filter)) {
    hex <- if (is.raw(filter)) paste0(as.character(filter), collapse = "") else filter
    wkb <- glue::glue("ST_GeomFromWKB(from_hex('{hex}'))")
    if (!is.null(covering)) {
      ext <- tryCatch(
        unlist(DBI::dbGetQuery(conn, glue::glue(
          "SELECT ST_XMin(g), ST_YMin(g), ST_XMax(g), ST_YMax(g) FROM (SELECT {wkb} AS g)"
        ))[1, ]),
        error = function(e) NULL
      )
      conds <- c(conds, covering_cond(ext))
    }
    conds <- c(conds, glue::glue("ST_Intersects({g}, {wkb})"))
  }
  paste(conds, collapse = " AND ")
}

#' Bounding-box columns declared by GeoParquet 1.1 metadata
#'
#' GeoParquet 1.1 can declare, for a geometry column, a struct column with the
#' bounding box of each row (`covering.bbox`). Each bound is a path, e.g.
#' `["bbox", "xmin"]`.
#'
#' @param meta Parsed `geo` metadata, from `get_parquet_geometry_metadata()`.
#' @param geom_col Geometry column.
#' @param cols Column names of the scan.
#' @return A named list (`xmin`, `ymin`, `xmax`, `ymax`) of character paths, or
#'   `NULL` when the column declares none or the declared column is missing.
#' @noRd
parquet_covering_bbox <- function(meta, geom_col, cols) {
  if (is.null(geom_col) || is.na(geom_col)) return(NULL)
  bbox <- meta$columns[[geom_col]]$covering$bbox
  keys <- c("xmin", "ymin", "xmax", "ymax")
  if (!is.list(bbox) || !all(keys %in% names(bbox))) return(NULL)
  paths <- lapply(bbox[keys], function(p) as.character(unlist(p)))
  valid <- vapply(paths, function(p) length(p) >= 1 && !anyNA(p) && all(nzchar(p)), logical(1))
  if (!all(valid) || !all(vapply(paths, `[`, character(1), 1) %in% cols)) return(NULL)
  paths
}

#' Columns of a temporary view, from the catalog
#'
#' Same columns as `DESCRIBE` (`column_name`, `column_type`), but read from
#' `duckdb_columns()`, which does not bind the view again. For a view on a
#' file, `DESCRIBE` opens the file (GDAL parses a whole GeoJSON).
#'
#' @return A data frame, or `NULL` if the view is not found.
#' @keywords internal
#' @noRd
view_columns <- function(conn, view_name) {
  cols <- tryCatch(
    DBI::dbGetQuery(conn, glue::glue(
      "SELECT column_name, data_type AS column_type FROM duckdb_columns() ",
      "WHERE database_name = 'temp' AND table_name = {.ddbs_sql_string(conn, view_name)} ",
      "ORDER BY column_index"
    )),
    error = function(e) NULL
  )
  if (is.null(cols) || nrow(cols) == 0) {
    return(NULL)
  }
  cols
}


#' Detect a geometry column from DuckDB DESCRIBE output
#'
#' @keywords internal
#' @noRd
ddbs_describe_geometry_col <- function(desc, geom_col = NULL) {
  if (is.null(desc) || nrow(desc) == 0) {
    return(NULL)
  }
  
  col_type <- if ("column_type" %in% names(desc)) desc$column_type else desc$data_type
  
  is_geometry_type <- grepl("^GEOMETRY(\\(|$)", col_type, ignore.case = TRUE)
  is_wkb_type <- grepl("WKB_BLOB", col_type, ignore.case = TRUE)
  is_blob_type <- grepl("^BLOB$", col_type, ignore.case = TRUE)
  is_struct_type <- grepl("^STRUCT", col_type, ignore.case = TRUE)
  is_spatial_type <- is_geometry_type | is_wkb_type | is_blob_type | is_struct_type

  # 1. If user supplied a geom_col, validate it
  if (!is.null(geom_col) && !is.na(geom_col)) {
    match_idx <- which(desc$column_name == geom_col)
    if (length(match_idx) > 0 && is_spatial_type[match_idx[1]]) {
      return(geom_col)
    }
  }

  # 2. Auto-detection heuristics
  
  # 2.1. First priority: Native GEOMETRY types
  geom_cols <- desc$column_name[is_geometry_type]
  if (length(geom_cols) > 0) {
    return(geom_cols[1])
  }

  # 2.2. Second priority: Spatial column names with compatible types (WKB/BLOB/STRUCT)
  known <- c("geom", "geometry", "wkb_geometry")
  found <- desc$column_name[desc$column_name %in% known & is_spatial_type]
  if (length(found) > 0) {
    return(found[1])
  }

  # 2.3. Third priority: Known spatial formats fallback (WKB_BLOB)
  # Do not treat arbitrary BLOB columns as geometry unless they were 
  # explicitly selected by name above or exposed as native GEOMETRY.
  wkb_cols <- desc$column_name[is_wkb_type]
  if (length(wkb_cols) > 0) {
    return(wkb_cols[1])
  }

  NULL
}

#' Set a CRS on the GEOMETRY column of an opened dataset view
#'
#' Recreates `view_name` with `ST_SetCRS()` applied to `geom_col` when the
#' column's native CRS differs from `crs`. Non-GEOMETRY columns (WKB/BLOB) and
#' CRS values DuckDB cannot represent are left untouched.
#'
#' @return Invisibly, `TRUE` if the view was recreated.
#' @keywords internal
#' @noRd
ddbs_set_view_geometry_crs <- function(conn, view_name, view_from, view_cols,
                                       geom_col, crs) {
  if (is.null(crs) || is.na(crs) || is.null(view_cols)) {
    return(invisible(FALSE))
  }

  col_type <- view_cols$column_type[view_cols$column_name == geom_col]
  if (length(col_type) == 0 || !grepl("^GEOMETRY(\\(|$)", col_type[1], ignore.case = TRUE)) {
    return(invisible(FALSE))
  }

  lit <- crs_to_duckdb_literal(crs)
  if (identical(lit$kind, "none")) {
    return(invisible(FALSE))
  }

  target_type <- duckdb_geometry_type(conn, crs)
  if (identical(toupper(col_type[1]), toupper(target_type))) {
    return(invisible(FALSE))
  }

  q_geom <- DBI::dbQuoteIdentifier(conn, geom_col)
  q_crs <- .ddbs_sql_string(conn, lit$literal)
  query <- glue::glue("
    CREATE OR REPLACE TEMPORARY VIEW {view_name} AS
    SELECT * REPLACE (ST_SetCRS({q_geom}, {q_crs}) AS {q_geom})
    FROM {view_from};
  ")

  ok <- tryCatch({
    DBI::dbExecute(conn, query)
    TRUE
  }, error = function(e) FALSE)

  invisible(ok)
}

#' Resolve CRS for an opened DuckDB-backed dataset
#'
#' @keywords internal
#' @noRd
ddbs_open_dataset_crs <- function(crs, conn, view_name, geom_col, path, fmt,
                                  geom_type = NULL, layers = NULL, layer = NULL) {
  if (!is.null(crs)) {
    return(if (inherits(crs, "crs")) crs else sf::st_crs(crs))
  }

  # A declared GEOMETRY('<crs>') type holds the CRS: no need to query the view
  if (!is.null(geom_type) && !is.na(geom_type)) {
    declared <- ddbs_crs_from_geometry_type(geom_type)
    if (!is.na(declared)) {
      return(declared)
    }
  }

  crs_from_duckdb <- tryCatch(
    read_native_crs(conn, view_name, geom_col),
    error = function(e) NULL
  )

  if (!is.null(crs_from_duckdb) && !is.na(crs_from_duckdb)) {
    return(crs_from_duckdb)
  }

  if (!identical(fmt, "parquet")) {
    crs_from_gdal_meta <- withCallingHandlers(
      tryCatch(
        get_file_crs(path, conn, layers = layers, layer = layer),
        error = function(e) NULL
      ),
      warning = function(w) {
        if (grepl("Cannot open|No such file|not recognized|missing value where", w$message, ignore.case = TRUE)) {
          invokeRestart("muffleWarning")
        }
      }
    )

    if (!is.null(crs_from_gdal_meta) && !is.na(crs_from_gdal_meta)) {
      return(crs_from_gdal_meta)
    }
  }

  if (identical(fmt, "parquet")) {
    crs_from_geoparquet <- tryCatch(
      get_parquet_crs(path, conn, geom_col),
      error = function(e) NULL
    )

    if (!is.null(crs_from_geoparquet) && !is.na(crs_from_geoparquet)) {
      return(crs_from_geoparquet)
    }

    # An explicit `crs: null` in GeoParquet means the CRS is unknown: no warning
    col_meta <- get_parquet_geometry_metadata(path, conn)$columns[[geom_col]]
    if (!is.null(col_meta) && "crs" %in% names(col_meta) && is.null(col_meta$crs)) {
      return(sf::st_crs(NA))
    }
  }

  warning("CRS could not be auto-detected; returning NA CRS.", call. = FALSE)
  sf::st_crs(NA)
}


#' Warn when a multi-layer file is opened without choosing a layer
#'
#' `ST_Read()` opens the first layer when `layer` is not given. This warns
#' with the layer that is opened and the available ones. Errors while reading
#' the metadata are ignored (`ST_Read()` reports them later).
#'
#' @param conn DuckDB connection with the spatial extension loaded.
#' @param path Path to the file.
#' @return Invisibly, the layers from `read_file_layers()`, or `NULL` if they
#'   cannot be read.
#' @noRd
warn_default_layer <- function(conn, path) {
  file_layers <- tryCatch(read_file_layers(path, conn), error = function(e) NULL)
  layers <- file_layers$name

  if (length(layers) > 1) {
    cli::cli_warn(c(
      "{.path {basename(path)}} has {length(layers)} layers; opening the first one, {.val {layers[1]}}.",
      "i" = "Available layers: {.val {layers}}.",
      "i" = "Use the {.arg layer} argument to choose another one."
    ), call = rlang::caller_env())
  }

  invisible(file_layers)
}


#' Native GeoArrow encodings that can be converted to GEOMETRY
#' @noRd
geoarrow_native_encodings <- c(
  "point", "linestring", "polygon",
  "multipoint", "multilinestring", "multipolygon"
)

#' Parse the DuckDB type of a native GeoArrow column
#'
#' Native GeoArrow coordinates are read by DuckDB as `STRUCT(x, y[, z][, m])`
#' (separated) or `DOUBLE[]` (interleaved), nested in lists.
#'
#' @param col_type DuckDB column type, e.g. `STRUCT(x DOUBLE, y DOUBLE)[][]`.
#' @return `NULL` if the type is not a native GeoArrow layout, otherwise a list
#'   with `depth` (list levels above a coordinate), `interleaved` and `dims`
#'   (`"xy"`, `"xyz"`, `"xym"`, `"xyzm"`, or `NA` when it can't be read from
#'   the type).
#' @noRd
geoarrow_parse_duckdb_type <- function(col_type) {
  col_type <- toupper(trimws(col_type))

  struct_re <- "^STRUCT\\(([^()]*)\\)((\\[\\])*)$"
  if (grepl(struct_re, col_type)) {
    fields <- sub(struct_re, "\\1", col_type)
    lists <- sub(struct_re, "\\2", col_type)
    names <- tolower(trimws(sub("\\s+.*$", "", trimws(strsplit(fields, ",")[[1]]))))
    names <- gsub('"', "", names, fixed = TRUE)
    dims <- paste(names, collapse = "")
    if (!dims %in% c("xy", "xyz", "xym", "xyzm")) {
      return(NULL)
    }
    return(list(depth = nchar(lists) / 2, interleaved = FALSE, dims = dims))
  }

  # Interleaved: the innermost list holds the coordinate values
  inter_re <- "^(DOUBLE|FLOAT)\\[(\\d*)\\]((\\[\\])*)$"
  if (grepl(inter_re, col_type)) {
    n <- suppressWarnings(as.integer(sub(inter_re, "\\2", col_type)))
    lists <- sub(inter_re, "\\3", col_type)
    dims <- switch(as.character(n), "2" = "xy", "4" = "xyzm", NA_character_)
    return(list(depth = nchar(lists) / 2, interleaved = TRUE, dims = dims))
  }

  NULL
}

#' Read GeoArrow column info from the Arrow schema of a Parquet file
#'
#' Files written by `arrow::write_parquet()` with geoarrow store the geometry
#' type and CRS only as an Arrow extension type, not as GeoParquet metadata.
#'
#' @return A named list (one element per GeoArrow column) of lists with
#'   `encoding`, `crs` (PROJJSON string or `NULL`) and `dims`.
#' @noRd
geoarrow_arrow_schema_info <- function(path) {
  # geoarrow registers its extension types, which keep the coordinate
  # dimensions ("xy", "xyz", ...) of interleaved encodings
  requireNamespace("geoarrow", quietly = TRUE)
  schema <- tryCatch(arrow::open_dataset(path)$schema, error = function(e) NULL)
  if (is.null(schema)) {
    return(list())
  }

  out <- list()
  for (name in names(schema)) {
    fld <- schema$GetFieldByName(name)
    ty <- fld$type
    if (inherits(ty, "ExtensionType")) {
      ext_name <- tryCatch(ty$extension_name(), error = function(e) NULL)
      ext_meta <- tryCatch(ty$extension_metadata_utf8(), error = function(e) NULL)
      storage <- tryCatch(ty$storage_type()$ToString(), error = function(e) "")
    } else {
      meta <- fld$metadata
      ext_name <- meta[["ARROW:extension:name"]]
      ext_meta <- meta[["ARROW:extension:metadata"]]
      storage <- tryCatch(ty$ToString(), error = function(e) "")
    }

    if (is.null(ext_name) || !grepl("^geoarrow\\.", ext_name)) next
    encoding <- sub("^geoarrow\\.", "", ext_name)
    if (!encoding %in% geoarrow_native_encodings) next

    crs <- NULL
    if (!is.null(ext_meta) && nzchar(ext_meta)) {
      parsed <- tryCatch(
        jsonlite::fromJSON(ext_meta, simplifyVector = FALSE),
        error = function(e) NULL
      )
      if (!is.null(parsed$crs)) {
        crs <- if (is.character(parsed$crs)) {
          parsed$crs
        } else {
          as.character(jsonlite::toJSON(parsed$crs, auto_unbox = TRUE, digits = NA))
        }
      }
    }

    # Interleaved coordinates name their values field "xy", "xyz", ...
    dims <- regmatches(storage, regexpr("fixed_size_list<xy[zm]*:", storage))
    dims <- if (length(dims) == 1) sub("fixed_size_list<(xy[zm]*):", "\\1", dims) else NA_character_

    out[[name]] <- list(encoding = encoding, crs = crs, dims = dims)
  }
  out
}

#' Read native GeoArrow columns from the GeoParquet `geo` metadata
#'
#' GeoParquet 1.1 (e.g. GeoPandas with `geometry_encoding = "geoarrow"`)
#' records native encodings in the `encoding` field of each column.
#' @noRd
geoarrow_geo_metadata_info <- function(path, conn) {
  meta <- tryCatch({
    res <- DBI::dbGetQuery(conn, glue::glue("
      SELECT value FROM parquet_kv_metadata({.ddbs_sql_string(conn, path)})
      WHERE decode(key) = 'geo' LIMIT 1
    "))
    if (nrow(res) == 0) NULL else jsonlite::fromJSON(rawToChar(res$value[[1]]), simplifyVector = FALSE)
  }, error = function(e) NULL)

  out <- list()
  for (name in names(meta$columns)) {
    col <- meta$columns[[name]]
    encoding <- tolower(col$encoding %||% "")
    if (!encoding %in% geoarrow_native_encodings) next
    crs <- col$crs
    if (is.list(crs)) {
      crs <- as.character(jsonlite::toJSON(crs, auto_unbox = TRUE, digits = NA))
    }
    out[[name]] <- list(encoding = encoding, crs = crs, dims = NA_character_)
  }
  out
}

#' Find a native GeoArrow geometry column in a Parquet scan
#'
#' @param path Path passed to `read_parquet()`.
#' @param conn DuckDB connection.
#' @param cols DESCRIBE output of the scan.
#' @param geom_col User-supplied geometry column, or `NULL`.
#' @return `NULL` when no native GeoArrow column is found, otherwise a list
#'   with `col`, `encoding`, `crs` (PROJJSON/authority string or `NULL`),
#'   `interleaved` and `dims`.
#' @noRd
geoarrow_native_info <- function(path, conn, cols, geom_col = NULL) {
  if (is.null(cols) || nrow(cols) == 0) {
    return(NULL)
  }

  parsed <- lapply(cols$column_type, geoarrow_parse_duckdb_type)
  names(parsed) <- cols$column_name
  candidates <- names(parsed)[!vapply(parsed, is.null, logical(1))]
  if (length(candidates) == 0) {
    return(NULL)
  }
  if (!is.null(geom_col) && !is.na(geom_col)) {
    if (!geom_col %in% candidates) {
      return(NULL)
    }
    candidates <- geom_col
  }

  # Metadata, from the first file when `path` is a glob
  first_file <- path
  if (grepl("[*?\\[]", path)) {
    first_file <- tryCatch(
      DBI::dbGetQuery(conn, glue::glue(
        "SELECT file FROM glob({.ddbs_sql_string(conn, path)}) ORDER BY file LIMIT 1"
      ))$file[1],
      error = function(e) NA_character_
    )
  }
  meta <- list()
  if (!is.na(first_file)) {
    meta <- geoarrow_geo_metadata_info(first_file, conn)
    arrow_meta <- geoarrow_arrow_schema_info(first_file)
    for (name in names(arrow_meta)) {
      if (is.null(meta[[name]])) {
        meta[[name]] <- arrow_meta[[name]]
      } else {
        if (is.null(meta[[name]]$crs)) meta[[name]]$crs <- arrow_meta[[name]]$crs
        meta[[name]]$dims <- arrow_meta[[name]]$dims
      }
    }
  }

  # Prefer a column described by metadata, then the usual geometry names
  known <- c("geom", "geometry", "wkb_geometry")
  with_meta <- intersect(candidates, names(meta))
  col <- if (length(with_meta) > 0) {
    with_meta[1]
  } else if (any(candidates %in% known)) {
    candidates[candidates %in% known][1]
  } else if (!is.null(geom_col)) {
    geom_col
  } else {
    return(NULL)
  }

  layout <- parsed[[col]]
  info <- meta[[col]]
  dims <- if (!is.null(info) && !is.na(info$dims)) info$dims else layout$dims

  encoding <- info$encoding
  if (is.null(encoding)) {
    # Without metadata only some nesting depths are unambiguous
    encoding <- switch(as.character(layout$depth),
      "0" = "point",
      "3" = "multipolygon",
      NULL
    )
  }

  list(
    col = col,
    encoding = encoding,
    crs = info$crs,
    interleaved = layout$interleaved,
    dims = dims,
    depth = layout$depth
  )
}

#' Build the SQL that converts a native GeoArrow column to GEOMETRY
#'
#' @param info Output of `geoarrow_native_info()`.
#' @param conn DuckDB connection, used for quoting.
#' @return SQL expression (character).
#' @noRd
geoarrow_native_to_sql <- function(info, conn) {
  expected_depth <- c(
    point = 0, linestring = 1, polygon = 2,
    multipoint = 1, multilinestring = 2, multipolygon = 3
  )[[info$encoding]]
  if (!identical(as.numeric(info$depth), as.numeric(expected_depth))) {
    cli::cli_abort(
      "The GeoArrow column {.val {info$col}} is declared as {.val {info$encoding}} but its nesting does not match."
    )
  }

  dims <- info$dims
  if (is.na(dims)) {
    dims <- "xy"
  }
  if (grepl("m", dims)) {
    cli::cli_abort(c(
      "The geometry column {.val {info$col}} has M coordinates, which cannot be converted to DuckDB geometries yet.",
      "i" = "Drop the M values, or rewrite the column as WKB GeoParquet."
    ))
  }

  coord <- function(v) {
    if (info$interleaved) {
      xyz <- paste0(v, "[", 1:3, "]")
    } else {
      xyz <- paste0(v, ".", c("x", "y", "z"))
    }
    if (dims == "xyz") {
      glue::glue("ST_Point3D({xyz[1]}, {xyz[2]}, {xyz[3]})::GEOMETRY")
    } else {
      glue::glue("ST_Point({xyz[1]}, {xyz[2]})")
    }
  }
  empty_or <- function(v, type, expr) {
    glue::glue("CASE WHEN len({v}) = 0 THEN '{type} EMPTY'::GEOMETRY ELSE {expr} END")
  }
  line <- function(v, lvl) {
    p <- paste0("c", lvl)
    empty_or(v, "LINESTRING", glue::glue(
      "ST_MakeLine(list_transform({v}, lambda {p}: {coord(p)}))"
    ))
  }
  polygon <- function(v, lvl) {
    r <- paste0("r", lvl)
    empty_or(v, "POLYGON", glue::glue(
      "ST_MakePolygon({line(paste0(v, '[1]'), lvl + 1)}, ",
      "list_transform({v}[2:], lambda {r}: {line(r, lvl + 1)}))"
    ))
  }
  multi <- function(v, lvl, type, single) {
    g <- paste0("g", lvl)
    empty_or(v, type, glue::glue(
      "ST_Collect(list_transform({v}, lambda {g}: {single(g, lvl + 1)}))"
    ))
  }

  v <- as.character(DBI::dbQuoteIdentifier(conn, info$col))

  # ST_MakeLine() does not accept Z points: build Z geometries from WKT
  if (dims == "xyz" && info$encoding != "point") {
    return(geoarrow_native_to_sql_wkt(info, v, coord_txt = function(p) {
      xyz <- if (info$interleaved) paste0(p, "[", 1:3, "]") else paste0(p, ".", c("x", "y", "z"))
      paste0(xyz, "::VARCHAR", collapse = " || ' ' || ")
    }, conn = conn))
  }

  expr <- switch(info$encoding,
    point = coord(v),
    linestring = line(v, 0),
    polygon = polygon(v, 0),
    multipoint = multi(v, 0, "MULTIPOINT", function(x, lvl) coord(x)),
    multilinestring = multi(v, 0, "MULTILINESTRING", line),
    multipolygon = multi(v, 0, "MULTIPOLYGON", polygon)
  )

  geoarrow_native_set_crs(expr, info$crs, conn)
}

#' Cast a GEOMETRY expression to the CRS recorded in GeoArrow metadata
#' @noRd
geoarrow_native_set_crs <- function(expr, crs, conn) {
  if (!is.null(crs) && length(crs) == 1 && !is.na(crs) && nzchar(crs)) {
    crs_obj <- tryCatch(sf::st_crs(crs), error = function(e) NULL)
    if (!is.null(crs_obj) && !is.na(crs_obj)) {
      expr <- glue::glue("({expr})::{duckdb_geometry_type(conn, crs_obj)}")
    }
  }
  as.character(expr)
}

#' Build a WKT-based SQL conversion for native GeoArrow Z geometries
#'
#' @param info Output of `geoarrow_native_info()`.
#' @param v Quoted column name.
#' @param coord_txt Function returning the SQL text of one coordinate.
#' @noRd
geoarrow_native_to_sql_wkt <- function(info, v, coord_txt, conn) {
  join <- function(x, lambda_var, body) {
    glue::glue("'(' || array_to_string(list_transform({x}, lambda {lambda_var}: {body}), ', ') || ')'")
  }
  seq_txt <- function(x, lvl) join(x, paste0("c", lvl), coord_txt(paste0("c", lvl)))
  poly_txt <- function(x, lvl) join(x, paste0("r", lvl), seq_txt(paste0("r", lvl), lvl + 1))

  body <- switch(info$encoding,
    linestring = seq_txt(v, 0),
    polygon = poly_txt(v, 0),
    multipoint = seq_txt(v, 0),
    multilinestring = join(v, "l0", seq_txt("l0", 1)),
    multipolygon = join(v, "p0", poly_txt("p0", 1))
  )
  type <- toupper(info$encoding)
  expr <- glue::glue(
    "CASE WHEN len({v}) = 0 THEN '{type} Z EMPTY'::GEOMETRY ",
    "ELSE ST_GeomFromText('{type} Z ' || {body}) END"
  )
  geoarrow_native_set_crs(expr, info$crs, conn)
}
