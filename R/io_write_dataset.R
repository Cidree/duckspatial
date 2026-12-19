#' Write spatial dataset to disk
#'
#' Writes spatial data to disk using DuckDB's `COPY` command for Parquet and
#' GDAL spatial formats, or as a native DuckDB database for `.duckdb`, `.db`,
#' and `.ddb` paths. Format is auto-detected from file extension for common
#' formats, or can be specified explicitly via `gdal_driver`.
#' 
#' Persistent DuckDB database files created by duckspatial use **Modern
#' Storage** (`duckdb_storage_version = "v2.0.0"`) by default, which keeps CRS
#' metadata in native `GEOMETRY` columns. These files require DuckDB >= 2.0.0
#' to open. Use `duckdb_storage_version = "v1.5.0"` for files readable by
#' DuckDB >= 1.5.0, or **Legacy Compatibility** (`"v1.0.0"`) when the output
#' must be readable by older DuckDB versions.
#'
#' Any `COPY` option not covered by a dedicated argument (e.g. the Parquet
#' compression level) can be passed through `options`. To run your own SQL on
#' a `duckspatial_df` instead, get its connection with `dbplyr::remote_con()`
#' and the name of its underlying table or view with `dbplyr::remote_name()`.
#'
#' @param data A `duckspatial_df`, `tbl_lazy` (DuckDB), or `sf` object.
#' @param path Path to output file.
#' @param gdal_driver GDAL driver name for writing spatial formats. If `NULL` (default),
#'   the driver is auto-detected from the file extension for common formats:
#'   - `.geojson`, `.json` → "GeoJSON"
#'   - `.shp` → "ESRI Shapefile"  
#'   - `.gpkg` → "GPKG"
#'   - `.fgb` → "FlatGeobuf"
#'   - `.kml` → "KML"
#'   - `.gpx` → "GPX"
#'   - `.gml` → "GML"
#'   - `.sqlite` → "SQLite"
#'   
#'   For **non-standard file extensions** (e.g., `.dat`, `.xyz`) or to **explicitly override** 
#'   auto-detection, specify the exact driver name as it appears in `ddbs_drivers()$short_name`. 
#'   Examples: `gdal_driver = "GeoJSON"`, `gdal_driver = "ESRI Shapefile"`.
#'   
#'   **Note**: If you specify a driver that doesn't match the file extension (e.g., 
#'   `path = "output.shp"` with `gdal_driver = "GeoJSON"`), a warning will be issued but 
#'   your explicit driver choice will be honored (creating a GeoJSON file with `.shp` extension).
#'   
#'   The function validates that the specified driver is available and writable on your 
#'   system. Note: `.parquet` and `.csv` files use native DuckDB writers and do not 
#'   require a GDAL driver.
#' @template conn_null
#' @param overwrite Logical. If `TRUE`, overwrites the existing file. For
#'   multi-layer formats (GeoPackage, SQLite and DuckDB databases), a new layer
#'   is added to an existing file without needing `overwrite`, and
#'   `overwrite = TRUE` replaces only the layer named by `layer`, keeping the
#'   others.
#' @param crs Output CRS (e.g., "EPSG:4326"). Passed to GDAL as `SRS` option.
#'   For Parquet, sets the CRS recorded in the GeoParquet metadata. In both
#'   cases the CRS is only assigned, geometries are not reprojected (use
#'   [ddbs_transform()] for that). If `NULL` (default), the CRS of `data` is used.
#' @param layer Name of the layer (GDAL formats with layers, such as
#'   GeoPackage) or of the table (DuckDB database output). If `NULL` (default),
#'   the file name without extension is used. Ignored for Parquet, CSV and
#'   single-layer formats that always use the file name (e.g. Shapefile).
#' @param options Named list of additional options passed to DuckDB's `COPY`
#'   statement. Names are DuckDB option names and values are scalars, or
#'   character vectors for options that take several values. They are added
#'   after (and override) the options built from the other arguments. Useful
#'   options include:
#'   - **Parquet**: `COMPRESSION_LEVEL` (e.g. `22` for `zstd`),
#'     `PARQUET_VERSION` (`"v1"` or `"v2"`), `ROW_GROUPS_PER_FILE`,
#'     `FILE_SIZE_BYTES`. See the
#'     [Parquet export docs](https://duckdb.org/docs/stable/data/parquet/overview).
#'   - **CSV**: `DELIMITER`, `HEADER`, `QUOTE`, `DATEFORMAT`. See the
#'     [CSV export docs](https://duckdb.org/docs/stable/sql/statements/copy#csv-options).
#'   - **GDAL formats**: `DATASET_CREATION_OPTIONS` (e.g.
#'     `c("VERSION=1.4")` for GeoPackage). See the
#'     [GDAL COPY docs](https://duckdb.org/docs/stable/core_extensions/spatial/gdal)
#'     and the creation options of each [GDAL vector driver](https://gdal.org/en/stable/drivers/vector/index.html).
#'
#'   Ignored (with a warning) for DuckDB database output. See the
#'   [`COPY` statement docs](https://duckdb.org/docs/stable/sql/statements/copy)
#'   for all options.
#' @param partitioning Character vector of columns to partition by (Parquet/CSV only).
#' @param parquet_compression Compression codec for Parquet, such as
#'   `"snappy"` (DuckDB's default), `"zstd"`, `"gzip"`, `"lz4"` or
#'   `"uncompressed"`. Set the compression level with
#'   `options = list(COMPRESSION_LEVEL = ...)`.
#' @param parquet_row_group_size Row group size for Parquet.
#' @param geoparquet_version GeoParquet version to write (Parquet only). One of:
#'   - `"v1"`: GeoParquet 1.0.0 metadata, geometries stored as plain WKB.
#'   - `"v2"`: GeoParquet 2.0.0, geometries stored with the native Parquet
#'     `GEOMETRY` type and 2.0.0 metadata.
#'   - `"both"`: native Parquet `GEOMETRY` type and GeoParquet 1.0.0 metadata,
#'     so readers that only understand GeoParquet 1.x can still read the file.
#'   - `"none"`: native Parquet `GEOMETRY` type with no GeoParquet metadata.
#'
#'   If `NULL` (default), DuckDB's default is used (currently `"v1"`). Readers
#'   that do not support the native Parquet `GEOMETRY` type may fail on
#'   `"v2"`, `"both"` and `"none"` files. Ignored (with a warning) for other
#'   formats.
#' @param sort Spatial row order (Parquet only). `NULL` (default) keeps the
#'   current order; `"hilbert"` orders rows along a Hilbert curve over the
#'   extent of `data` (`ST_Hilbert()`), so nearby features are stored
#'   together. Combine with `geoparquet_version = "both"` (or `"v2"`) and a
#'   smaller `parquet_row_group_size` so readers can skip row groups outside a
#'   bounding box: the native `GEOMETRY` type stores the bounding box of each
#'   row group, so no extra bounding-box column is needed. GeoParquet 1.0
#'   files (`"v1"`, the default) have no geometry statistics, and readers
#'   read every row group. Writing is slower because the data is fully sorted.
#'   Ignored (with a warning) for other formats and for writes split into
#'   several files (partitioning, `PER_THREAD_OUTPUT`, `FILE_SIZE_BYTES`).
#' @param layer_creation_options Character vector of GDAL layer creation
#'   options as `"KEY=VALUE"` strings (e.g.
#'   `c("WRITE_BBOX=YES", "SPATIAL_INDEX=NO")`). Valid options depend on the
#'   driver. If `NULL` (default), `"WRITE_BBOX=YES"` is used.
#' @template quiet
#' @template duckdb_storage_version
#'
#' @return The `path` invisibly.
#' 
#' @seealso [ddbs_drivers()] to list all available GDAL drivers and formats.
#' 
#' @references 
#' This function is inspired by and builds upon the logic found in the 
#' \code{duckdbfs} package (\url{https://github.com/cboettig/duckdbfs}), 
#' particularly its \code{write_dataset} and \code{write_geo} functions.
#' For advanced features like cloud storage (S3) support, the 
#' \code{duckdbfs} package is highly recommended.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' library(duckspatial)
#' 
#' # Read example data
#' path <- system.file("spatial/countries.geojson", package = "duckspatial")
#' ds <- ddbs_open_dataset(path)
#'
#' # Write to a temporary directory
#' out_dir <- tempdir()
#'
#' # Auto-detect format from extension
#' ddbs_write_dataset(ds, file.path(out_dir, "output.geojson"))
#' ddbs_write_dataset(ds, file.path(out_dir, "output.gpkg"))
#' ddbs_write_dataset(ds, file.path(out_dir, "output.parquet"))
#'
#' # Write several layers to the same GeoPackage
#' gpkg_path <- file.path(out_dir, "layers.gpkg")
#' ddbs_write_dataset(ds, gpkg_path, layer = "countries")
#' ddbs_write_dataset(head(ds, 10), gpkg_path, layer = "first_countries")
#' sf::st_layers(gpkg_path)
#'
#' # Explicit GDAL driver for non-standard extension
#' ddbs_write_dataset(ds, file.path(out_dir, "mydata.dat"), gdal_driver = "GeoJSON")
#' 
#' # See available drivers on your system
#' drivers <- ddbs_drivers()
#' writable <- drivers[drivers$can_create == TRUE, ]
#' head(writable)
#' 
#' # CRS override
#' ddbs_write_dataset(ds, file.path(out_dir, "output_3857.geojson"), crs = "EPSG:3857")
#'
#' # Overwrite existing file
#' ddbs_write_dataset(ds, file.path(out_dir, "output.gpkg"), overwrite = TRUE)
#'
#' # Extra COPY options: maximum zstd compression and Parquet v2
#' ddbs_write_dataset(
#'   ds,
#'   file.path(out_dir, "output_zstd.parquet"),
#'   parquet_compression = "zstd",
#'   options = list(COMPRESSION_LEVEL = 22, PARQUET_VERSION = "v2")
#' )
#'
#' # GeoParquet 2.0 (native Parquet GEOMETRY type)
#' ddbs_write_dataset(ds, file.path(out_dir, "output_v2.parquet"), geoparquet_version = "v2")
#'
#' # Hilbert-sorted GeoParquet; readers can skip row groups by bounding box
#' ddbs_write_dataset(ds, file.path(out_dir, "output_hilbert.parquet"),
#'   sort = "hilbert", geoparquet_version = "v2", parquet_row_group_size = 10000)
#'
#' # CSV with a custom delimiter
#' ddbs_write_dataset(ds, file.path(out_dir, "output.csv"), options = list(DELIMITER = ";"))
#'
#' # Several GDAL layer creation options
#' ddbs_write_dataset(
#'   ds,
#'   file.path(out_dir, "output_lco.gpkg"),
#'   layer_creation_options = c("WRITE_BBOX=YES", "SPATIAL_INDEX=NO")
#' )
#'
#' # Clean up
#' unlink(file.path(out_dir, c(
#'   "output.geojson", "output.gpkg", "output.parquet",
#'   "mydata.dat", "output_3857.geojson", "layers.gpkg",
#'   "output_zstd.parquet", "output_v2.parquet", "output_hilbert.parquet",
#'   "output.csv", "output_lco.gpkg"
#' )))
#' }
ddbs_write_dataset <- function(
    data,
    path,
    gdal_driver = NULL,
    conn = NULL,
    overwrite = FALSE,
    crs = NULL,
    layer = NULL,
    options = list(),
    partitioning = if (inherits(data, c("tbl_lazy", "duckspatial_df"))) dplyr::group_vars(data) else NULL,
    parquet_compression = NULL,
    parquet_row_group_size = NULL,
    geoparquet_version = NULL,
    sort = NULL,
    layer_creation_options = NULL,
    quiet = FALSE,
    duckdb_storage_version = duckspatial_storage_default()
) {
  duckdb_storage_version <- match_duckdb_storage_version(duckdb_storage_version)

  # 0. Resolve layer name (defaults to the file name without extension)
  layer_given <- !is.null(layer)
  if (layer_given) {
    .ddbs_assert_character_scalar(layer, "layer")
  } else {
    layer <- tools::file_path_sans_ext(basename(path))
  }
  
  # 1. Resolve connection
  if (is.null(conn)) {
    conn <- extract_connection(data)
    if (is.null(conn)) conn <- ddbs_default_conn()
  }
  
  # 2. Ensure DuckDB spatial extension
  ddbs_install(conn, quiet = TRUE)
  ddbs_load(conn, quiet = TRUE)
  
  # 3. Format detection and driver resolution
  ext <- tolower(tools::file_ext(path))
  
  # Determine if native format
  is_parquet <- ext == "parquet"
  is_csv <- ext == "csv"
  is_duckdb <- has_duckdb_file_extension(path)
  is_native <- is_parquet || is_csv || is_duckdb

  # GeoParquet version (Parquet only)
  if (!is.null(geoparquet_version)) {
    .ddbs_assert_character_scalar(geoparquet_version, "geoparquet_version")
    geoparquet_version <- rlang::arg_match0(
      tolower(geoparquet_version),
      c("v1", "v2", "both", "none"),
      arg_nm = "geoparquet_version"
    )
    if (!is_parquet) {
      cli::cli_warn("{.arg geoparquet_version} is ignored when not writing to Parquet.")
      geoparquet_version <- NULL
    } else {
      opt_gpq <- options[toupper(names(options)) == "GEOPARQUET_VERSION"]
      if (length(opt_gpq) > 0 &&
          !identical(toupper(as.character(opt_gpq[[1]])), toupper(geoparquet_version))) {
        cli::cli_abort(c(
          "Conflicting GeoParquet versions: {.arg geoparquet_version} is {.val {geoparquet_version}} but {.code options$GEOPARQUET_VERSION} is {.val {opt_gpq[[1]]}}.",
          "i" = "Use only {.arg geoparquet_version}."
        ))
      }
    }
  }
  
  if (!is.null(sort)) {
    sort <- ddbs_match_sort(sort)
    # the order is lost when the output is split into several files
    splits <- c("PARTITION_BY", "PER_THREAD_OUTPUT", "FILE_SIZE_BYTES", "ROW_GROUPS_PER_FILE")
    if (!is_parquet || length(partitioning) > 0 || any(toupper(names(options)) %in% splits)) {
      cli::cli_warn("{.arg sort} is ignored when not writing to a single Parquet file.")
      sort <- NULL
    }
  }

  # For GDAL formats, resolve driver
  driver_name <- NULL
  if (!is_native) {
    # Step 1: Try auto-detection from extension
    driver_from_ext <- get_driver_from_extension(ext)
    
    # Step 2: Use explicit driver if provided
    if (!is.null(gdal_driver)) {
      driver_name <- gdal_driver
      
      # Warn if driver and extension mismatch
      if (!is.null(driver_from_ext) && driver_from_ext != driver_name) {
        expected_ext <- get_extension_for_driver(driver_name)
        if (!is.null(expected_ext)) {
          cli::cli_warn(c(
            "Extension/driver mismatch detected.",
            "i" = "File extension {.val .{ext}} typically maps to driver {.val {driver_from_ext}}.",
            "i" = "You specified driver {.val {driver_name}}, which typically uses {.val .{expected_ext}}.",
            "i" = "Proceeding with your explicit driver choice."
          ))
        }
      }
    } else if (!is.null(driver_from_ext)) {
      # Use auto-detected driver
      driver_name <- driver_from_ext
    } else {
      # Unknown extension, no driver provided
      cli::cli_abort(c(
        "Cannot determine GDAL driver for extension {.val .{ext}}.",
        "i" = "Please specify the driver explicitly using {.arg gdal_driver}:",
        " " = "  ddbs_write_dataset(data, path, gdal_driver = \"GeoJSON\")",
        "i" = "Run {.code ddbs_drivers()} to see all available drivers."
      ))
    }
    
    # Step 3: Validate driver exists and is writable
    available_drivers <- tryCatch({
      ddbs_drivers(conn)
    }, error = function(e) {
      cli::cli_warn("Could not query available GDAL drivers. Proceeding without validation.")
      NULL
    })
    
    if (!is.null(available_drivers)) {
      # Check if driver exists
      driver_info <- available_drivers[available_drivers$short_name == driver_name, ]
      
      if (nrow(driver_info) == 0) {
        # Driver not found - provide helpful error
        writable_drivers <- available_drivers[available_drivers$can_create == TRUE, ]
        cli::cli_abort(c(
          "GDAL driver {.val {driver_name}} is not available on this system.",
          "i" = "Run {.code ddbs_drivers()} to see all available drivers.",
          "i" = "Available writable drivers include:",
          " " = paste("  -", head(writable_drivers$short_name, 10), collapse = "\n")
        ))
      } else if (!driver_info$can_create[1]) {
        # Driver exists but is read-only
        writable_drivers <- available_drivers[available_drivers$can_create == TRUE, ]
        cli::cli_abort(c(
          "GDAL driver {.val {driver_name}} is read-only and cannot be used for writing.",
          "i" = "Run {.code ddbs_drivers()} and check the {.field can_create} column.",
          "i" = "Available writable drivers include:",
          " " = paste("  -", head(writable_drivers$short_name, 10), collapse = "\n")
        ))
      }
    }
  }
  
  # 4. Check for existing file
  # Multi-layer outputs (GeoPackage, SQLite, DuckDB) get the layer added to
  # the existing file; only that layer is replaced when `overwrite = TRUE`
  is_multilayer <- is_duckdb || (!is_native && driver_name %in% c("GPKG", "SQLite"))
  add_to_existing <- is_multilayer && file.exists(path)
  layer_exists <- FALSE

  if (add_to_existing && !is_duckdb) {
    existing_layers <- tryCatch(
      sf::st_layers(path)$name,
      error = function(e) {
        cli::cli_abort("Cannot read layers of existing file {.path {path}}: {conditionMessage(e)}")
      }
    )
    layer_exists <- layer %in% existing_layers
    if (layer_exists && !overwrite) {
      cli::cli_abort(c(
        "Layer {.val {layer}} already exists in {.path {path}}.",
        "i" = "Use {.arg overwrite = TRUE} to replace it, or choose another {.arg layer}."
      ))
    }
  } else if (!add_to_existing && file.exists(path)) {
    if (!overwrite) {
      cli::cli_abort("File {.path {path}} already exists. Use {.arg overwrite = TRUE} to replace.")
    } else {
      # For GDAL formats, explicit delete is safer/more consistent
      if (!is_native) {
        unlink(path)
      }
      # For native (Parquet/CSV), we can use OVERWRITE_OR_IGNORE option below
    }
  }

  if (is_duckdb) {
    if (length(options) > 0) {
      cli::cli_warn(
        "{.arg options} is ignored when writing to a DuckDB database file."
      )
    }
    return(ddbs_write_duckdb_dataset(
      data = data,
      path = path,
      layer = layer,
      overwrite = overwrite,
      crs = crs,
      duckdb_storage_version = duckdb_storage_version,
      quiet = quiet
    ))
  }

  # 4b. Auto-detect CRS if not provided
  # For GDAL formats, it's crucial to pass SRS if possible so output has projection.
  # For Parquet, DuckDB might not automatically write CRS metadata unless enabled/configured,
  # but passing SRS usually doesn't hurt or is ignored by native COPY (check docs?). 
  # Actually native Parquet COPY doesn't take SRS. We only pass checks for GDAL.
  
  if (is.null(crs) && !is_native) {
      # Try to detect from data
      obj_crs <- tryCatch(ddbs_crs(data, conn = conn), error = function(e) NULL)
      if (!is.null(obj_crs) && !is.na(obj_crs)) {
          # Prefer Authority Code (EPSG:xxxx) if available, else WKT
          # sf crs object
          epsg <- obj_crs$epsg
          if (!is.null(epsg) && !is.na(epsg)) {
              crs <- paste0("EPSG:", epsg)
          } else {
              crs <- obj_crs$wkt
          }
      }
  }
  
  # 5. Logic to generate the SQL source
  # We want the 'source' to be either a table name or (subquery)
  view_name <- NULL
  sql_source <- NULL
  
  if (inherits(data, c("duckspatial_df", "tbl_lazy", "tbl_duckdb_connection"))) {
    # Efficient table name extraction or subquery construction
    # Only trust `source_table` when it still matches the query (dplyr verbs
    # may have modified the data since it was set)
    r_name <- tryCatch(dbplyr::remote_name(data), error = function(e) NULL)
    source_table <- attr(data, "source_table")
    if (!is.null(source_table) && !is.null(r_name) && !inherits(r_name, "sql") &&
        as.character(r_name) == source_table) {
      r_name <- source_table
    }
    is_simple_table <- !is.null(r_name) && is.character(r_name)
    
    if (is_simple_table) {
       sql_source <- r_name
    } else {
       sql_source <- paste0("(", dbplyr::sql_render(data, con = conn), ")")
    }
    
    # Strict Remote Validation: introspect types using DESCRIBE
    # We must ensure there is a GEOMETRY column.
    dtypes <- tryCatch({
        DBI::dbGetQuery(conn, glue::glue("DESCRIBE SELECT * FROM {sql_source} LIMIT 0"))
    }, error = function(e) {
        # Fallback if describe fails (complex queries?), though usually works
        NULL
    })
    
    has_geometry_type <- FALSE
    if (!is.null(dtypes) && "column_type" %in% names(dtypes)) {
        has_geometry_type <- any(grepl("GEOMETRY", dtypes$column_type))
    }
    
    
    if (!has_geometry_type) {
         # Double check if maybe it's named 'geometry' but not typed yet (rare in valid spatial tables)
         # Using DuckDB spatial, it should be GEOMETRY.
         cli::cli_abort("Input DuckDB table/query does not contain a spatial column of type 'GEOMETRY'.")
    }

    # Sanitize column names that conflict with GDAL feature IDs
    if (!is.null(dtypes)) {
         sanitized <- gdal_sanitize_columns(dtypes$column_name, driver_name, conn)
         if (sanitized$renamed) {
             sql_source <- glue::glue("(SELECT {sanitized$cols_sql} FROM {sql_source})")
         }
    }

    # GeoParquet takes its CRS from the GEOMETRY column type. Make sure it
    # matches `crs` (if given) or the CRS recorded on the duckspatial_df,
    # otherwise readers fall back to OGC:CRS84
    if (is_parquet && !is.null(dtypes)) {
        target_crs <- if (!is.null(crs)) {
            sf::st_crs(crs)
        } else {
            tryCatch(ddbs_crs(data, conn = conn), error = function(e) NULL)
        }
        sql_source <- ddbs_write_dataset_set_crs(
            sql_source = sql_source,
            dtypes = dtypes,
            geom_col = attr(data, "sf_column"),
            crs = target_crs,
            conn = conn
        )
    }

  } else if (inherits(data, c("sf", "data.frame"))) {
    
    # Strict Local Validation: Must be 'sf'
    if (!inherits(data, "sf")) {
       cli::cli_abort("Input local data must be an 'sf' object. Plain data.frames are not supported.")
    }
    
    view_name <- .ddbs_temp_view_name()
    
    tryCatch({
       # Ensure view doesn't exist (robust check)
       tryCatch(duckdb::duckdb_unregister(conn, view_name), error = function(e) NULL)
       DBI::dbExecute(conn, glue::glue("DROP VIEW IF EXISTS {view_name}"))
       
       if (inherits(data, "sf")) {
           local_sf_crs <- if (!is.null(crs)) sf::st_crs(crs) else sf::st_crs(data)
           local_sf_crs_text <- if (is_parquet) {
               ddbs_write_dataset_crs_text(local_sf_crs, conn)
           } else {
               NULL
           }

           # Explicitly convert to WKB to ensure consistent DuckDB typing (BLOB)
           wkb_col <- attr(data, "sf_column")
           data[[wkb_col]] <- ddbs_sfc_to_wkb(data[[wkb_col]])
           
           # Register the WKB-fied data frame
           duckdb::duckdb_register(conn, view_name, data)
           
           # Cast Blob geometry to GEOMETRY type for spatial formats
           gcol <- attr(data, "sf_column")
           col_names <- setdiff(names(data), gcol)
           
           # Use proper quoting
           q_gcol <- DBI::dbQuoteIdentifier(conn, gcol)
           geom_expr <- glue::glue("ST_GeomFromWKB({q_gcol})")
           if (!is.null(local_sf_crs_text)) {
               crs_sql <- as.character(DBI::dbQuoteString(conn, local_sf_crs_text))
               geom_expr <- glue::glue("ST_GeomFromWKB({q_gcol})::GEOMETRY({crs_sql})")
           }
           
           if (length(col_names) > 0) {
               # Rename columns that conflict with GDAL feature IDs
               cols_sql <- gdal_sanitize_columns(col_names, driver_name, conn)$cols_sql
              subquery <- glue::glue("SELECT {cols_sql}, {geom_expr} AS {q_gcol} FROM {view_name}")
           } else {
              subquery <- glue::glue("SELECT {geom_expr} AS {q_gcol} FROM {view_name}")
           }
           sql_source <- paste0("(", subquery, ")")
           
       } else {
           duckdb::duckdb_register(conn, view_name, data)
           sql_source <- view_name
       }
       
    }, error = function(e) {
       cli::cli_abort("Failed to register local data frame: {e$message}")
    })
    
  } else {
    cli::cli_abort("Unsupported input type: {.cls {class(data)}}")
  }
  
  # 5b. Spatial sort (see ddbs_hilbert_order_sql())
  if (!is.null(sort)) {
    sql_source <- ddbs_hilbert_order_sql(conn, sql_source, attr(data, "sf_column"))
  }

  # 6. Build COPY options
  copy_ops <- list()
  
  # Format
  if (is_parquet) {
      copy_ops$FORMAT <- "PARQUET"
  } else if (is_csv) {
      copy_ops$FORMAT <- "CSV"
  } else {
      # GDAL
      copy_ops$FORMAT <- "GDAL"
      copy_ops$DRIVER <- driver_name
      
      # Default layer creation options for GDAL if not provided
      if (is.null(layer_creation_options)) {
          layer_creation_options <- "WRITE_BBOX=YES"
      }
      
      # Pass SRS if available
      if (!is.null(crs)) {
          copy_ops$SRS <- crs
      }

      # Layer name (only when given; GDAL defaults to the file name)
      if (layer_given) {
          opt_layer <- options[toupper(names(options)) == "LAYER_NAME"]
          if (length(opt_layer) > 0 && !identical(as.character(opt_layer[[1]]), layer)) {
              cli::cli_abort(c(
                  "Conflicting layer names: {.arg layer} is {.val {layer}} but {.code options$LAYER_NAME} is {.val {opt_layer[[1]]}}.",
                  "i" = "Use only {.arg layer}."
              ))
          }
          copy_ops$LAYER_NAME <- layer
      }
  }
  
  # Options: Overwrite (Native only)
  if (is_native && overwrite) {
      copy_ops$OVERWRITE_OR_IGNORE <- TRUE
  }
  
  # Options: Parquet Compression
  if (!is.null(parquet_compression)) {
      copy_ops$COMPRESSION <- parquet_compression
  }
  
  # Options: GeoParquet version
  if (!is.null(geoparquet_version)) {
      copy_ops$GEOPARQUET_VERSION <- toupper(geoparquet_version)
  }

  # Options: Row Group Size
  if (!is.null(parquet_row_group_size)) {
      copy_ops$ROW_GROUP_SIZE <- as.integer(parquet_row_group_size)
  }
  
  # Options: Partitioning (Native only)
  if (!is.null(partitioning) && length(partitioning) > 0) {
     p_cols <- paste(partitioning, collapse = ", ")
     copy_ops$PARTITION_BY <- paste0("(", p_cols, ")")
  }
  
  # Options: Layer Creation (GDAL only)
  if (!is.null(layer_creation_options)) {
      copy_ops$LAYER_CREATION_OPTIONS <- layer_creation_options
  }
  
  # Merge Generic Options
  if (length(options) > 0) {
      copy_ops <- utils::modifyList(copy_ops, options)
  }
  
  # 7. Execute COPY
  
  # Helper to format options
  fmt_opts <- function(ops) {
      parts <- vapply(names(ops), function(n) {
          val <- ops[[n]]
          if (is.logical(val)) {
              val_str <- ifelse(val, "TRUE", "FALSE")
          } else if (is.numeric(val)) {
              val_str <- as.character(val)
          } else if (n == "PARTITION_BY") {
              # Already formatted as a column tuple: (col1, col2)
              val_str <- val
          } else {
              val_str <- .ddbs_sql_string(NULL, as.character(val))
              # Several values (e.g. GDAL creation options) become a tuple
              if (length(val_str) > 1) {
                  val_str <- paste0("(", paste(val_str, collapse = ", "), ")")
              }
          }
          paste0(n, " ", val_str)
      }, character(1))
      paste(parts, collapse = ", ")
  }
  
  # When adding a layer to an existing file, write to a temporary file first
  # (DuckDB's GDAL COPY always recreates the dataset) and copy the layer over
  copy_path <- path
  if (add_to_existing) {
      copy_ops$LAYER_NAME <- layer
      copy_path <- tempfile(fileext = paste0(".", ext))
      on.exit(unlink(copy_path), add = TRUE)
  }

  opt_str <- fmt_opts(copy_ops)
  query <- glue::glue("COPY {sql_source} TO {.ddbs_sql_string(NULL, copy_path)} ({opt_str})")
  
  # Windows (duckdb >= 2.0): GDAL writes on DuckDB worker threads make R hang
  # at exit (duckdb/duckdb-r#2978), so run them on a single thread
  if (!is_native && gdal_write_single_thread()) {
      restore_threads <- set_duckdb_threads(conn, 1L)
      on.exit(restore_threads(), add = TRUE)
  }

  tryCatch({
      DBI::dbExecute(conn, query)
      if (add_to_existing) {
          gdal_add_layer(copy_path, path, layer, layer_exists, layer_creation_options)
      }
  }, finally = {
      # Cleanup temp view if we created one
      if (!is.null(view_name)) {
          duckdb::duckdb_unregister(conn, view_name)
      }
  })
  
  ddbs_success("Written to {.path {path}}", quiet = quiet)
  
  invisible(path)
}

#' Whether GDAL writes must run on a single DuckDB thread
#'
#' With duckdb >= 2.0 on Windows (mingw build of the spatial extension), a
#' `COPY ... (FORMAT GDAL)` run on worker threads makes R hang at exit
#' (duckdb/duckdb-r#2978). A single thread avoids it.
#'
#' @param os Operating system type, as in `.Platform$OS.type`.
#' @param version Installed duckdb version.
#' @return Logical.
#' @noRd
gdal_write_single_thread <- function(os = .Platform$OS.type,
                                     version = utils::packageVersion("duckdb")) {
  identical(os, "windows") && version >= "2.0.0"
}

#' Set the number of DuckDB threads, returning a function that restores it
#' @noRd
set_duckdb_threads <- function(conn, threads) {
  old <- tryCatch(
    DBI::dbGetQuery(conn, "SELECT current_setting('threads') AS threads")$threads[[1]],
    error = function(e) NULL
  )
  DBI::dbExecute(conn, glue::glue("SET threads = {as.integer(threads)}"))
  function() {
    if (!is.null(old) && DBI::dbIsValid(conn)) {
      try(DBI::dbExecute(conn, glue::glue("SET threads = {as.integer(old)}")), silent = TRUE)
    }
    invisible(NULL)
  }
}

#' Rename columns that conflict with GDAL feature IDs
#'
#' GDAL treats a column named `OGC_FID` as the feature ID and fails to write it
#' (e.g. data read with `ST_Read()`), and GeoPackage reserves `FID` as its
#' primary key. Both are renamed with an `_original` suffix.
#'
#' @param cols Character vector of column names.
#' @param driver_name GDAL driver name, or `NULL` for non-GDAL output.
#' @param conn DuckDB connection, used for quoting.
#' @return A list with `cols_sql` (comma-separated select list) and `renamed`
#'   (logical, whether any column was renamed).
#' @noRd
gdal_sanitize_columns <- function(cols, driver_name, conn) {
  to_rename <- character(0)
  if (!is.null(driver_name)) {
    to_rename <- cols[toupper(cols) == "OGC_FID"]
    if (driver_name == "GPKG") {
      to_rename <- c(to_rename, cols[toupper(cols) == "FID"])
    }
  }

  q_cols <- vapply(cols, function(col) {
    q <- as.character(DBI::dbQuoteIdentifier(conn, col))
    if (col %in% to_rename) {
      q <- paste(q, "AS", DBI::dbQuoteIdentifier(conn, paste0(toupper(col), "_original")))
    }
    q
  }, character(1), USE.NAMES = FALSE)

  for (col in to_rename) {
    if (toupper(col) == "FID") {
      cli::cli_alert_warning("Column 'FID' renamed to 'FID_original' to avoid conflict with GeoPackage primary key.")
    } else {
      cli::cli_alert_warning("Column 'OGC_FID' renamed to 'OGC_FID_original' to avoid conflict with the GDAL feature ID.")
    }
  }

  list(cols_sql = paste(q_cols, collapse = ", "), renamed = length(to_rename) > 0)
}

#' Copy a single-layer GDAL file as a new layer of an existing dataset
#'
#' @param src Path to the temporary file holding the layer.
#' @param dst Path to the existing multi-layer file.
#' @param layer Name of the layer in `dst`.
#' @param replace Logical. If `TRUE`, the existing layer is replaced.
#' @param layer_creation_options Character vector of `KEY=VALUE` options.
#' @noRd
gdal_add_layer <- function(src, dst, layer, replace, layer_creation_options = NULL) {
  lco <- as.vector(rbind(rep("-lco", length(layer_creation_options)), layer_creation_options))
  opts <- c("-update", if (replace) "-overwrite", "-nln", layer, lco)

  ok <- tryCatch(
    suppressWarnings(sf::gdal_utils("vectortranslate", src, dst, options = opts, quiet = TRUE)),
    error = function(e) {
      cli::cli_abort("Failed to add layer {.val {layer}} to {.path {dst}}: {conditionMessage(e)}")
    }
  )
  if (!isTRUE(ok)) {
    cli::cli_abort("Failed to add layer {.val {layer}} to {.path {dst}}.")
  }
  invisible(dst)
}

#' Write a dataset to a native DuckDB database file
#' @noRd
ddbs_write_duckdb_dataset <- function(
  data,
  path,
  layer,
  overwrite,
  crs,
  duckdb_storage_version,
  quiet
) {
  target_conn <- ddbs_create_conn(path, duckdb_storage_version = duckdb_storage_version)
  on.exit(ddbs_stop_conn(target_conn), add = TRUE)

  if (!overwrite && DBI::dbExistsTable(target_conn, layer)) {
    cli::cli_abort(c(
      "Table {.val {layer}} already exists in {.path {path}}.",
      "i" = "Use {.arg overwrite = TRUE} to replace it, or choose another {.arg layer}."
    ), call = rlang::caller_env())
  }

  if (!is.null(crs)) {
    if (inherits(data, "sf")) {
      sf::st_crs(data) <- sf::st_crs(crs)
    } else if (inherits(data, c("duckspatial_df", "tbl_lazy", "tbl_duckdb_connection"))) {
      data <- as_duckspatial_df(data, crs = crs)
    }
  }

  ddbs_write_table(
    conn = target_conn,
    data = data,
    name = layer,
    overwrite = overwrite,
    quiet = TRUE
  )
  ddbs_checkpoint_if_possible(target_conn)

  ddbs_success("Written to {.path {path}}", quiet = quiet)

  invisible(path)
}

#' Set the CRS of the geometry column in a GeoParquet COPY source
#'
#' Wraps `sql_source` with `ST_SetCRS()` when the GEOMETRY column's native CRS
#' differs from `crs`. Returns `sql_source` unchanged otherwise.
#' @noRd
ddbs_write_dataset_set_crs <- function(sql_source, dtypes, geom_col, crs, conn) {
    if (is.null(crs) || is.na(crs)) {
        return(sql_source)
    }

    geom_col <- ddbs_describe_geometry_col(dtypes, geom_col)
    if (is.null(geom_col)) {
        return(sql_source)
    }

    col_type <- dtypes$column_type[dtypes$column_name == geom_col][1]
    if (!grepl("^GEOMETRY(\\(|$)", col_type, ignore.case = TRUE)) {
        return(sql_source)
    }

    lit <- crs_to_duckdb_literal(crs)
    if (identical(lit$kind, "none")) {
        return(sql_source)
    }
    if (identical(toupper(col_type), toupper(duckdb_geometry_type(conn, crs)))) {
        return(sql_source)
    }

    q_geom <- DBI::dbQuoteIdentifier(conn, geom_col)
    q_crs <- .ddbs_sql_string(conn, lit$literal)
    glue::glue(
        "(SELECT * REPLACE (ST_SetCRS({q_geom}, {q_crs}) AS {q_geom}) FROM {sql_source})"
    )
}

#' Convert an sf CRS to DuckDB GEOMETRY CRS text for GeoParquet writes
#' @noRd
ddbs_write_dataset_crs_text <- function(crs, conn) {
    if (is.null(crs) || is.na(crs)) {
        return(NULL)
    }

    epsg <- crs$epsg
    if (!is.null(epsg) && length(epsg) > 0 && !is.na(epsg)) {
        return(paste0("EPSG:", as.integer(epsg)))
    }

    wkt <- crs$wkt
    if (is.null(wkt) || length(wkt) == 0 || is.na(wkt) || identical(wkt, "")) {
        cli::cli_abort(
            "DuckDB GeoParquet export requires PROJJSON CRS metadata for custom or non-EPSG CRS values, but the input CRS has no WKT representation."
        )
    }

    projjson <- tryCatch(
        {
            sf::st_as_text(crs, projjson = TRUE)
        },
        error = function(e) {
            cli::cli_abort(
                c(
                    "DuckDB GeoParquet export requires PROJJSON CRS metadata for custom or non-EPSG CRS values.",
                    "x" = "{.fun sf::st_as_text} failed to convert the input CRS to PROJJSON.",
                    "i" = conditionMessage(e)
                )
            )
        }
    )

    if (!grepl("^\\s*\\{", projjson) || !grepl("\\}\\s*$", projjson)) {
        cli::cli_abort(
            c(
                "DuckDB GeoParquet export requires PROJJSON CRS metadata for custom or non-EPSG CRS values.",
                "x" = "{.fun sf::st_as_text} did not return a PROJJSON object."
            )
        )
    }

    projjson
}

#' Helper to extract connection from object
#' @noRd
extract_connection <- function(x) {
    if (inherits(x, c("tbl_duckdb_connection", "duckspatial_df"))) {
        return(dbplyr::remote_con(x))
    }
    if (inherits(x, "tbl_lazy")) {
        # Check if src is duckdb
        con <- dbplyr::remote_con(x)
        if (inherits(con, "duckdb_connection")) return(con)
    }
    NULL
}

#' Map file extension to GDAL driver name
#' @noRd
get_driver_from_extension <- function(ext) {
  ext_map <- list(
    "geojson" = "GeoJSON",
    "json" = "GeoJSON",
    "shp" = "ESRI Shapefile",
    "gpkg" = "GPKG",
    "fgb" = "FlatGeobuf",
    "kml" = "KML",
    "gpx" = "GPX",
    "gml" = "GML",
    "sqlite" = "SQLite",
    "tab" = "MapInfo File",
    "mif" = "MapInfo File"
  )
  ext_map[[tolower(ext)]]
}

#' Get extension for a driver (inverse mapping)
#' @noRd
get_extension_for_driver <- function(driver) {
  driver_to_ext <- list(
    "GeoJSON" = "geojson",
    "ESRI Shapefile" = "shp",
    "GPKG" = "gpkg",
    "FlatGeobuf" = "fgb",
    "KML" = "kml",
    "GPX" = "gpx",
    "GML" = "gml",
    "SQLite" = "sqlite",
    "MapInfo File" = "tab"
  )
  driver_to_ext[[driver]]
}



#' Validate the `sort` argument of the write functions
#'
#' @param sort `NULL` or a character scalar.
#' @returns `NULL` or `"hilbert"`.
#' @keywords internal
#' @noRd
ddbs_match_sort <- function(sort) {
  if (is.null(sort)) return(NULL)
  assert_character_scalar(sort, "sort")
  rlang::arg_match0(tolower(sort), "hilbert", arg_nm = "sort")
}


#' Wrap a SQL source so its rows are in Hilbert curve order
#'
#' Rows are ordered by their Hilbert index over the extent of the whole source.
#' The extent is a window aggregate so the source is read only once. Empty
#' geometries (unsupported by `ST_Hilbert()`) and NULLs get NULL keys, put last.
#'
#' @param conn A DuckDB connection.
#' @param sql_source A table name or a parenthesised subquery.
#' @param geom_col Preferred geometry column name, or `NULL` to detect it.
#' @returns A parenthesised subquery usable as `FROM {sql_source}`.
#' @keywords internal
#' @noRd
ddbs_hilbert_order_sql <- function(conn, sql_source, geom_col = NULL) {
  desc <- DBI::dbGetQuery(conn, glue::glue("DESCRIBE SELECT * FROM {sql_source}"))
  desc <- desc[grepl("^GEOMETRY", desc$column_type), ]
  geom_col <- ddbs_describe_geometry_col(desc, geom_col)
  if (is.null(geom_col)) {
    cli::cli_abort("{.arg sort} needs a {.cls GEOMETRY} column, but none was found.")
  }
  g <- DBI::dbQuoteIdentifier(conn, geom_col)
  glue::glue(
    "(SELECT * FROM {sql_source} ORDER BY CASE WHEN ST_IsEmpty({g}) THEN NULL ",
    "ELSE ST_Hilbert({g}, ST_Extent(ST_Extent_Agg({g}) OVER ())) END NULLS LAST)"
  )
}
