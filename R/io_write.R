#' Write an SF Object to a DuckDB Database
#'
#' This function writes a Simple Features (SF) object into a DuckDB database as a new table.
#' The table is created in the specified schema of the DuckDB database.
#' 
#' **CRS Persistence:** \code{duckspatial} ensures CRS metadata is retained across 
#' sessions using two strategies: \strong{Native Spatial Storage} (for DuckDB 1.5.0+ 
#' databases) and \strong{Legacy Compatibility} (using column comments for older 
#' database versions). For file-based spatial data interchange, 
#' [ddbs_write_dataset()] to GeoParquet (\code{.parquet}) is recommended.
#'
#' @template conn
#' @param data A \code{sf} object to write to the DuckDB database, or the path to
#' a local file that can be read with `ST_READ`
#' @template name
#' @template overwrite
#' @param temp_view If `TRUE`, registers the `sf` object as a temporary Arrow-backed database 'view' 
#' using [ddbs_register_table] instead of creating a persistent table. This is much faster but the view 
#' will not persist. Defaults to `FALSE`.
#' @param sort Spatial row order. `NULL` (default) keeps the current order;
#'   `"hilbert"` orders rows along a Hilbert curve over the extent of `data`
#'   (`ST_Hilbert()`), so nearby features are stored together. DuckDB keeps a
#'   bounding box per row group, so spatial filters on the table (e.g.
#'   `ST_Intersects()` with a small area) can skip row groups and run much
#'   faster. Writing is slower because the data is fully sorted. Ignored (with
#'   a warning) when `temp_view = TRUE`.
#' @param index If `TRUE`, creates an R-tree index on each geometry column of
#'   the table with [ddbs_create_index()], so selective spatial queries on it
#'   (e.g. [ddbs_filter()] with a small area) don't scan the whole table.
#'   Building the index takes time and memory: it pays off for tables that are
#'   queried many times. Defaults to `FALSE`. Ignored (with a warning) when
#'   `temp_view = TRUE`.
#' @template quiet
#'
#' @returns TRUE (invisibly) for successful import
#' @export
#'
#' @examples
#' \dontrun{
#' ## load packages
#' library(duckspatial)
#' library(sf)
#'
#' # create a duckdb database in memory (with spatial extension)
#' conn <- ddbs_create_conn(dbdir = "memory")
#'
#' ## create random points
#' random_points <- data.frame(
#'   id = 1:5,
#'   x = runif(5, min = -180, max = 180),  # Random longitude values
#'   y = runif(5, min = -90, max = 90)     # Random latitude values
#' )
#'
#' ## convert to sf
#' sf_points <- st_as_sf(random_points, coords = c("x", "y"), crs = 4326)
#'
#' ## insert data into the database
#' ddbs_write_table(conn, sf_points, "points")
#'
#' ## store the rows in Hilbert curve order (faster spatial filters)
#' ddbs_write_table(conn, sf_points, "points_sorted", sort = "hilbert")
#'
#' ## also create a spatial index on the geometry column
#' ddbs_write_table(conn, sf_points, "points_indexed", sort = "hilbert", index = TRUE)
#'
#' ## read data back into R
#' ddbs_read_table(conn, "points")
#'
#' ## disconnect from db
#' ddbs_stop_conn(conn)
#' }
ddbs_write_table <- function(
    conn,
    data,
    name,
    overwrite = FALSE,
    temp_view = FALSE,
    sort = NULL,
    index = FALSE,
    quiet = FALSE
) {
    # 1. Checks
    ## Check if connection is correct
    .ddbs_conn_check(conn)
    sort <- ddbs_match_sort(sort)
    .ddbs_assert_logic(index, "index")
    input_crs <- ddbs_input_crs_for_write(data, conn)

    ## Handle temp_view
    if (temp_view) {
        if (!is.null(sort)) {
            cli::cli_warn("{.arg sort} is ignored when {.code temp_view = TRUE}.")
        }
        if (index) {
            cli::cli_warn("{.arg index} is ignored when {.code temp_view = TRUE}.")
        }
        return(ddbs_register_table(conn, data, name, overwrite, quiet))
    }

    ## Wrap a SQL source so its rows are stored in spatial order
    sorted_source <- function(sql_source, geom_col = NULL) {
        if (is.null(sort)) return(sql_source)
        ddbs_hilbert_order_sql(conn, sql_source, geom_col)
    }

    ## Index every geometry column of the written table, and return
    finish <- function() {
        if (index) {
            for (g in .ddbs_get_geom_name(conn, .ddbs_get_query_name(name)$query_name)) {
                ddbs_create_index(conn, name, geom_col = g, overwrite = overwrite, quiet = quiet)
            }
        }
        invisible(TRUE)
    }

    # Handle duckspatial_df/tbl_lazy - try cross-connection import first
    if (inherits(data, "duckspatial_df") || inherits(data, "tbl_lazy")) {
        source_conn <- get_conn_from_input(data)
        
        # Check if same connection (no import needed, just materialize)
        same_conn <- !is.null(source_conn) && identical(source_conn, conn)
        
        if (!same_conn && !is.null(source_conn)) {
            # A plain tbl that falls back to collection would arrive as a
            # data.frame with BLOB geometry and no CRS: give it duckspatial_df
            # metadata so it is collected as sf instead
            if (!inherits(data, "duckspatial_df")) {
                data <- lazy_tbl_as_duckspatial_df(data, source_conn)
            }
            # Cross-connection: try efficient import strategies first
            # Use a temp name for the import view, we'll convert to table after
            temp_import_name <- paste0("temp_import_", gsub("-", "_", uuid::UUIDgenerate()))
            
            import_result <- tryCatch({
                import_view_to_connection(conn, source_conn, data, temp_import_name)
            }, error = function(e) NULL)
            
            if (!is.null(import_result)) {
                # Successful import - convert temp view to permanent table
                ## convenient names of table and/or schema.table
                name_list <- .ddbs_get_query_name(name)
                ## get schema.table available in the database
                tables_df <- ddbs_list_tables(conn)
                db_tables <- paste0(tables_df$table_schema, ".", tables_df$table_name) |>
                    sub(pattern = "^main\\.", replacement = "")
                ## Check if table name already exists
                if (name_list$query_name %in% db_tables & !overwrite)
                    cli::cli_abort("The provided name is already present in the database. Please, use `overwrite = TRUE` or choose a different name.")
                
                # Handle overwrite
                .ddbs_overwrite_table(name_list$query_name, conn, quiet, overwrite)
                
                # Create permanent table from the imported view
                DBI::dbExecute(conn, glue::glue(
                    "CREATE TABLE {name_list$sql_name} AS SELECT * FROM {sorted_source(import_result$name)}"
                ))
                
                # Cleanup temp view
                tryCatch(
                    DBI::dbExecute(conn, glue::glue("DROP VIEW IF EXISTS {import_result$name}")),
                    error = function(e) NULL
                )
                import_result$cleanup()
                
                ddbs_success("Table {name_list$query_name} imported via {import_result$method}", quiet = quiet)
                geom_col <- tryCatch(.ddbs_get_geom_name(conn, name_list$query_name), error = function(e) NULL)
                ddbs_write_legacy_crs_comment_if_needed(
                    conn,
                    name_list$query_name,
                    geom_col = geom_col,
                    crs = input_crs
                )
                return(finish())
            }
        }
        
        # Same connection: materialize the lazy query in-database (no R round trip)
        if (same_conn) {
            name_list <- .ddbs_get_query_name(name)
            tables_df <- ddbs_list_tables(conn)
            db_tables <- paste0(tables_df$table_schema, ".", tables_df$table_name) |>
                sub(pattern = "^main\\.", replacement = "")
            if (name_list$query_name %in% db_tables & !overwrite)
                cli::cli_abort("The provided name is already present in the database. Please, use `overwrite = TRUE` or choose a different name.")
            # CREATE OR REPLACE instead of DROP + CREATE: `data` may read from the table being replaced
            if (overwrite) ddbs_debug("Table <{name_list$query_name}> dropped", quiet = quiet)
            lazy_src <- paste0("(", dbplyr::sql_render(data, con = conn), ")")
            DBI::dbExecute(conn, glue::glue(
                "CREATE OR REPLACE TABLE {name_list$sql_name} AS SELECT * FROM {sorted_source(lazy_src)}"
            ))
            ## Keep a CRS known only from R metadata (e.g. `as_duckspatial_df(crs = ...)`)
            geom_field <- get_geometry_type_duckdb(input_crs, conn)
            cols <- DBI::dbGetQuery(conn, glue::glue("DESCRIBE {name_list$sql_name}"))
            untyped <- cols$column_name[cols$column_type == "GEOMETRY"]
            if (geom_field != "GEOMETRY" && length(untyped) == 1) {
                DBI::dbExecute(conn, glue::glue(
                    "ALTER TABLE {name_list$sql_name} ALTER COLUMN {DBI::dbQuoteIdentifier(conn, untyped)} SET DATA TYPE {geom_field}"
                ))
            }
            ddbs_write_legacy_crs_comment_if_needed(conn, name_list$query_name, crs = input_crs)
            ddbs_success("Table {name_list$query_name} successfully imported", quiet = quiet)
            return(finish())
        }

        # Fallback: collect to sf and re-upload (slow but always works)
        if (inherits(data, "duckspatial_df")) {
             data <- ddbs_collect(data, as = "sf")
        } else {
             data <- dplyr::collect(data) |> sf::st_as_sf()
        }
    }

    ## convenient names of table and/or schema.table
    name_list <- .ddbs_get_query_name(name)
    ## get schema.table available in the database
    tables_df <- ddbs_list_tables(conn)
    db_tables <- paste0(tables_df$table_schema, ".", tables_df$table_name) |>
        sub(pattern = "^main\\.", replacement = "")
    ## Check if table name already exists
    if (name_list$query_name %in% db_tables & !overwrite)
        cli::cli_abort("The provided name is already present in the database. Please, use `overwrite = TRUE` or choose a different name.")

    # 2. Handle overwrite
    .ddbs_overwrite_table(name_list$query_name, conn, quiet, overwrite)

    ## 3. insert data
    if (inherits(data, "sf")) {

        # 3. Handle unsupported geometries (TOO SLOW)
        # unsupported_types <- c("GEOMETRYCOLLECTION")
        # geom_types <- unique(sf::st_geometry_type(data))
        # if (any(geom_types %in% unsupported_types)) {
        #     cli::cli_abort("Unsupported geometry types found: {paste(geom_types[geom_types %in% unsupported_types], collapse = ', ')}")
        # }

        # 4. Prepare data for writing - import as data frame with geom as binary
        ## Get geometry column name
        geom_name <- setdiff(names(data), names(sf::st_drop_geometry(data)))
        ## Extract geometry as binary and append to data frame
        data_df <- as.data.frame(data)
        data_df[[geom_name]] <- ddbs_sfc_to_wkb(data_df[[geom_name]])

        ## Get the CRS, and define the geometry type for duckdb
        geom_field <- get_geometry_type_duckdb(data, conn)

        ## Warn if no CRS was found in the input data
        if (geom_field == "GEOMETRY") {
            cli::cli_alert_warning("No CRS found in the input data. The table will be created without CRS information.")
        }

        ## Register the data frame and create the spatial table in a single pass
        reg_name <- .ddbs_temp_view_name()
        duckdb::duckdb_register(conn, reg_name, data_df)
        on.exit(try(duckdb::duckdb_unregister(conn, reg_name), silent = TRUE), add = TRUE)
        q_geom <- .ddbs_sql_ident(geom_name)
        src <- glue::glue(
            "(SELECT * REPLACE (ST_GeomFromWKB({q_geom})::{geom_field} AS {q_geom}) FROM {reg_name})"
        )
        DBI::dbExecute(conn, glue::glue(
            "CREATE TABLE {name_list$sql_name} AS SELECT * FROM {sorted_source(src, geom_name)}"
        ))
        ddbs_write_legacy_crs_comment_if_needed(
            conn,
            name_list$query_name,
            geom_col = geom_name,
            crs = input_crs
        )
        

    } else if (!is.character(data) || length(data) != 1) {
        cli::cli_abort("{.arg data} must be an {.cls sf} object, a {.cls duckspatial_df}, or a file path string.")
    } else {
        ## check file extension
        file_ext <- tools::file_ext(data)
        if (file_ext == "parquet") {
            cli::cli_abort("Direct parquet file writting is not currently supported.")
            ## Current state v1.5.0 - we can write parquet files, but the geometry is stored as STRUCT, and
            ## we cannot convert it to GEOMETRY type in duckdb
            
            ## insert data
            # DBI::dbExecute(
            #     conn,
            #     glue::glue("CREATE TABLE {name_list$query_name} AS SELECT * FROM read_parquet('{data}')")
            # )
            # ## Get the CRS
            # get_parquet_crs(data, conn)
            # ## specify geometry column
            # ## - try to get geom column name
            # metadata_df <- DBI::dbGetQuery(conn, glue::glue("DESCRIBE {name_list$query_name}"))
            # geom_name <- metadata_df$column_name[grepl("STRUCT", metadata_df$column_type)]
            # DBI::dbExecute(conn, glue::glue("
            #     ALTER TABLE {name_list$query_name}
            #     ALTER COLUMN {.ddbs_sql_ident(geom_name)} SET DATA TYPE GEOMETRY USING ST_GeomFromWKB({.ddbs_sql_ident(geom_name)});
            # "))
        
        } else {
            ## insert files (in duckdb v1.5, ST_Read() already manages CRS)
            read_src <- paste0("ST_Read(", .ddbs_sql_string(NULL, data), ")")
            DBI::dbExecute(
                conn,
                glue::glue("CREATE TABLE {name_list$sql_name} AS SELECT * FROM {sorted_source(read_src)}")
            )
            ddbs_write_legacy_crs_comment_if_needed(
                conn,
                name_list$query_name,
                crs = input_crs
            )
        }
    }


    # 6. User feedback
    ddbs_success("Table {name_list$query_name} successfully imported", quiet = quiet)

    return(finish())

}




#' Write an SF Object to a DuckDB Database
#'
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' `ddbs_write_vector()` was renamed to \code{\link{ddbs_write_table}}.
#'
#' @inheritParams ddbs_write_table
#' @returns TRUE (invisibly) for successful import
#' @export
#' @keywords internal
ddbs_write_vector <- function(
    conn,
    data,
    name,
    overwrite = FALSE,
    temp_view = FALSE,
    sort = NULL,
    quiet = FALSE) {
    
    lifecycle::deprecate_warn(
        when    = "1.0.0",
        what    = "ddbs_write_vector()",
        with    = "ddbs_write_table()"
    )
    
    ddbs_write_table(
        conn = conn,
        data = data,
        name = name,
        overwrite = overwrite,
        temp_view = temp_view,
        sort = sort,
        quiet = quiet
    )
}


#' Give a plain lazy table duckspatial_df metadata when it has a GEOMETRY column
#'
#' Used before copying a `tbl_lazy` across connections, so the geometry keeps
#' its type and CRS. Returns `data` unchanged when it has no GEOMETRY column.
#'
#' @param data A `tbl_lazy`.
#' @param source_conn The connection `data` belongs to.
#' @keywords internal
#' @noRd
lazy_tbl_as_duckspatial_df <- function(data, source_conn) {
    desc <- tryCatch(
        DBI::dbGetQuery(
            source_conn,
            paste0("DESCRIBE ", dbplyr::sql_render(data, con = source_conn))
        ),
        error = function(e) NULL
    )
    if (is.null(desc)) return(data)
    desc <- desc[grepl("^GEOMETRY", desc$column_type), ]
    geom_col <- ddbs_describe_geometry_col(desc)
    if (is.null(geom_col)) return(data)
    as_duckspatial_df(data, conn = source_conn, geom_col = geom_col)
}
