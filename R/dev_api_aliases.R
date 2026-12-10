# Back-compatibility aliases for the developer API (unexported)
#
# The helpers below were renamed to `.ddbs_*` when they were exported as the
# developer API (see ?"duckspatial-dev-input"). These unexported aliases keep
# `duckspatial:::old_name()` calls in duckh3 and duckraster working.
#
# They are wrappers rather than `old <- new` assignments because this file is
# collated before the files that define the helpers.
#
# TODO: remove this file once duckh3 and duckraster call `duckspatial::.ddbs_*`.

normalize_spatial_input <- function(...) .ddbs_normalize_input(...) # nocov
resolve_spatial_connections <- function(...) .ddbs_resolve_conn(...) # nocov
get_query_list <- function(...) .ddbs_get_query_list(...) # nocov
get_query_name <- function(...) .ddbs_get_query_name(...) # nocov
get_geom_name <- function(...) .ddbs_get_geom_name(...) # nocov
get_mode <- function(...) .ddbs_get_mode(...) # nocov
build_geom_query <- function(...) .ddbs_sql_geom(...) # nocov
sql_ident <- function(...) .ddbs_sql_ident(...) # nocov
sql_table <- function(...) .ddbs_sql_table(...) # nocov
ddbs_quote_sql_string <- function(...) .ddbs_sql_string(...) # nocov
ddbs_handle_query <- function(...) .ddbs_handle_query(...) # nocov
create_duckdb_table <- function(...) .ddbs_create_table(...) # nocov
overwrite_table <- function(...) .ddbs_overwrite_table(...) # nocov
feedback_query <- function(...) .ddbs_feedback(...) # nocov
ddbs_temp_view_name <- function(...) .ddbs_temp_view_name(...) # nocov
ddbs_temp_table_name <- function(...) .ddbs_temp_table_name(...) # nocov
crs_equal <- function(...) .ddbs_crs_equal(...) # nocov
check_loaded_extension <- function(...) .ddbs_check_extension(...) # nocov
dbConnCheck <- function(...) .ddbs_conn_check(...) # nocov
assert_logic <- function(...) .ddbs_assert_logic(...) # nocov
assert_xy <- function(...) .ddbs_assert_xy(...) # nocov
assert_name <- function(...) .ddbs_assert_name(...) # nocov
assert_mode <- function(...) .ddbs_assert_mode(...) # nocov
assert_character_scalar <- function(...) .ddbs_assert_character_scalar(...) # nocov
assert_numeric <- function(...) .ddbs_assert_numeric(...) # nocov
assert_strict_positive_numeric <- function(...) .ddbs_assert_strict_positive_numeric(...) # nocov
assert_positive_numeric <- function(...) .ddbs_assert_positive_numeric(...) # nocov
assert_integer_scalar <- function(...) .ddbs_assert_integer_scalar(...) # nocov
assert_numeric_interval <- function(...) .ddbs_assert_numeric_interval(...) # nocov
assert_conn_character <- function(...) .ddbs_assert_conn_character(...) # nocov
assert_conn_x_name <- function(...) .ddbs_assert_conn_x_name(...) # nocov
assert_geometry_column <- function(...) .ddbs_assert_geometry_column(...) # nocov
assert_col_exists <- function(...) .ddbs_assert_col_exists(...) # nocov
assert_geom_type <- function(...) .ddbs_assert_geom_type(...) # nocov
