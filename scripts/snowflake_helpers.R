# snowflake_helpers.R - a tiny Snowflake connection layer built on DBI + odbc.
#
# Every benchmark script sources this file. It gives them three functions:
#   connect_snowflake(...)   open a connection
#   query_snowflake(sql, custom_connection = con)   run SQL, get a data frame back
#   disconnect_snowflake(con)
#
# Needs the Snowflake ODBC driver installed on your computer, and these
# environment variables (put them in .Renviron, which is gitignored):
#   SNOWFLAKE_SERVER     e.g. myaccount.eu-central-1.snowflakecomputing.com
#   SNOWFLAKE_USER
#   SNOWFLAKE_PASSWORD
#   SNOWFLAKE_DATABASE
#   SNOWFLAKE_WAREHOUSE
#   SNOWFLAKE_ROLE
# Optional: SNOWFLAKE_DRIVER (default "Snowflake")

connect_snowflake <- function(server = Sys.getenv("SNOWFLAKE_SERVER"),
                              user = Sys.getenv("SNOWFLAKE_USER"),
                              password = Sys.getenv("SNOWFLAKE_PASSWORD"),
                              db = Sys.getenv("SNOWFLAKE_DATABASE"),
                              warehouse = Sys.getenv("SNOWFLAKE_WAREHOUSE"),
                              role = Sys.getenv("SNOWFLAKE_ROLE"),
                              schema = NULL) {
  if (!nzchar(user) || !nzchar(server)) {
    stop("Snowflake login details are missing. Set SNOWFLAKE_SERVER, SNOWFLAKE_USER, ",
         "SNOWFLAKE_PASSWORD, SNOWFLAKE_DATABASE, SNOWFLAKE_WAREHOUSE and SNOWFLAKE_ROLE in .Renviron.",
         call. = FALSE)
  }
  args <- list(
    odbc::odbc(),
    driver    = Sys.getenv("SNOWFLAKE_DRIVER", "Snowflake"),
    server    = server,
    uid       = user,
    pwd       = password,
    database  = db,
    warehouse = warehouse,
    role      = role
  )
  if (!is.null(schema)) args$schema <- schema
  do.call(DBI::dbConnect, args)
}

query_snowflake <- function(sql, custom_connection, return_tibble = TRUE) {
  out <- DBI::dbGetQuery(custom_connection, sql)
  if (isTRUE(return_tibble) && requireNamespace("tibble", quietly = TRUE)) {
    out <- tibble::as_tibble(out)
  }
  out
}

disconnect_snowflake <- function(con) {
  DBI::dbDisconnect(con)
}
