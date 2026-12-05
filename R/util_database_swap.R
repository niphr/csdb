#' The SQL that moves a shadow table onto the name of a live table
#'
#' @description
#' \code{swap_table_sql()} returns the statements that drop the live table and give its name to the shadow table.
#' The statements also rename each index and the primary key of the shadow to the names that csdb derives for the live table.
#'
#' @details
#' The function executes nothing. The caller MUST run the statements in order and in one transaction.
#' The connection only quotes identifiers, so \code{DBI::ANSI()} renders the PostgreSQL text without a server.
#'
#' The two tables MUST have the same driver, database and schema, identical \code{field_types}, \code{keys} and \code{indexes}, and different table names.
#' The function supports SQLite and PostgreSQL only.
#'
#' On PostgreSQL the statements rename each index and the primary key constraint.
#' SQLite has no statement that renames an index, so the statements drop each index of the shadow and create it under the live name.
#'
#' The first statement drops the live table, and its grants with it.
#' A column grant or a row security policy on the live table does not carry over to the shadow.
#'
#' @param connection A DBI connection, used only to quote identifiers.
#' @param table The live table, a \code{\link{DBTable_v9}}.
#' @param shadow The shadow table, a \code{\link{DBTable_v9}} that holds the new rows.
#' @return A character vector of SQL statements.
#' @examples
#' fields <- c(id = "INTEGER", x = "TEXT")
#' cfg <- list(driver = "PostgreSQL Unicode", db = "db", schema = "public")
#' live <- DBTable_v9$new(cfg, "live", fields, keys = "id", indexes = list(ind1 = "x"))
#' shadow <- DBTable_v9$new(cfg, "live_new", fields, keys = "id", indexes = list(ind1 = "x"))
#' swap_table_sql(DBI::ANSI(), live, shadow)
#' @export
swap_table_sql <- function(connection, table, shadow) {
  swap_table_sql_check(table, shadow)
  if (identical(table$dbconfig$driver, "SQLite")) {
    return(swap_table_sql_sqlite(connection, table, shadow))
  }
  return(swap_table_sql_postgres(connection, table, shadow))
}

# Stop unless `table` and `shadow` can swap. Every check runs before any SQL
# is built.
swap_table_sql_check <- function(table, shadow) {
  if (!inherits(table, "DBTable_v9") || !inherits(shadow, "DBTable_v9")) {
    stop(
      "csdb: in swap_table_sql(), `table` and `shadow` must both be ",
      "DBTable_v9 objects.",
      call. = FALSE
    )
  }
  driver <- table$dbconfig$driver
  supported <- c("SQLite", "PostgreSQL Unicode")
  if (!(length(driver) == 1 && driver %in% supported)) {
    stop(
      "csdb: swap_table_sql() supports SQLite and PostgreSQL only. ",
      "The driver of this table is ",
      paste(driver, collapse = ""),
      ".",
      call. = FALSE
    )
  }
  pairs <- list(
    driver = list(table$dbconfig$driver, shadow$dbconfig$driver),
    database = list(table$dbconfig$db, shadow$dbconfig$db),
    schema = list(table$dbconfig$schema, shadow$dbconfig$schema),
    field_types = list(table$field_types, shadow$field_types),
    keys = list(table$keys, shadow$keys),
    indexes = list(table$indexes, shadow$indexes)
  )
  for (what in names(pairs)) {
    if (!identical(pairs[[what]][[1]], pairs[[what]][[2]])) {
      stop(
        "csdb: in swap_table_sql(), the tables ",
        table$table_name,
        " and ",
        shadow$table_name,
        " differ in ",
        what,
        ".",
        call. = FALSE
      )
    }
  }
  if (identical(table$table_name, shadow$table_name)) {
    stop(
      "csdb: in swap_table_sql(), `table` and `shadow` have the same table ",
      "name, ",
      table$table_name,
      ".",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# PostgreSQL. An index name is unique per schema, so the old name is qualified
# by the schema and the new name is bare. The index names use the DBI::Id
# identity and the key name uses the _text identity, as DBTable_v9 does.
swap_table_sql_postgres <- function(connection, table, shadow) {
  q <- function(x) {
    return(as.character(DBI::dbQuoteIdentifier(connection, x)))
  }
  schema <- table$dbconfig$schema
  live_id <- table$table_name_short_for_mssql_fully_specified_for_postgres
  shadow_id <- shadow$table_name_short_for_mssql_fully_specified_for_postgres
  statements <- c(
    paste0("DROP TABLE IF EXISTS ", q(live_id)),
    paste0("ALTER TABLE ", q(shadow_id), " RENAME TO ", q(table$table_name))
  )
  for (k in names(table$indexes)) {
    statements <- c(
      statements,
      paste0(
        "ALTER INDEX ",
        q(DBI::Id(
          schema = schema,
          table = index_physical_name(table = shadow_id, index = k)
        )),
        " RENAME TO ",
        q(index_physical_name(table = live_id, index = k))
      )
    )
  }
  if (length(table$keys) > 0) {
    shadow_text <- shadow$table_name_short_for_mssql_fully_specified_for_postgres_text
    live_text <- table$table_name_short_for_mssql_fully_specified_for_postgres_text
    statements <- c(
      statements,
      paste0(
        "ALTER TABLE ",
        q(live_id),
        " RENAME CONSTRAINT ",
        q(pk_physical_name(table = shadow_text)),
        " TO ",
        q(pk_physical_name(table = live_text))
      )
    )
  }
  return(statements)
}

# SQLite. The primary key is inline in CREATE TABLE and has no name, and
# SQLite cannot rename an index. Each index is dropped and created again under
# the live name.
swap_table_sql_sqlite <- function(connection, table, shadow) {
  q <- function(x) {
    return(as.character(DBI::dbQuoteIdentifier(connection, x)))
  }
  live_id <- table$table_name_short_for_mssql_fully_specified_for_postgres
  shadow_id <- shadow$table_name_short_for_mssql_fully_specified_for_postgres
  statements <- c(
    paste0("DROP TABLE IF EXISTS ", q(table$table_name)),
    paste0(
      "ALTER TABLE ",
      q(shadow$table_name),
      " RENAME TO ",
      q(table$table_name)
    )
  )
  for (k in names(table$indexes)) {
    statements <- c(
      statements,
      paste0(
        "DROP INDEX IF EXISTS ",
        q(index_physical_name(table = shadow_id, index = k))
      ),
      paste0(
        "CREATE INDEX ",
        q(index_physical_name(table = live_id, index = k)),
        " ON ",
        q(table$table_name),
        " (",
        paste0(q(table$indexes[[k]]), collapse = ", "),
        ")"
      )
    )
  }
  return(statements)
}
