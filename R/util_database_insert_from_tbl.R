# The checks and the SQL of DBTable_v9$insert_from_tbl(). The method copies
# the rows of a lazy table with one INSERT INTO ... SELECT statement, so the
# rows never reach R.

# Stop unless `x` is a lazy table, the driver is supported, the columns of
# `x` fit the table, and `x` reads the database of the table. Returns the DBI
# handle of `x`, on which the INSERT runs. Each check runs before anything is
# written.
insert_from_tbl_check <- function(x, table) {
  if (!inherits(x, "tbl_lazy")) {
    stop(
      "csdb: in insert_from_tbl(), `x` must be a lazy table (tbl_lazy), ",
      "for example from $tbl(). It got an object of class ",
      paste(class(x), collapse = "/"),
      ".",
      call. = FALSE
    )
  }
  insert_from_tbl_check_driver(table$dbconfig$driver)
  insert_from_tbl_check_columns(colnames(x), table$field_types)
  src <- dbplyr::remote_con(x)
  dst <- table$dbconnection$autoconnection
  insert_from_tbl_check_database(src, dst, table)
  return(src)
}

insert_from_tbl_stop_database <- function(table_name) {
  stop(
    "csdb: `x` does not read the same database as table ",
    table_name,
    ". insert_from_tbl() copies rows inside one database only.",
    call. = FALSE
  )
}

insert_from_tbl_check_driver <- function(driver) {
  supported <- c("SQLite", "PostgreSQL Unicode")
  if (!(length(driver) == 1 && driver %in% supported)) {
    stop(
      "csdb: insert_from_tbl() supports SQLite and PostgreSQL only. ",
      "The driver of this table is ",
      paste(driver, collapse = ""),
      ".",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The columns of `x` MUST be unique and MUST be fields of the table. A field
# that `x` lacks MUST have a declared type that contains GENERATED, in any
# case, because the database fills it.
insert_from_tbl_check_columns <- function(columns, field_types) {
  duplicated_columns <- unique(columns[duplicated(columns)])
  extra <- setdiff(columns, names(field_types))
  missing <- setdiff(names(field_types), columns)
  generated <- grepl("GENERATED", field_types[missing], ignore.case = TRUE)
  missing <- missing[!generated]
  problems <- c(
    if (length(duplicated_columns) > 0) {
      paste0("duplicated column names: ", toString(duplicated_columns))
    },
    if (length(extra) > 0) {
      paste0("has columns that the table lacks: ", toString(extra))
    },
    if (length(missing) > 0) {
      paste0("lacks these columns of the table: ", toString(missing))
    }
  )
  if (length(problems) > 0) {
    stop(
      "csdb: insert_from_tbl() refuses `x`, which ",
      paste(problems, collapse = "; "),
      ". Only a field whose type contains GENERATED MAY be absent.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# Stop unless the two DBI handles reach one database. The same handle passes.
# SQLite compares the normalised file paths, and refuses an in-memory
# database. PostgreSQL compares the identity rows of the two handles.
insert_from_tbl_check_database <- function(src, dst, table) {
  if (identical(src, dst)) {
    return(invisible(NULL))
  }
  if (identical(table$dbconfig$driver, "SQLite")) {
    if (!insert_from_tbl_same_sqlite(src, dst)) {
      insert_from_tbl_stop_database(table$table_name)
    }
    return(invisible(NULL))
  }
  return(insert_from_tbl_check_identity(
    insert_from_tbl_identity(src),
    insert_from_tbl_identity(dst),
    table$table_name
  ))
}

# The identity row of a PostgreSQL handle: database, server address and port.
# Session state such as search_path, row-level security or temporary tables
# is not part of it, because the INSERT runs on the session of `x` itself.
insert_from_tbl_identity <- function(con) {
  sql <- paste0(
    "SELECT current_database() AS db, inet_server_addr()::text AS host, ",
    "inet_server_port() AS port"
  )
  return(DBI::dbGetQuery(con, sql))
}

# Stop unless the two identity rows agree on all three values.
insert_from_tbl_check_identity <- function(src_row, dst_row, table_name) {
  columns <- c("db", "host", "port")
  if (!identical(src_row[columns], dst_row[columns])) {
    insert_from_tbl_stop_database(table_name)
  }
  return(invisible(NULL))
}

insert_from_tbl_same_sqlite <- function(src, dst) {
  if (
    !inherits(src, "SQLiteConnection") || !inherits(dst, "SQLiteConnection")
  ) {
    return(FALSE)
  }
  paths <- c(src@dbname, dst@dbname)
  if (any(paths %in% c("", ":memory:"))) {
    return(FALSE)
  }
  paths <- normalizePath(paths, winslash = "/", mustWork = FALSE)
  return(identical(paths[1], paths[2]))
}

# The name of the table in the INSERT. On SQLite it is qualified with the
# schema main. A TEMP table of the same name on the handle of `x` would
# otherwise shadow it. On PostgreSQL the csdb name already holds the schema.
insert_from_tbl_target <- function(table) {
  if (identical(table$dbconfig$driver, "SQLite")) {
    return(DBI::Id(schema = "main", table = table$table_name))
  }
  return(table$table_name_short_for_mssql_fully_specified_for_postgres)
}

# The statement INSERT INTO <table> (<columns of x>) <SELECT of x>. `con` is
# the handle of `x`, on which the statement runs.
# dbplyr::sql_escape_ident() calls DBI::dbQuoteIdentifier() on a real
# connection. It also quotes on a connection from dbplyr::simulate_postgres(),
# where DBI::dbQuoteIdentifier() has no method.
insert_from_tbl_sql <- function(con, table, x) {
  parts <- if (methods::is(table, "Id")) unname(table@name) else table
  table_text <- paste(dbplyr::sql_escape_ident(con, parts), collapse = ".")
  columns <- paste(dbplyr::sql_escape_ident(con, colnames(x)), collapse = ", ")
  return(paste0(
    "INSERT INTO ",
    table_text,
    " (",
    columns,
    ") ",
    as.character(dbplyr::sql_render(x))
  ))
}
