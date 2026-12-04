# DBTable_v9$insert_from_tbl() copies the rows of a lazy table into a csdb
# table with one INSERT INTO ... SELECT statement. Every database here is a
# SQLite file from helper-sqlite.R. Test 8 renders the PostgreSQL statement
# on a simulated connection, because no PostgreSQL server is available.
#
# The labels carry the test numbers of the plan contract, "test 1" to
# "test 10". Tests 9 and 10 are the session repairs of the review.

ift_source_types <- c(id = "INTEGER", a = "TEXT", v = "DOUBLE")
ift_target_types <- c(id = "INTEGER", b = "TEXT", v = "DOUBLE")

ift_table <- function(dbconfig, name, field_types, dbconnection) {
  return(DBTable_v9$new(
    dbconfig = dbconfig,
    table_name = name,
    field_types = field_types,
    keys = "id",
    dbconnection = dbconnection
  ))
}

ift_rows <- function(n, prefix) {
  return(data.table::data.table(
    id = seq_len(n),
    a = paste0(prefix, seq_len(n)),
    v = seq_len(n) / 2
  ))
}

# The rows of a csdb table, ordered by id.
ift_read <- function(tab) {
  d <- as.data.frame(dplyr::collect(tab$tbl()))
  return(d[order(d$id), , drop = FALSE])
}

# The lazy table that every copy test uses: 4 of the 10 rows, with `a`
# renamed to `b`.
ift_lazy <- function(source) {
  return(
    source$tbl() |>
      dplyr::filter(id <= 4) |>
      dplyr::select(v, b = a, id)
  )
}

test_that("test 1: a filtered, renamed copy inserts 4 rows and returns 4", {
  cfg <- sqlite_dbconfig()
  conn <- sqlite_connection(cfg)
  withr::defer(conn$disconnect())
  source <- ift_table(cfg, "src", ift_source_types, conn)
  target <- ift_table(cfg, "dst", ift_target_types, conn)
  suppressMessages(source$insert_data(ift_rows(10, "s")))

  res <- withVisible(target$insert_from_tbl(ift_lazy(source)))

  expect_false(res$visible)
  expect_equal(res$value, 4)
  got <- ift_read(target)
  expect_equal(got$id, 1:4)
  expect_equal(got$b, paste0("s", 1:4))
  expect_equal(got$v, (1:4) / 2)
})

test_that("test 2: a missing ordinary column stops, and nothing is written", {
  cfg <- sqlite_dbconfig()
  conn <- sqlite_connection(cfg)
  withr::defer(conn$disconnect())
  source <- ift_table(cfg, "src", ift_source_types, conn)
  target <- ift_table(cfg, "dst", ift_target_types, conn)
  suppressMessages(source$insert_data(ift_rows(10, "s")))
  x <- source$tbl() |> dplyr::select(id, b = a)

  expect_error(
    target$insert_from_tbl(x),
    "lacks these columns of the table: v"
  )
  expect_equal(nrow(ift_read(target)), 0)
})

test_that("test 3: a GENERATED field may be absent (helper unit test, SQLite refuses the type)", {
  # csdb's create_table() on SQLite refuses a GENERATED field type, so the
  # rule is tested on the helper. This expectation pins that refusal.
  cfg <- sqlite_dbconfig()
  conn <- sqlite_connection(cfg)
  withr::defer(conn$disconnect())
  generated <- ift_table(
    cfg,
    "gen",
    c(id = "INTEGER", g = "INTEGER GENERATED ALWAYS AS (1) VIRTUAL"),
    conn
  )
  expect_error(generated$create_table(), "SQLite does not support")

  types <- c(
    id = "INTEGER",
    b = "TEXT",
    cs9_stg_id = "INTEGER generated always as identity"
  )
  expect_invisible(insert_from_tbl_check_columns(c("b", "id"), types))
  expect_error(
    insert_from_tbl_check_columns("id", types),
    "lacks these columns of the table: b"
  )
  expect_error(
    insert_from_tbl_check_columns(c("id", "b", "z"), types),
    "has columns that the table lacks: z"
  )
  expect_error(
    insert_from_tbl_check_columns(c("id", "b", "b"), types),
    "duplicated column names: b"
  )
})

test_that("test 4: a source in another SQLite file stops, even with a same-named table", {
  cfg <- sqlite_dbconfig()
  conn <- sqlite_connection(cfg)
  withr::defer(conn$disconnect())
  cfg_other <- sqlite_dbconfig()
  conn_other <- sqlite_connection(cfg_other)
  withr::defer(conn_other$disconnect())

  # The target's file also has a table "src", with other rows. The source's
  # file also has a table "dst". The INSERT runs on the source's connection,
  # so without the same-database check it writes the source file's "dst"
  # and succeeds.
  decoy <- ift_table(cfg, "src", ift_source_types, conn)
  suppressMessages(decoy$insert_data(ift_rows(10, "d")))
  source <- ift_table(cfg_other, "src", ift_source_types, conn_other)
  suppressMessages(source$insert_data(ift_rows(10, "o")))
  decoy_target <- ift_table(cfg_other, "dst", ift_target_types, conn_other)
  expect_equal(nrow(ift_read(decoy_target)), 0)
  target <- ift_table(cfg, "dst", ift_target_types, conn)

  expect_error(
    target$insert_from_tbl(ift_lazy(source)),
    "does not read the same database"
  )
  expect_equal(nrow(ift_read(target)), 0)
  expect_equal(nrow(ift_read(decoy_target)), 0)
})

test_that("test 5: a data.frame instead of a lazy table stops", {
  cfg <- sqlite_dbconfig()
  conn <- sqlite_connection(cfg)
  withr::defer(conn$disconnect())
  target <- ift_table(cfg, "dst", ift_target_types, conn)

  expect_error(
    target$insert_from_tbl(data.frame(id = 1L, b = "x", v = 1)),
    "must be a lazy table"
  )
  expect_equal(nrow(ift_read(target)), 0)
})

test_that("test 6: a SQL Server target stops with the SQLite-and-PostgreSQL-only message", {
  cfg <- sqlite_dbconfig()
  conn <- sqlite_connection(cfg)
  withr::defer(conn$disconnect())
  source <- ift_table(cfg, "src", ift_source_types, conn)
  suppressMessages(source$insert_data(ift_rows(10, "s")))
  target <- ift_table(cfg, "dst", ift_target_types, conn)
  # The driver field is mocked. The table still runs on the shared SQLite
  # connection, so only the driver rule can stop the copy.
  target$dbconfig$driver <- "ODBC Driver 17 for SQL Server"

  expect_error(
    target$insert_from_tbl(ift_lazy(source)),
    "supports SQLite and PostgreSQL only"
  )
  target$dbconfig$driver <- "SQLite"
  expect_equal(nrow(ift_read(target)), 0)
})

test_that("test 7: one SQLite file through two connections copies the rows", {
  cfg <- sqlite_dbconfig()
  conn_source <- sqlite_connection(cfg)
  withr::defer(conn_source$disconnect())
  conn_target <- sqlite_connection(cfg)
  withr::defer(conn_target$disconnect())
  source <- ift_table(cfg, "src", ift_source_types, conn_source)
  suppressMessages(source$insert_data(ift_rows(10, "s")))
  target <- ift_table(cfg, "dst", ift_target_types, conn_target)
  x <- ift_lazy(source)

  expect_false(identical(
    dbplyr::remote_con(x),
    target$dbconnection$autoconnection
  ))
  expect_equal(target$insert_from_tbl(x), 4)
  expect_equal(ift_read(target)$b, paste0("s", 1:4))
})

test_that("test 8: the PostgreSQL statement quotes schema, table and columns; identity rows must agree", {
  con <- dbplyr::simulate_postgres()
  x <- dbplyr::lazy_frame(a = 1, b = 2, con = con) |>
    dplyr::filter(a > 0)

  sql <- insert_from_tbl_sql(
    con,
    DBI::Id(schema = "schema", table = "tab"),
    x
  )

  expect_match(sql, '^INSERT INTO "schema"\\."tab" \\("a", "b"\\) SELECT ')
  expect_identical(
    sql,
    paste0(
      'INSERT INTO "schema"."tab" ("a", "b") ',
      as.character(dbplyr::sql_render(x))
    )
  )

  # The PostgreSQL identity rows of two handles MUST agree on database,
  # server address and port.
  src_row <- data.frame(db = "surveillance", host = "10.0.0.5/32", port = 5432L)
  dst_row <- src_row
  dst_row$port <- 5433L
  expect_error(
    insert_from_tbl_check_identity(src_row, dst_row, "tab"),
    "does not read the same database as table tab"
  )
  expect_null(insert_from_tbl_check_identity(src_row, src_row, "tab"))
})

test_that("test 9: the copy runs on the session of x, not on a TEMP table of the target", {
  # Two handles on one SQLite file. The main table s holds rows A. The target
  # handle creates TEMP TABLE s with rows B, which only that handle sees and
  # which shadows main.s in its unqualified queries.
  cfg <- sqlite_dbconfig()
  conn_source <- sqlite_connection(cfg)
  withr::defer(conn_source$disconnect())
  conn_target <- sqlite_connection(cfg)
  withr::defer(conn_target$disconnect())
  src_handle <- conn_source$autoconnection
  dst_handle <- conn_target$autoconnection
  DBI::dbWriteTable(
    src_handle,
    "s",
    data.frame(id = 1:3, b = paste0("A", 1:3), v = c(1, 2, 3))
  )
  DBI::dbExecute(dst_handle, "CREATE TEMP TABLE s (id INTEGER, b TEXT, v REAL)")
  DBI::dbAppendTable(
    dst_handle,
    "s",
    data.frame(id = 1:3, b = paste0("B", 1:3), v = c(4, 5, 6))
  )
  target <- ift_table(cfg, "dst", ift_target_types, conn_target)
  x <- dplyr::tbl(src_handle, "s")

  expect_equal(target$insert_from_tbl(x), 3)
  expect_equal(ift_read(target)$b, paste0("A", 1:3))
})

test_that("test 10: a TEMP table named like the target on the source handle gets no rows", {
  # Two handles on one SQLite file. The source handle creates TEMP TABLE dst,
  # which shadows main.dst in the unqualified queries of that handle.
  cfg <- sqlite_dbconfig()
  conn_source <- sqlite_connection(cfg)
  withr::defer(conn_source$disconnect())
  conn_target <- sqlite_connection(cfg)
  withr::defer(conn_target$disconnect())
  source <- ift_table(cfg, "src", ift_source_types, conn_source)
  suppressMessages(source$insert_data(ift_rows(10, "s")))
  src_handle <- conn_source$autoconnection
  DBI::dbExecute(
    src_handle,
    "CREATE TEMP TABLE dst (id INTEGER, b TEXT, v REAL)"
  )
  target <- ift_table(cfg, "dst", ift_target_types, conn_target)

  expect_equal(target$insert_from_tbl(ift_lazy(source)), 4)
  expect_equal(ift_read(target)$b, paste0("s", 1:4))
  expect_equal(
    DBI::dbGetQuery(src_handle, "SELECT COUNT(*) AS n FROM temp.dst")$n,
    0
  )
})
