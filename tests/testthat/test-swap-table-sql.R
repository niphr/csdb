# swap_table_sql() renders the statements that move a shadow table onto its
# live name. Block (a) and block (d) read the PostgreSQL text on DBI::ANSI(),
# with objects built without a server. Block (b) runs the SQLite statements in
# one transaction. Block (c) checks that two different definitions stop.

swap_pg_dbconfig <- function(schema = "public", db = "db") {
  return(list(
    driver = "PostgreSQL Unicode",
    server = "localhost",
    port = 5432,
    db = db,
    schema = schema,
    user = "user",
    password = "password",
    trusted_connection = NULL,
    sslmode = NULL,
    role_create_table = NULL
  ))
}

swap_fields <- c(id = "INTEGER", x = "TEXT", y = "INTEGER")
swap_indexes <- list(ind1 = "x", ind2 = c("x", "y"))

swap_pg_table <- function(
  table_name,
  schema = "public",
  db = "db",
  field_types = swap_fields,
  keys = "id",
  indexes = swap_indexes
) {
  return(DBTable_v9$new(
    dbconfig = swap_pg_dbconfig(schema = schema, db = db),
    table_name = table_name,
    field_types = field_types,
    keys = keys,
    indexes = indexes
  ))
}

# The derived names, from the identities that DBTable_v9 passes: a DBI::Id for
# an index, and the "schema.table" text for the primary key.
swap_pg_ix <- function(table_name, index) {
  return(index_physical_name(
    table = DBI::Id(schema = "public", table = table_name),
    index = index
  ))
}

swap_pg_pk <- function(table_name) {
  return(pk_physical_name(table = paste0("public.", table_name)))
}

test_that("(a) PostgreSQL text renames the table, each index and the key", {
  live <- swap_pg_table("live")
  shadow <- swap_pg_table("live_cs9swp")

  expect_identical(
    swap_table_sql(DBI::ANSI(), live, shadow),
    c(
      'DROP TABLE IF EXISTS "public"."live"',
      'ALTER TABLE "public"."live_cs9swp" RENAME TO "live"',
      paste0(
        'ALTER INDEX "public"."',
        swap_pg_ix("live_cs9swp", "ind1"),
        '" RENAME TO "',
        swap_pg_ix("live", "ind1"),
        '"'
      ),
      paste0(
        'ALTER INDEX "public"."',
        swap_pg_ix("live_cs9swp", "ind2"),
        '" RENAME TO "',
        swap_pg_ix("live", "ind2"),
        '"'
      ),
      paste0(
        'ALTER TABLE "public"."live" RENAME CONSTRAINT "',
        swap_pg_pk("live_cs9swp"),
        '" TO "',
        swap_pg_pk("live"),
        '"'
      )
    )
  )
})

test_that("(d) PostgreSQL text has no constraint line when no key is declared", {
  live <- swap_pg_table("live", keys = NULL)
  shadow <- swap_pg_table("live_cs9swp", keys = NULL)

  expect_identical(
    swap_table_sql(DBI::ANSI(), live, shadow),
    c(
      'DROP TABLE IF EXISTS "public"."live"',
      'ALTER TABLE "public"."live_cs9swp" RENAME TO "live"',
      paste0(
        'ALTER INDEX "public"."',
        swap_pg_ix("live_cs9swp", "ind1"),
        '" RENAME TO "',
        swap_pg_ix("live", "ind1"),
        '"'
      ),
      paste0(
        'ALTER INDEX "public"."',
        swap_pg_ix("live_cs9swp", "ind2"),
        '" RENAME TO "',
        swap_pg_ix("live", "ind2"),
        '"'
      )
    )
  )
})

test_that("(b) SQLite statements in one transaction move the shadow onto live", {
  cfg <- sqlite_dbconfig()
  conn <- sqlite_connection(cfg)
  withr::defer(conn$disconnect())
  sqlite_table <- function(table_name) {
    return(DBTable_v9$new(
      dbconfig = cfg,
      table_name = table_name,
      field_types = swap_fields,
      keys = "id",
      indexes = list(ind1 = "x"),
      dbconnection = conn
    ))
  }
  live <- sqlite_table("live")
  shadow <- sqlite_table("live_cs9swp")
  suppressMessages(live$insert_data(data.table::data.table(
    id = 1L,
    x = "old",
    y = 1L
  )))
  shadow_rows <- data.frame(id = 1:3, x = c("a", "b", "c"), y = 4:6)
  suppressMessages(shadow$insert_data(data.table::as.data.table(shadow_rows)))

  con <- conn$autoconnection
  statements <- swap_table_sql(con, live, shadow)
  DBI::dbWithTransaction(con, {
    for (s in statements) {
      DBI::dbExecute(con, s)
    }
  })

  index_names <- function() {
    return(
      DBI::dbGetQuery(
        con,
        "SELECT name FROM sqlite_master WHERE type = 'index' ORDER BY name"
      )$name
    )
  }
  live_ix <- index_physical_name(
    table = DBI::Id(table = "live"),
    index = "ind1"
  )
  expect_true(live_ix %in% index_names())
  all_names <- DBI::dbGetQuery(con, "SELECT name FROM sqlite_master")$name
  expect_false(any(grepl("cs9swp", all_names, fixed = TRUE)))
  expect_false(DBI::dbExistsTable(con, "live_cs9swp"))

  got <- DBI::dbGetQuery(con, 'SELECT id, x, y FROM "live" ORDER BY id')
  expect_identical(got, shadow_rows)

  before <- index_names()
  fresh <- sqlite_table("live")
  fresh$create_table()
  expect_identical(index_names(), before)
})

test_that("(c) a different field_types, keys, indexes or schema stops", {
  live <- swap_pg_table("live")
  cases <- list(
    field_types = swap_pg_table(
      "live_cs9swp",
      field_types = c(id = "INTEGER", x = "TEXT", y = "TEXT")
    ),
    keys = swap_pg_table("live_cs9swp", keys = c("id", "x")),
    indexes = swap_pg_table("live_cs9swp", indexes = list(ind1 = "y")),
    schema = swap_pg_table("live_cs9swp", schema = "other")
  )
  for (what in names(cases)) {
    expect_error(
      swap_table_sql(DBI::ANSI(), live, cases[[what]]),
      paste0("differ in ", what),
      class = "simpleError"
    )
  }
})

test_that("(c) the other pairs that cannot swap stop", {
  live <- swap_pg_table("live")
  expect_error(
    swap_table_sql(DBI::ANSI(), live, swap_pg_table("live")),
    "same table name"
  )
  expect_error(
    swap_table_sql(DBI::ANSI(), live, swap_pg_table("live_cs9swp", db = "b")),
    "differ in database"
  )
  expect_error(
    swap_table_sql(DBI::ANSI(), live, list()),
    "must both be DBTable_v9"
  )
  mssql_cfg <- swap_pg_dbconfig()
  mssql_cfg$driver <- "ODBC Driver 17 for SQL Server"
  mssql_table <- function(table_name) {
    return(DBTable_v9$new(
      dbconfig = mssql_cfg,
      table_name = table_name,
      field_types = swap_fields,
      keys = "id"
    ))
  }
  expect_error(
    swap_table_sql(DBI::ANSI(), mssql_table("live"), mssql_table("live_new")),
    "supports SQLite and PostgreSQL only"
  )
})
