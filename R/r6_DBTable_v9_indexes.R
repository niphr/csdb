# The DBTable_v9 methods that create, drop and check indexes. The class is in
# r6_DBTable_v9.R, which R sources before this file.

#' @description
#' Adds indexes to the database table from `self$indexes`. Creates each
#' index in `self$indexes` exactly once, even when the table does not
#' exist yet and this call is what creates it.
#'
#' The names in `self$indexes` are logical names. Each index reaches the
#' database under a physical name. That name carries the table identity.
#' Two tables in one schema that declare the same logical name therefore
#' ask for different index names.
#'
#' After each create, the method reads the catalogue. It raises when the
#' index is absent from this table, and when the index covers columns
#' other than the declared ones.
#'
#' That check is defined for SQLite and for PostgreSQL, and for no other
#' backend. On any other backend the method creates each index and does
#' NOT verify it.
DBTable_v9$set(
  "public",
  "add_indexes",
  function() {
    # The guard is load-bearing, not defensive. lazy_creation_of_table()
    # below calls create_table(), and create_table() ends by calling this
    # same method. On a table that does not exist yet the inner call added
    # every index, then the outer call resumed and added every index again.
    # Two declared indexes produced four attempts.
    #
    # `CREATE INDEX IF NOT EXISTS` made the second round a silent no-op on
    # PostgreSQL and on SQLite. On the default backend the try() inside
    # add_index() swallowed the duplicate-name error. That try() is gone
    # from 2026.8.16, so the second round is now a real failure.
    #
    # The guard lets the OUTER call do the work. The inner call returns at
    # once, and the outer call adds the indexes after create_table() has
    # returned, so the table is present.
    if (private$adding_indexes) {
      return(invisible(NULL))
    }
    private$adding_indexes <- TRUE
    # on.exit, not a plain assignment at the end. add_index() can now raise,
    # and a flag left TRUE would make every later call a silent no-op.
    on.exit(private$adding_indexes <- FALSE, add = TRUE)

    private$lazy_creation_of_table()
    for (i in names(self$indexes)) {
      private$add_declared_index(i)
    }
    return(invisible(NULL))
  }
)

#' @description
#' Drops all indexes from the database table.
#'
#' The method drops the physical name that `add_indexes()` created, for
#' every logical name in `self$indexes`. An index that a legacy release
#' created under the logical name is not dropped here.
DBTable_v9$set(
  "public",
  "drop_indexes",
  function() {
    private$lazy_creation_of_table()
    for (i in names(self$indexes)) {
      message(glue::glue("Dropping index {i}"))
      # The DBI::Id field, not the _text field beside it. drop_index() reads
      # the schema out of this argument, and the text form cannot carry the
      # boundary between the schema and the table name. See
      # index_table_identity() in util_database.R.
      drop_index(
        connection = self$dbconnection$autoconnection,
        table = self$table_name_short_for_mssql_fully_specified_for_postgres,
        index = private$physical_index_name(i)
      )
    }
    return(invisible(NULL))
  }
)

#' @description
#' Confirms that the database holds every index declared in
#' `self$indexes`, on this table, with the declared columns in the
#' declared order.
#'
#' The method never drops an index to reconcile. It takes one of four
#' actions per declared index:
#'
#' \itemize{
#'   \item present with the declared columns: nothing.
#'   \item absent: add it.
#'   \item present with other columns: raise.
#'   \item any index csdb did not name: ignore it.
#' }
#'
#' The method reads an index definition on SQLite and on PostgreSQL only.
#' On any other backend it checks the name alone, so it cannot see a
#' change of columns.
DBTable_v9$set(
  "public",
  "confirm_indexes",
  function() {
    private$lazy_creation_of_table()
    for (i in names(self$indexes)) {
      private$confirm_declared_index(i)
    }
    return(invisible(NULL))
  }
)

# Create one declared index, then read the catalogue back.
#
# `CREATE INDEX IF NOT EXISTS` returning without an error says nothing
# about which table now holds the name. It says nothing about the columns
# either. Read the catalogue instead.
DBTable_v9$set(
  "private",
  "add_declared_index",
  function(i) {
    physical <- private$physical_index_name(i)
    message(glue::glue("Adding index {i}"))

    # The DBI::Id field, and not the _text field beside it. Every add_index
    # method quotes this argument itself from 2026.8.16, and quoting needs
    # the boundary between the schema and the table name. Pre-quoted text
    # would be quoted a second time.
    add_index(
      connection = self$dbconnection$autoconnection,
      table = self$table_name_short_for_mssql_fully_specified_for_postgres,
      index = physical,
      keys = self$indexes[[i]]
    )

    columns <- private$read_index_columns(physical)
    if (is.null(columns)) {
      # Column verification is defined for SQLite and for PostgreSQL, and
      # for no other backend. NULL says this backend has no catalogue
      # reader, so nothing was measured. The index is created and is NOT
      # verified. Raising here instead would break every create on SQL
      # Server and on MySQL, which no test in this package covers.
      return(invisible(NULL))
    }
    if (length(columns) == 0L) {
      stop(glue::glue(
        "Index {i} is not on table {self$table_name} after creating it. ",
        "Its name there is {physical}. The statement raised nothing and ",
        "the catalogue holds no such index on this table."
      ))
    }
    if (!private$index_columns_match(columns, i)) {
      stop(glue::glue(
        "Index {i} on table {self$table_name} covers ",
        "{paste0(columns, collapse = ', ')}. ",
        "The code declares {paste0(self$indexes[[i]], collapse = ', ')}. ",
        "Its name there is {physical}."
      ))
    }
    return(invisible(NULL))
  }
)

# Reconcile one declared index without dropping anything.
DBTable_v9$set(
  "private",
  "confirm_declared_index",
  function(i) {
    physical <- private$physical_index_name(i)
    columns <- private$read_index_columns(physical)

    if (is.null(columns)) {
      # This backend has no catalogue reader, so fall back to existence by
      # name. Every backend answers that, and no backend answers the
      # columns unless it is SQLite or PostgreSQL.
      present <- physical %in%
        get_indexes(
          connection = self$dbconnection$autoconnection,
          table = self$table_name_short_for_mssql_fully_specified_for_postgres_text
        )
      if (!present) {
        private$add_declared_index(i)
      }
      return(invisible(NULL))
    }

    if (length(columns) == 0L) {
      private$add_declared_index(i)
      return(invisible(NULL))
    }

    if (!private$index_columns_match(columns, i)) {
      stop(glue::glue(
        "Index {i} on table {self$table_name} covers ",
        "{paste0(columns, collapse = ', ')}. ",
        "The code declares {paste0(self$indexes[[i]], collapse = ', ')}. ",
        "Its name there is {physical}. ",
        "Drop that index and call add_indexes(), or change the ",
        "declaration to match. confirm_indexes() does not drop an index."
      ))
    }
    return(invisible(NULL))
  }
)
