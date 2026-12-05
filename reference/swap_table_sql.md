# The SQL that moves a shadow table onto the name of a live table

`swap_table_sql()` returns the statements that drop the live table and
give its name to the shadow table. The statements also rename each index
and the primary key of the shadow to the names that csdb derives for the
live table.

## Usage

``` r
swap_table_sql(connection, table, shadow)
```

## Arguments

- connection:

  A DBI connection, used only to quote identifiers.

- table:

  The live table, a
  [`DBTable_v9`](https://niphr.github.io/csdb/reference/DBTable_v9.md).

- shadow:

  The shadow table, a
  [`DBTable_v9`](https://niphr.github.io/csdb/reference/DBTable_v9.md)
  that holds the new rows.

## Value

A character vector of SQL statements.

## Details

The function executes nothing. The caller MUST run the statements in
order and in one transaction. The connection only quotes identifiers, so
[`DBI::ANSI()`](https://dbi.r-dbi.org/reference/ANSI.html) renders the
PostgreSQL text without a server.

The two tables MUST have the same driver, database and schema, identical
`field_types`, `keys` and `indexes`, and different table names. The
function supports SQLite and PostgreSQL only.

On PostgreSQL the statements rename each index and the primary key
constraint. SQLite has no statement that renames an index, so the
statements drop each index of the shadow and create it under the live
name.

The first statement drops the live table, and its grants with it. A
column grant or a row security policy on the live table does not carry
over to the shadow.

## Examples

``` r
fields <- c(id = "INTEGER", x = "TEXT")
cfg <- list(driver = "PostgreSQL Unicode", db = "db", schema = "public")
live <- DBTable_v9$new(cfg, "live", fields, keys = "id", indexes = list(ind1 = "x"))
shadow <- DBTable_v9$new(cfg, "live_new", fields, keys = "id", indexes = list(ind1 = "x"))
swap_table_sql(DBI::ANSI(), live, shadow)
#> [1] "DROP TABLE IF EXISTS \"public\".\"live\""                                                                                              
#> [2] "ALTER TABLE \"public\".\"live_new\" RENAME TO \"live\""                                                                                
#> [3] "ALTER INDEX \"public\".\"ix_public_live_new_ind1_d036e465adea59be\" RENAME TO \"ix_public_live_ind1_2497a24f081b5c43\""                
#> [4] "ALTER TABLE \"public\".\"live\" RENAME CONSTRAINT \"pk_public_live_new_pk_b18015b3fc8258a8\" TO \"pk_public_live_pk_0e75ea04ce525155\""
```
