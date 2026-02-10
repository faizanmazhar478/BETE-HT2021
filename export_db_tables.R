## Export all database tables from a schema into a named list in R
# Each element of the list is a data.frame corresponding to one table
# Access individual tables with: db_list$table_name

# --- 1. Get all table names from the schema ---
tables <- DBI::dbGetQuery(con, "
  SELECT table_name
  FROM information_schema.tables
  WHERE table_schema = 'rwe_concertai'
")$table_name

# --- 2. Read each table into a named list ---
db_list <- lapply(tables, function(tbl) {
  DBI::dbReadTable(con, DBI::Id(schema = "rwe_concertai", table = tbl))
})
names(db_list) <- tables

# Now db_list is available in your environment.
# View all table names:
names(db_list)

# Access a specific table:
# db_list$your_table_name
