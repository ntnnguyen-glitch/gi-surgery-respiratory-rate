# Builds study tables from the PhysioNet csv.gz files with DuckDB.
# Patient-level tables stay in <private>/<source>.duckdb, outside the repository.

csv_reader <- function(path) {
  con <- gzfile(path, "rt"); on.exit(close(con))
  header <- utils::read.csv(con, nrows = 1, header = FALSE, check.names = FALSE, colClasses = "character")
  cols <- paste(sprintf("'%s': 'VARCHAR'", gsub("'", "''", unlist(header))), collapse = ", ")
  sprintf("read_csv('%s', columns = {%s}, auto_detect = false, header = true, delim = ',', quote = '\"', escape = '\"', parallel = false, max_line_size = 524288, buffer_size = 4194304)",
          gsub("'", "''", normalizePath(path)), cols)
}

run_sql_file <- function(con, file, root) {
  sql <- paste(readLines(file, warn = FALSE), collapse = "\n")
  sql <- gsub("--[^\n]*", "", sql)
  tokens <- unique(regmatches(sql, gregexpr("\\{\\{[^}]+\\}\\}", sql))[[1]])
  for (tk in tokens) {
    name <- gsub("[{}]", "", tk)
    sql <- gsub(tk, csv_reader(file.path(root, paste0(name, ".csv.gz"))), sql, fixed = TRUE)
  }
  for (st in strsplit(sql, ";\\s*\n")[[1]]) {
    st <- trimws(st)
    if (!nzchar(st)) next
    DBI::dbExecute(con, st)
    message(basename(file), ": ", sub("^create or replace table (\\w+).*", "\\1", substr(st, 1, 60)))
  }
}

extract_source <- function(source, root, sql_dir, private) {
  dir.create(private, showWarnings = FALSE, recursive = TRUE, mode = "0700")
  db <- file.path(private, paste0(source, ".duckdb"))
  if (file.exists(db)) file.remove(db)
  con <- DBI::dbConnect(duckdb::duckdb(), db)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, "set threads = 6")
  DBI::dbExecute(con, "set memory_limit = '14GB'")
  DBI::dbExecute(con, paste0("set temp_directory = '", file.path(private, "tmp"), "'"))
  DBI::dbExecute(con, "set preserve_insertion_order = false")
  for (f in c(paste0(source, ".sql"), "common.sql", paste0("features_", source, ".sql")))
    run_sql_file(con, file.path(sql_dir, f), root)
  invisible(db)
}
