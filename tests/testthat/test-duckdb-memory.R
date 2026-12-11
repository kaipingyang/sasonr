test_that("the DuckDB memory limit is bounded and can be set by an option", {
  expect_equal(sql_duck_memory_limit(NULL, 30e9), "4000000000B")
  expect_equal(sql_duck_memory_limit(NULL, 8e9), "2000000000B")
  expect_equal(sql_duck_memory_limit(NULL, Inf), "4000000000B")
  expect_equal(sql_duck_memory_limit(1e9, 30e9), "1000000000B")
  expect_equal(sql_duck_memory_limit("2GB", 30e9), "2GB")
  expect_error(sql_duck_memory_limit("lots", 30e9), "sasonr.duckdb_memory_limit")
})

test_that("the DuckDB database applies the memory limit and a spill directory", {
  con <- DBI::dbConnect(sql_duck_driver())
  on.exit(DBI::dbDisconnect(con))
  set <- DBI::dbGetQuery(
    con,
    "SELECT name, value FROM duckdb_settings()
     WHERE name IN ('memory_limit', 'temp_directory')"
  )
  lim <- set$value[set$name == "memory_limit"]
  num <- as.numeric(sub(" .*", "", lim))
  unit <- sub(".* ", "", lim)
  bytes <- num * c(B = 1, KiB = 2^10, MiB = 2^20, GiB = 2^30, TiB = 2^40)[[unit]]
  expect_lte(bytes, 4e9 * 1.01)
  expect_match(set$value[set$name == "temp_directory"], "sasonr_duckdb")
})
