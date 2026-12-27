# Extracted from test-camels.R:127

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "reach.hydro", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
hours <- function(start, n) as.POSIXct(start, tz = "UTC") + 3600 * (seq_len(n) - 1)
camels_table <- function(start = "2001-01-01", n = 48, rain = rep(0.5, n)) {
  data.frame(time = hours(start, n), rain_mm = rain, rain_gradgb_mm = 0.6, pet_mm = 0.1,
             temperature_c = 6, flow_m3s = 2, flow_flag = "100")
}

# test -------------------------------------------------------------------------
local_mocked_bindings(.read_parquet = function(path) readRDS(sub("parquet$", "rds", path)))
store <- withr::local_tempdir()
dir <- file.path(store, "gold", "camels_gb_v2")
dir.create(file.path(dir, "hourly"), recursive = TRUE)
n <- as.numeric(difftime(as.POSIXct("2012-12-31 23:00", tz = "UTC"),
                           as.POSIXct("2000-10-01", tz = "UTC"), units = "hours")) + 1
for (g in c("1001", "2002")) saveRDS(camels_table("2000-10-01", n), file.path(dir, "hourly",
                                                                             paste0(g, ".rds")))
saveRDS(data.frame(gauge_id = c("1001", "2002"), gauge_name = c("A at B", "C at D"),
                     area = c(50, 80)), file.path(dir, "descriptors.rds"))
data.table::fwrite(data.frame(gauge_id = c("1001", "2002", "3003"),
                                use = c("True", "False", "True")),
                     file.path(dir, "screening.csv"))
basins <- file.path(store, "basins")
out <- camels_batch_folders(store, basins, windows = list(validation_years = 3,
                                                            test_years = 2))
expect_equal(out$gauge, c("1001", "3003"))
expect_equal(out$state, c("written", "failed"))
expect_match(out$message[2], "No (file|positive area)")
meta <- yaml::read_yaml(file.path(basins, "1001", "basin.yml"))
expect_equal(meta$area_km2, 50)
expect_equal(meta$catchment, "A at B")
expect_equal(meta$calibration, c("2001-10-01T00:00:00Z", "2007-09-30T23:00:00Z"))
expect_equal(meta$test, c("2010-10-01T00:00:00Z", "2012-12-31T23:00:00Z"))
