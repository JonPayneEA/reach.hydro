# Shared helpers for the HydroData tests.
#
# With reach.io installed, .make_mock_hydrodata() builds the real S7 object
# (reach.io::FlodeFlow_Daily and so on), so the tests exercise the class names
# and accessors that real data has. Without reach.io it returns a plain list that
# carries only the legacy class names, which is enough for the tests that need no
# reach.io code.
#
# class_name  Legacy name without the Flode prefix: "Flow_Daily", "Rainfall_15min",
#             "PotEvap_Hourly" and so on.
# values      Values to use; n is then the length of values. Default: positive noise.
# quality     Quality flags, recycled to n. Default: about 15 per cent flagged.
# start       Start of the series; the step comes from the class unless freq is given.

.make_mock_hydrodata <- function(class_name, n = 100L, start = "2020-01-01", freq = NULL,
                                 values = NULL, quality = NULL) {
  if (is.null(freq)) {
    freq <- if (grepl("15min", class_name, fixed = TRUE)) "15 min"
            else if (grepl("Hourly", class_name, fixed = TRUE)) "hour"
            else "day"
  }
  if (!is.null(values)) n <- length(values)
  dts   <- seq(as.POSIXct(start, tz = "UTC"), by = freq, length.out = n)
  dates <- as.Date(dts, tz = "UTC")
  vals  <- if (is.null(values)) pmax(0, rnorm(n, mean = 5, sd = 2)) else values
  if (is.null(quality)) {
    quality <- sample(c("Good", "Suspect", "Missing"), n, replace = TRUE,
                      prob = c(0.85, 0.1, 0.05))
  }
  readings <- data.table::data.table(
    dateTime         = dts,
    date             = dates,
    value            = vals,
    measure_notation = rep("m", n),
    quality          = rep_len(quality, n)
  )
  if (requireNamespace("reach.io", quietly = TRUE)) {
    make <- getExportedValue("reach.io", paste0("Flode", class_name))
    args <- list(readings = readings, from_date = format(min(dates)),
                 to_date = format(max(dates)))
    # reach.io's 15-minute PET class is calculated by disaggregation and must say how.
    if (class_name == "PotEvap_15min") args$disagg_method <- "uniform_hourly"
    return(do.call(make, args))
  }
  structure(
    list(
      readings      = readings,
      parameter     = "flow",
      period_name   = "Test Site",
      from_date     = as.character(start),
      to_date       = as.character(max(dates)),
      n_measures    = 1L,
      n_rows        = n,
      downloaded_at = Sys.time()
    ),
    class = c(class_name, "HydroData")
  )
}

.make_mock_flow_hd <- function(vals, start = "2020-10-01", freq = "day") {
  .make_mock_hydrodata("Flow_Daily", start = start, freq = freq, values = vals, quality = "Good")
}

.make_mock_rain_hd <- function(vals, start = "2020-10-01", freq = "day") {
  .make_mock_hydrodata("Rainfall_Daily", start = start, freq = freq, values = vals,
                       quality = "Good")
}

# The readings table of a HydroData object, real or mock.
.readings_of <- function(x) {
  if (requireNamespace("reach.io", quietly = TRUE)) reach.io::as_data_table(x) else x$readings
}

skip_if_no_reach_io <- function() {
  skip_if_not(requireNamespace("reach.io", quietly = TRUE),
              "reach.io not installed")
}
