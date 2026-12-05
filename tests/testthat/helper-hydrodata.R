# Shared helpers for the HydroData tests: minimal mock objects that mimic just
# enough of the reach.io S7 structure to test the compat layer without reach.io.

.make_mock_hydrodata <- function(class_name, n = 100L, start = "2020-01-01",
                                 freq = "day") {
  dates <- seq.Date(as.Date(start), by = freq, length.out = n)
  dts   <- as.POSIXct(dates)
  vals  <- pmax(0, rnorm(n, mean = 5, sd = 2))
  readings <- data.table::data.table(
    dateTime          = dts,
    date              = dates,
    value             = vals,
    measure_notation  = rep("m", n),
    quality           = sample(c("Good", "Suspect", "Missing"),
                               n, replace = TRUE, prob = c(0.85, 0.1, 0.05))
  )
  structure(
    list(
      readings     = readings,
      parameter    = "flow",
      period_name  = "Test Site",
      from_date    = as.character(start),
      to_date      = as.character(max(dates)),
      n_measures   = n,
      n_rows       = n,
      downloaded_at = Sys.time()
    ),
    class = c(class_name, "HydroData")
  )
}

skip_if_not_installed <- function() {
  skip_if_not(requireNamespace("reach.io", quietly = TRUE),
              "reach.io not installed")
}
