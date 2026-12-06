# Plots of the FEH pooling workflow. The group is the gauged group of the 2008 report's worked
# example (Tables 6.4 and 6.6, catchment 37017), so the plotted numbers can be checked against
# the printed pooled L-CV 0.2514 and L-skew 0.0976. The tables print to four decimals.

plot_group <- function() {
  PoolingGroup(
    members = data.frame(
      id = c("37017", "37020", "36005", "33051", "38004", "33018", "35008", "34003", "30005",
             "33055", "20003", "39037", "21027", "54106", "33012"),
      n = c(34L, 33L, 39L, 34L, 44L, 39L, 37L, 44L, 35L, 27L, 41L, 31L, 29L, 17L, 43L),
      sdm = c(0, 0.1159, 0.1690, 0.2010, 0.2277, 0.2785, 0.3638, 0.4044, 0.4046, 0.4577, 0.5447,
              0.5588, 0.5731, 0.5752, 0.5812),
      t2 = c(0.2232, 0.2062, 0.3074, 0.2403, 0.3050, 0.2633, 0.3174, 0.2953, 0.2881, 0.3455,
             0.4042, 0.4243, 0.3271, 0.3482, 0.2799),
      t3 = c(-0.0910, -0.2121, 0.1389, -0.1358, 0.1621, 0.2481, 0.0979, 0.2420, 0.0937, 0.3105,
             0.2200, 0.3945, 0.2429, 0.3741, 0.0729),
      stringsAsFactors = FALSE),
    subject = catchment_descriptors(AREA = 140.38, SAAR = 579, FARL = 0.994, FPEXT = 1 - 0.9312),
    gauged = TRUE, provenance = feh_provenance("test group", "test"))
}

plot_qmed <- function(interval = TRUE) {
  p <- feh_provenance("QMED", "test")
  if (interval) flood_estimate("QMED", 30, "m3/s", p, lower = 21, upper = 43, level = 0.68)
  else flood_estimate("QMED", 30, "m3/s", p)
}

test_that("the distance view ranks the stations and marks the gauged subject", {
  s <- .feh_group_spec(plot_group(), "distance")$series
  expect_equal(s$y[s$label == "Pooled stations"], plot_group()@members$sdm[-1])
  expect_equal(s$y[s$label == "Subject's station"], 0)
  expect_equal(s$x[s$label == "Pooled stations"], 2:15)
})

test_that("an ungauged group has no subject's station", {
  g <- plot_group()
  g <- PoolingGroup(members = g@members[-1, ], subject = g@subject, gauged = FALSE,
                    provenance = g@provenance)
  s <- .feh_group_spec(g, "distance")$series
  expect_false("Subject's station" %in% s$label)
  expect_equal(nrow(s), 14L)
})

test_that("the L-moment view puts L-skew on x and L-CV on y, and the pooled point is Table 6.6's", {
  g <- plot_group()
  curve <- pooled_growth_curve(g)
  s <- .feh_group_spec(g, "lmoments", curve)$series
  one <- s[s$label == "Pooled (weighted)", ]
  expect_equal(one$y, 0.2514, tolerance = 1e-3)
  expect_equal(one$x, 0.0976, tolerance = 2e-3)
  expect_equal(s$x[s$label == "Subject's station"], -0.0910)
  expect_equal(s$y[s$label == "Subject's station"], 0.2232)
  expect_false("Pooled (weighted)" %in% .feh_group_spec(g, "lmoments")$series$label)
})

test_that("the growth view is the curve growth_factor() gives, and is 1 at 2 years", {
  curve <- pooled_growth_curve(plot_group())
  spec <- .feh_curve_spec(curve, "growth")
  tt <- exp(spec$series$x) + 1
  expect_equal(spec$series$y, growth_factor(curve, pmin(tt, 1000)))
  expect_equal(.glo_growth(curve@kappa, curve@beta, 2), 1)
  expect_equal(spec$hlines$y, 1)
  expect_equal(spec$xticks$at[spec$xticks$labels == "2"], 0)
  expect_equal(spec$xticks$at[spec$xticks$labels == "100"], log(99))
})

test_that("the weights view carries each set of weights, which sum to 1", {
  curve <- pooled_growth_curve(plot_group())
  s <- .feh_curve_spec(curve, "weights")$series
  expect_equal(sum(s$y[s$label == "L-CV weight"]), 1)
  expect_equal(sum(s$y[s$label == "L-skew weight"]), 1)
  expect_equal(s$y[s$label == "L-CV weight"][1], 0.6526, tolerance = 1e-3)
})

test_that("the flood view agrees with flood_quantile() and says what its band is", {
  curve <- pooled_growth_curve(plot_group())
  q <- plot_qmed()
  spec <- .feh_curve_spec(curve, "flood", q, NULL)
  s <- spec$series
  main <- s[s$label == "Flood frequency curve", ]
  at <- function(d, t) d$y[which.min(abs(d$x - log(t - 1)))]
  k <- 120L # a grid point, checked at its own return period
  expect_equal(main$y[k], flood_quantile(q, curve, exp(main$x[k]) + 1)@value)
  expect_equal(at(main, 2), 30)
  lower <- s[s$label == "QMED 68% interval", ]
  upper <- s[s$label == ".upper", ]
  expect_equal(at(lower, 2), 21)
  expect_equal(at(upper, 2), 43)
  expect_match(spec$subtitle, "growth curve's uncertainty is not shown")
})

test_that("with no interval on QMED the flood view draws none, and still says so", {
  curve <- pooled_growth_curve(plot_group())
  spec <- .feh_curve_spec(curve, "flood", plot_qmed(FALSE), NULL)
  expect_equal(unique(spec$series$label), "Flood frequency curve")
  expect_match(spec$subtitle, "No uncertainty")
})

test_that("the urban flood curve follows flood_quantile() with uaf", {
  curve <- pooled_growth_curve(plot_group())
  q <- plot_qmed(FALSE)
  s <- .feh_curve_spec(curve, "flood", q, 1.2)$series
  urban <- s[s$label == "Urban flood frequency curve", ]
  rural <- s[s$label == "As rural", ]
  at <- function(d, t) d$y[which.min(abs(d$x - log(t - 1)))]
  k <- 120L
  tk <- exp(urban$x[k]) + 1
  expect_equal(urban$y[k], flood_quantile(q, curve, tk, uaf = 1.2)@value)
  expect_equal(rural$y[k], flood_quantile(q, curve, tk)@value)
  expect_equal(max(urban$x), log(999))
})

test_that("the flood view needs a QMED estimate, and the wrong objects are refused", {
  curve <- pooled_growth_curve(plot_group())
  expect_error(.feh_curve_spec(curve, "flood"), "needs qmed")
  expect_error(.feh_curve_spec(curve, "flood", 30), "needs qmed")
  expect_error(.feh_group_spec("a", "distance"), "pooling_group")
  expect_error(.feh_curve_spec("a", "growth"), "pooled_growth_curve")
  expect_error(.feh_group_spec(plot_group(), "lmoments", curve = 1), "pooled_growth_curve")
  expect_error(plot(curve, type = "nonsense"))
})

test_that("plot() draws every view in base R and returns its object", {
  g <- plot_group()
  curve <- pooled_growth_curve(g)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_identical(plot(g), g)
  expect_identical(plot(g, type = "lmoments", curve = curve), g)
  expect_identical(plot(curve), curve)
  expect_identical(plot(curve, type = "weights"), curve)
  expect_identical(plot(curve, type = "flood", qmed = plot_qmed(), uaf = 1.2), curve)
})

test_that("autoplot() builds a ggplot for every view, with the plotted data", {
  skip_if_not_installed("ggplot2")
  g <- plot_group()
  curve <- pooled_growth_curve(g)
  plots <- list(
    ggplot2::autoplot(g), ggplot2::autoplot(g, type = "lmoments", curve = curve),
    ggplot2::autoplot(curve), ggplot2::autoplot(curve, type = "weights"),
    ggplot2::autoplot(curve, type = "flood", qmed = plot_qmed()))
  for (p in plots) {
    expect_s3_class(p, "ggplot")
    expect_no_error(ggplot2::ggplot_build(p))
  }
  built <- ggplot2::ggplot_build(plots[[3]])
  expect_equal(max(built$data[[1]]$y), growth_factor(curve, 1000), tolerance = 1e-3)
})
