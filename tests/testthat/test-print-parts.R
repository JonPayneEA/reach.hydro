shown <- function(x) utils::capture.output(print(x))

test_that("a model prints its size, its four parts and its factors", {
  model <- pdm_model(distribution = FlodeParetoCapacity(0, 140, 0.4),
                     surface = FlodeCascadeRouting(2, 4), area_km2 = 44, dt = 0.25, td = 1.5)
  out <- shown(model)
  expect_equal(out[1], "PDM model, 44 km2, 0.25 h steps")
  # Pareto mean: (cmax + b cmin) / (1 + b) = 140 / 1.4.
  expect_equal(out[2], "  soil store   Pareto: cmin 0 mm, cmax 140 mm, b 0.4 (mean 100 mm)")
  expect_match(out[4], "surface      Two linear stores: k1 2 h, k2 4 h", fixed = TRUE)
  expect_match(out[5], "groundwater  Cubic store: ", fixed = TRUE)
  expect_match(out, "td           1.5 h", fixed = TRUE, all = FALSE)
  expect_identical(utils::capture.output(back <- print(model))[1], out[1])
  expect_identical(back, model)
})

test_that("every part prints its name and its units", {
  first <- function(x) shown(x)[1]
  expect_equal(first(FlodeRectangularCapacity(0, 100)), "Soil store capacity: Rectangular")
  expect_equal(first(FlodeTriangularCapacity(0, 100)), "Soil store capacity: Triangular")
  expect_equal(first(FlodeLognormalCapacity(4, 0.5)), "Soil store capacity: Lognormal")
  expect_equal(shown(FlodeExponentialCapacity(80)),
               c("Soil store capacity: Exponential", "  mean           80 mm",
                 "  mean capacity  80 mm"))
  expect_equal(shown(FlodeStandardRecharge(24, 1, 5)),
               c("Recharge: Standard", "  kg  24 h mm^(bg-1)", "  bg  1", "  st  5 mm"))
  expect_equal(shown(FlodeDemandRecharge(0.5, 1, 0.2))[4], "  qsat   0.2 mm/h")
  expect_equal(shown(FlodeSplitRecharge(0.7)), c("Recharge: Split", "  alpha  0.7"))
  expect_equal(first(FlodeUnrestrictedSplitRecharge(0.7, 0.4)), "Recharge: Unrestricted split")
  power <- function(m) FlodePowerRouting(0.01, m, "adaptive", 1e-8, 1e-10)
  expect_equal(first(power(1)), "Routing: Linear store")
  expect_equal(first(power(2)), "Routing: Quadratic store")
  expect_equal(first(power(3)), "Routing: Cubic store")
  expect_equal(first(power(1.5)), "Routing: Power store")
  expect_equal(shown(FlodeExponentialRouting(0.02, -3)),
               c("Routing: Exponential store", "  a      0.02 per mm", "  gamma  -3"))
})

test_that("an extended groundwater store says when it has no underflow", {
  store <- linear_routing(100)
  out <- shown(groundwater_extension(store))
  expect_equal(out[1], "Routing: Linear store, extended")
  expect_match(out, "ku +no underflow", all = FALSE)
  expect_match(shown(groundwater_extension(store, ku = 50, dbu = 10)), "ku +50 h", all = FALSE)
})

test_that("a state prints its stores, and the water in the delay only when there is some", {
  model <- pdm_model(distribution = FlodeParetoCapacity(0, 140, 0.4))
  out <- shown(initial_state(model, soil_fraction = 0.5))
  expect_equal(out[1], "PDM state after 0 steps")
  expect_equal(out[2], "  soil         50 mm")  # half of 100 mm
  expect_false(any(grepl("delay", out)))
  late <- FlodePdmState(soil = 1, surface = c(0, 0), groundwater = 0, delay_surface = c(1, 2),
                        delay_groundwater = 0.5, delay_surface_end = c(0, 0),
                        delay_groundwater_end = 0, step = 1)
  expect_equal(shown(late)[1], "PDM state after 1 step")
  expect_match(shown(late), "in the delay  3.5 mm", fixed = TRUE, all = FALSE)
})

test_that("a model of zones prints a line for each", {
  zone <- function(area) pdm_model(distribution = FlodeParetoCapacity(0, 140, 0.4), area_km2 = area)
  model <- FlodeMultiZoneModel(zones = list(fast = zone(10), slow = zone(30)), area_km2 = 40,
                               dt = 1)
  out <- shown(model)
  expect_equal(out[1], "PDM model of 2 zones, 40 km2, 1 h steps")
  expect_equal(out[2], "  fast  10 km2; Pareto: cmin 0 mm, cmax 140 mm, b 0.4")
  state <- FlodeMultiZoneState(states = lapply(model@zones, initial_state, soil_fraction = 0.5))
  expect_equal(shown(state)[1], "PDM state of 2 zones")
  expect_match(shown(state)[3], "slow  soil 50 mm", fixed = TRUE)
})

test_that("the snow model and its pack print", {
  expect_equal(shown(FlodePackModel())[1], "Snow model, cover shrinks as the pack melts")
  expect_equal(shown(FlodePackModel(areal_depletion = FALSE))[1],
               "Snow model, full cover while there is snow")
  expect_equal(shown(FlodePackState(dry_mm = 10, wet_mm = 1))[1], "Snow pack, 11 mm of water")
})

test_that("the updaters print only what their rule uses", {
  plain <- shown(FlodeStateUpdater("proportional", 1, 1, 80, 1, 1, TRUE))
  expect_equal(plain[1], "State correction: proportional")
  expect_false(any(grepl("beta1", plain)))
  expect_match(shown(FlodeStateUpdater("super_proportional", 1, 1, 80, 1, 1, TRUE)), "beta1",
               all = FALSE)
  expect_equal(shown(FlodeErrorUpdater(c(-1.5, 0.6), numeric(0), "additive", 0)),
               c("Error correction: ARMA(2, 0), additive errors", "  ar  -1.5, 0.6"))
})

test_that("fitted parameters and working objects print a line or two", {
  glo <- structure(list(xi = 14, alpha = 2.5, k = -0.2), class = "GloParams")
  expect_equal(shown(glo), c("Generalised logistic parameters", "  xi     14", "  alpha  2.5",
                             "  k      -0.2"))
  kinds <- c(GevParams = "Generalised extreme value", GumbelParams = "Gumbel",
             GnoParams = "Generalised normal", Pe3Params = "Pearson type III",
             GpaParams = "Generalised Pareto", KapParams = "Kappa")
  for (kind in names(kinds)) {
    expect_equal(shown(structure(list(xi = 1), class = kind))[1],
                 paste(kinds[[kind]], "parameters"))
  }
  catalogue <- structure(list(table = data.frame(quality_status = c("ok", "gap", "ok"))),
                         class = "flood_catalogue")
  expect_equal(shown(catalogue), "Flood catalogue: 3 events, 2 scored")
  complexes <- structure(list(groups = list(1, 2), cand = data.frame(idx = 1:5)),
                         class = "pdm_complexes")
  expect_equal(shown(complexes), "Response complexes: 2, from 5 candidate peaks")
})

test_that("the package holds no altered copy of print() or plot()", {
  space <- asNamespace("reach.hydro")
  for (f in c("print", "plot", "autoplot")) expect_false(exists(f, space, inherits = FALSE))
})
