source(testthat::test_path("helper-multilevel-scenarios.R"))

test_that("rstanarm combined formula removes bias terms, not their variables", {
  skip_if_not_installed("rstanarm")

  toy <- make_multilevel_scenario_toy()

  fit_toy <- function(...) {
    suppressWarnings(
      adjust_multilevel_bayes(
        mpd_od_df = toy$mpd_od,
        coverage_df = toy$coverage,
        covariates_df = toy$covariates,
        distance_df = toy$distance,
        model_engine = "bayesian",
        model_family = "poisson",
        backend = "rstanarm",
        scenario = "s1",
        random_intercept = "none",
        target_scale = "mpd_counterfactual",
        iter = 30,
        chains = 1,
        seed = 806,
        refresh = 0,
        ...
      )
    )
  }

  res_combined <- fit_toy(formula = flow ~ log_distance + poly(bias_e_origin, 2))
  res_split <- fit_toy(
    mobility_formula = ~ log_distance,
    bias_formula = ~ poly(bias_e_origin, 2)
  )

  expect_equal(as.numeric(res_combined$flow_adj), as.numeric(res_split$flow_adj))
  expect_true(all(is.finite(res_combined$flow_adj)))
})

test_that("rstanarm Bayesian split bias formula removes bias terms, not their variables", {
  skip_if_not_installed("rstanarm")

  toy <- make_multilevel_scenario_toy()

  fit_toy <- function(...) {
    suppressWarnings(
      adjust_multilevel_bayes(
        mpd_od_df = toy$mpd_od,
        coverage_df = toy$coverage,
        covariates_df = toy$covariates,
        distance_df = toy$distance,
        model_engine = "bayesian",
        model_family = "poisson",
        backend = "rstanarm",
        scenario = "s1",
        random_intercept = "none",
        target_scale = "mpd_counterfactual",
        iter = 30,
        chains = 1,
        seed = 805,
        refresh = 0,
        ...
      )
    )
  }

  res_split <- fit_toy(
    mobility_formula = ~ log_distance,
    bias_formula = ~ bias_e_origin + bias_e_origin:log_distance
  )
  res_combined <- fit_toy(
    formula = flow ~ log_distance + bias_e_origin + bias_e_origin:log_distance
  )

  expect_equal(attr(res_split, "backend"), "rstanarm")
  expect_equal(as.numeric(res_split$flow_adj), as.numeric(res_combined$flow_adj))
  expect_true(all(is.finite(res_split$flow_adj)))
})

test_that("rstanarm Bayesian coverage-offset smoke fits repeated source/time data", {
  skip_if_not_installed("rstanarm")

  toy <- make_multilevel_scenario_toy(
    sources = c("src1", "src2"),
    periods = c("t1", "t2"),
    zero_filled = TRUE
  )

  res <- suppressWarnings(
    adjust_multilevel_bayes(
      mpd_od_df = toy$mpd_od,
      coverage_df = toy$coverage,
      covariates_df = toy$covariates,
      distance_df = toy$distance,
      model_engine = "bayesian",
      scenario = "s4",
      random_intercept = "none",
      target_scale = "true_flow",
      observation_model = "coverage_offset",
      coverage_scale = "origin",
      model_family = "poisson",
      flow_adj_summary = "median",
      prediction_scope = "complete_grid",
      iter = 30,
      chains = 1,
      seed = 804,
      refresh = 0
    )
  )

  expect_equal(attr(res, "backend"), "rstanarm")
  expect_equal(attr(res, "scenario"), "s4")
  expect_equal(attr(res, "repeated_observation"), "source_time")
  expect_equal(attr(res, "observation_model"), "coverage_offset")
  expect_equal(as.numeric(res$flow_adj), as.numeric(res$flow_true_pred))
  expect_true(all(is.finite(res$flow_adj)))
  expect_true(any(res$mpd_zero_filled))
})
