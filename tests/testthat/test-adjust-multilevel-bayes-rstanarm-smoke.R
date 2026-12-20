source(testthat::test_path("helper-multilevel-scenarios.R"))

fit_toy_rstanarm_counterfactual <- function(toy, ...) {
  suppressMessages(suppressWarnings(adjust_multilevel_bayes(
    mpd_od_df = toy$mpd_od,
    coverage_df = toy$coverage,
    covariates_df = toy$covariates,
    distance_df = toy$distance,
    model_engine = "bayesian",
    model_family = "poisson",
    backend = "rstanarm",
    scenario = "s1",
    target_scale = "mpd_counterfactual",
    iter = 30,
    chains = 1,
    seed = 806,
    refresh = 0,
    include_flow_adj_draws = TRUE,
    ...
  )))
}

# Independent reference: the posterior draws of the mobility coefficients times their design.
rstanarm_counterfactual_draws <- function(res, mobility, offset = 0) {
  fit <- attr(res, "model")
  x <- stats::model.matrix(mobility, fit$data)
  exp(t(t(as.matrix(fit)[, colnames(x), drop = FALSE] %*% t(x)) + offset))
}

test_that("rstanarm counterfactual removes bias terms, not their variables", {
  skip_if_not_installed("rstanarm")
  toy <- make_multilevel_scenario_toy()

  res <- fit_toy_rstanarm_counterfactual(
    toy,
    random_intercept = "none",
    mobility_formula = ~ log_distance,
    bias_formula = ~ bias_e_origin + bias_e_origin:log_distance
  )
  expect_equal(attr(res, "backend"), "rstanarm")
  expect_equal(
    attr(res, "flow_adj_draws"),
    rstanarm_counterfactual_draws(res, ~ log_distance),
    ignore_attr = TRUE
  )

  res <- fit_toy_rstanarm_counterfactual(
    toy,
    random_intercept = "none",
    formula = flow ~ log_distance + offset(log1p(log_distance)) + poly(bias_e_origin, 2)
  )
  expect_equal(
    attr(res, "flow_adj_draws"),
    rstanarm_counterfactual_draws(
      res, ~ log_distance,
      offset = log1p(attr(res, "model")$data$log_distance)
    ),
    ignore_attr = TRUE
  )

  # rstanarm drops the collinear column; the counterfactual must not misalign the draws.
  collinear_toy <- toy
  collinear_toy$coverage$user_count <- c(20, 60, 120)
  res <- fit_toy_rstanarm_counterfactual(
    collinear_toy,
    formula = flow ~ destination + I(bias_e_origin^2) + I(2 * bias_e_origin^2) + (1 | origin)
  )
  expect_equal(
    attr(res, "flow_adj_draws"),
    rstanarm_counterfactual_draws(res, ~ destination),
    ignore_attr = TRUE
  )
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
