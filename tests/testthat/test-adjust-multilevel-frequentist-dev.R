source(testthat::test_path("helper-multilevel-scenarios.R"))

test_that("multilevel scenario resolver maps S1 through S4", {
  s1 <- make_multilevel_scenario_toy()
  s2 <- make_multilevel_scenario_toy(periods = c("t1", "t2"))
  s3 <- make_multilevel_scenario_toy(sources = c("src1", "src2"))
  s4 <- make_multilevel_scenario_toy(sources = c("src1", "src2"), periods = c("t1", "t2"))

  expect_equal(debiasR:::.resolve_multilevel_scenario(s1$mpd_od)$scenario, "s1")
  expect_equal(debiasR:::.resolve_multilevel_scenario(s2$mpd_od)$scenario, "s2")
  expect_equal(debiasR:::.resolve_multilevel_scenario(s3$mpd_od)$scenario, "s3")
  expect_equal(debiasR:::.resolve_multilevel_scenario(s4$mpd_od)$scenario, "s4")

  expect_equal(
    debiasR:::.resolve_multilevel_scenario(s2$mpd_od, scenario = "s2")$repeated_observation,
    "time"
  )
  expect_error(
    debiasR:::.resolve_multilevel_scenario(s3$mpd_od, scenario = "s2"),
    "scenario = 's2'"
  )
})

test_that("prepare helper carries source and time metadata for repeated inputs", {
  toy <- make_multilevel_scenario_toy(periods = c("t1", "t2"))
  scenario_info <- debiasR:::.resolve_multilevel_scenario(
    toy$mpd_od,
    scenario = "s2"
  )

  prep <- debiasR:::.prepare_multilevel_bayes_data(
    mpd_od_df = toy$mpd_od,
    coverage_df = toy$coverage,
    covariates_df = toy$covariates,
    distance_df = toy$distance,
    flow_col = "flow",
    income_col = "income_norm",
    pop_col = "population",
    distance_col = "distance_km",
    scenario_info = scenario_info
  )

  expect_equal(prep$scenario_info$scenario, "s2")
  expect_equal(prep$scenario_info$repeated_observation, "time")
  expect_true(all(c(
    "mpd_source", "mpd_time", "bias_e_origin",
    "rural_pct_o", "rural_pct_d", "deprivation_score_o", "deprivation_score_d"
  ) %in% names(prep$model_df)))
  expect_equal(length(unique(prep$model_df$mpd_time)), 2)
  expect_true(all(is.finite(prep$model_df$bias_e_origin)))
})

test_that("latent two-level contract creates latent flow identifiers and rejects frequentist engine", {
  s1_toy <- make_multilevel_scenario_toy()
  s1_info <- debiasR:::.resolve_multilevel_scenario(
    s1_toy$mpd_od,
    scenario = "s1"
  )
  s1_prep <- debiasR:::.prepare_multilevel_bayes_data(
    mpd_od_df = s1_toy$mpd_od,
    coverage_df = s1_toy$coverage,
    covariates_df = s1_toy$covariates,
    distance_df = s1_toy$distance,
    flow_col = "flow",
    income_col = "income_norm",
    pop_col = "population",
    distance_col = "distance_km",
    scenario_info = s1_info
  )

  s1_latent <- suppressWarnings(
    debiasR:::.prepare_multilevel_latent_state(
      data = s1_prep$model_df,
      scenario_info = s1_info,
      latent_flow_unit = "auto"
    )
  )

  expect_equal(s1_latent$latent_flow_unit, "od")
  expect_true(s1_latent$identifiability$weak_identification_warning)
  expect_equal(
    s1_latent$identifiability$min_observations_per_latent_flow,
    1L
  )

  toy <- make_multilevel_scenario_toy(sources = c("src1", "src2"))
  scenario_info <- debiasR:::.resolve_multilevel_scenario(
    toy$mpd_od,
    scenario = "s3"
  )
  prep <- debiasR:::.prepare_multilevel_bayes_data(
    mpd_od_df = toy$mpd_od,
    coverage_df = toy$coverage,
    covariates_df = toy$covariates,
    distance_df = toy$distance,
    flow_col = "flow",
    income_col = "income_norm",
    pop_col = "population",
    distance_col = "distance_km",
    scenario_info = scenario_info
  )

  latent <- debiasR:::.prepare_multilevel_latent_state(
    data = prep$model_df,
    scenario_info = scenario_info,
    latent_flow_unit = "auto"
  )

  expect_equal(latent$latent_flow_unit, "od")
  expect_true(all(c("latent_flow_id", "latent_flow_unit") %in% names(latent$data)))
  expect_equal(latent$n_latent_flows, length(unique(paste(prep$model_df$origin, prep$model_df$destination))))
  expect_false(latent$identifiability$weak_identification_warning)

  fit_formula <- debiasR:::.add_multilevel_latent_random_intercept(
    flow ~ rural_pct_o + bias_e_origin + offset(log_observation_probability)
  )
  expect_match(
    paste(deparse(fit_formula), collapse = " "),
    "latent_flow_id"
  )

  expect_error(
    adjust_multilevel_bayes(
      mpd_od_df = toy$mpd_od,
      coverage_df = toy$coverage,
      covariates_df = toy$covariates,
      distance_df = toy$distance,
      model_engine = "frequentist",
      target_scale = "true_flow",
      observation_model = "latent_two_level"
    ),
    "requires `model_engine = 'bayesian'`"
  )
})

test_that("internal frequentist default formula contract scales across MSOA-like S1-S4 inputs", {
  scenarios <- list(
    s1 = list(
      sources = "operator_a",
      periods = "2021_q1",
      repeated = "none",
      scenario_terms = character()
    ),
    s2 = list(
      sources = "operator_a",
      periods = c("2021_q1", "2021_q2"),
      repeated = "time",
      scenario_terms = "mpd_time"
    ),
    s3 = list(
      sources = c("operator_a", "operator_b"),
      periods = "2021_q1",
      repeated = "source",
      scenario_terms = "mpd_source"
    ),
    s4 = list(
      sources = c("operator_a", "operator_b"),
      periods = c("2021_q1", "2021_q2"),
      repeated = "source_time",
      scenario_terms = c("mpd_source", "mpd_time")
    )
  )

  for (scenario_name in names(scenarios)) {
    spec <- scenarios[[scenario_name]]
    toy <- make_multilevel_msoa_like_scenario(
      sources = spec$sources,
      periods = spec$periods,
      zero_filled = identical(scenario_name, "s4")
    )

    res <- adjust_multilevel_bayes(
      mpd_od_df = toy$mpd_od,
      coverage_df = toy$coverage,
      covariates_df = toy$covariates,
      distance_df = toy$distance,
      model_engine = "frequentist",
      scenario = scenario_name,
      source_col = "provider_id",
      time_col = "period_id",
      random_intercept = "none",
      prediction_scope = if (identical(scenario_name, "s4")) "complete_grid" else "observed"
    )

    metadata <- attr(res, "result_metadata")
    model_terms <- attr(res, "model_terms")

    expect_equal(attr(res, "scenario"), scenario_name)
    expect_equal(attr(res, "repeated_observation"), spec$repeated)
    expect_equal(attr(res, "source_col"), "provider_id")
    expect_equal(attr(res, "time_col"), "period_id")
    expect_equal(metadata$model_terms$scenario_fixed_effects, spec$scenario_terms)
    expect_equal(model_terms$scenario_fixed_effects, spec$scenario_terms)
    expect_false(model_terms$custom_formula)
    expect_true(all(
      c("income_o", "income_d", "log_distance", "bias_e_origin", "log_pop_o", "log_pop_d") %in%
        model_terms$default_fixed_effects
    ))
    expect_equal(model_terms$requested_random_intercept, "none")
    expect_equal(metadata$n_prediction_rows, nrow(toy$mpd_od))
    expect_true(all(is.finite(res$flow_adj)))
    expect_true(all(res$flow_adj >= 0))
  }
})

test_that("internal frequentist scaffold returns adjusted observed flows", {
  toy <- make_multilevel_scenario_toy()

  res <- adjust_multilevel_bayes(
    mpd_od_df = toy$mpd_od,
    coverage_df = toy$coverage,
    covariates_df = toy$covariates,
    distance_df = toy$distance,
    model_engine = "frequentist",
    scenario = "s1",
    random_intercept = "none",
    mobility_formula = ~ rural_pct_o + rural_pct_d + log_distance,
    bias_formula = ~ bias_e_origin,
    include_flow_adj_draws = TRUE
  )

  expect_s3_class(res, "tbl_df")
  expect_equal(attr(res, "backend"), "frequentist_dev")
  expect_equal(attr(res, "model_engine"), "frequentist")
  expect_equal(attr(res, "scenario"), "s1")
  expect_equal(attr(res, "repeated_observation"), "none")
  expect_true(all(is.finite(res$flow_adj)))
  expect_true(all(res$flow_adj >= 0))
  expect_equal(dim(attr(res, "flow_adj_draws")), c(1L, nrow(res)))
  expect_true("bias_e_origin" %in% attr(res, "coefficients")$term)
  expect_equal(attr(res, "model_terms")$formula_source, "split_formula")
  expect_equal(attr(res, "model_terms")$formula_interface, "split")
  expect_equal(attr(res, "bias_terms"), "bias_e_origin")
  expect_equal(attr(res, "model_terms")$bias_variables, "bias_e_origin")
  expect_true(all(c("rural_pct_o", "rural_pct_d") %in% attr(res, "model_terms")$formula_variables))
})

test_that("internal frequentist scaffold supports coverage-offset true-flow mode", {
  toy <- make_multilevel_scenario_toy()

  res <- adjust_multilevel_bayes(
    mpd_od_df = toy$mpd_od,
    coverage_df = toy$coverage,
    covariates_df = toy$covariates,
    distance_df = toy$distance,
    model_engine = "frequentist",
    scenario = "s1",
    random_intercept = "none",
    target_scale = "true_flow",
    observation_model = "coverage_offset",
    coverage_scale = "origin",
    mobility_formula = ~ rural_pct_o + rural_pct_d + log_distance,
    bias_formula = ~ bias_e_origin,
    include_flow_adj_draws = TRUE
  )

  metadata <- attr(res, "result_metadata")

  expect_s3_class(res, "tbl_df")
  expect_true(all(c(
    "flow_adj", "flow_mpd_pred", "flow_true_pred",
    "observation_probability", "coverage_rate_o", "coverage_rate_d"
  ) %in% names(res)))
  expect_equal(attr(res, "target_scale"), "true_flow")
  expect_equal(attr(res, "observation_model"), "coverage_offset")
  expect_equal(attr(res, "coverage_scale"), "origin")
  expect_equal(metadata$target_scale, "true_flow")
  expect_equal(metadata$observation_model, "coverage_offset")
  expect_equal(metadata$coverage_scale, "origin")
  expect_equal(metadata$offset_column, "log_observation_probability")
  expect_equal(attr(res, "bias_terms"), character())
  expect_equal(attr(res, "model_terms")$formula_interface, "split_true_flow")
  expect_match(paste(attr(res, "formula"), collapse = " "), "offset\\(log_observation_probability\\)")
  expect_equal(as.numeric(res$flow_adj), as.numeric(res$flow_true_pred))
  expect_true(all(is.finite(res$flow_mpd_pred)))
  expect_true(all(is.finite(res$flow_true_pred)))
  expect_true(all(res$observation_probability > 0 & res$observation_probability < 1))
  expect_equal(
    as.numeric(res$flow_mpd_pred),
    as.numeric(res$flow_true_pred * res$observation_probability),
    tolerance = 1e-6
  )
  expect_true(all(res$flow_true_pred > res$flow_mpd_pred))
  expect_equal(dim(attr(res, "flow_adj_draws")), c(1L, nrow(res)))
})

test_that("coverage-offset true-flow mode supports destination and both coverage scales", {
  toy <- make_multilevel_scenario_toy()

  res_destination <- adjust_multilevel_bayes(
    mpd_od_df = toy$mpd_od,
    coverage_df = toy$coverage,
    covariates_df = toy$covariates,
    distance_df = toy$distance,
    model_engine = "frequentist",
    scenario = "s1",
    random_intercept = "none",
    target_scale = "true_flow",
    observation_model = "coverage_offset",
    coverage_scale = "destination",
    mobility_formula = ~ log_distance,
    bias_formula = ~ bias_e_origin
  )
  res_both <- adjust_multilevel_bayes(
    mpd_od_df = toy$mpd_od,
    coverage_df = toy$coverage,
    covariates_df = toy$covariates,
    distance_df = toy$distance,
    model_engine = "frequentist",
    scenario = "s1",
    random_intercept = "none",
    target_scale = "true_flow",
    observation_model = "coverage_offset",
    coverage_scale = "both",
    mobility_formula = ~ log_distance,
    bias_formula = ~ bias_e_origin
  )

  expect_equal(res_destination$observation_probability, res_destination$coverage_rate_d)
  expect_equal(
    res_both$observation_probability,
    sqrt(res_both$coverage_rate_o * res_both$coverage_rate_d)
  )
})

test_that("coverage-offset true-flow mode errors clearly on zero user coverage", {
  toy <- make_multilevel_scenario_toy()
  toy$coverage$user_count[1] <- 0

  expect_error(
    adjust_multilevel_bayes(
      mpd_od_df = toy$mpd_od,
      coverage_df = toy$coverage,
      covariates_df = toy$covariates,
      distance_df = toy$distance,
      model_engine = "frequentist",
      scenario = "s1",
      random_intercept = "none",
      target_scale = "true_flow",
      observation_model = "coverage_offset",
      coverage_scale = "origin",
      mobility_formula = ~ log_distance,
      bias_formula = ~ bias_e_origin
    ),
    "positive finite coverage rates"
  )
})

test_that("internal frequentist scaffold supports S4 complete-grid prediction", {
  toy <- make_multilevel_scenario_toy(
    sources = c("src1", "src2"),
    periods = c("t1", "t2"),
    zero_filled = TRUE
  )

  res <- adjust_multilevel_bayes(
    mpd_od_df = toy$mpd_od,
    coverage_df = toy$coverage,
    covariates_df = toy$covariates,
    distance_df = toy$distance,
    model_engine = "frequentist",
    scenario = "s4",
    random_intercept = "none",
    formula = flow ~ rural_pct_o + rural_pct_d + bias_e_origin + log_distance + mpd_source + mpd_time,
    prediction_scope = "complete_grid"
  )

  metadata <- attr(res, "result_metadata")

  expect_equal(attr(res, "scenario"), "s4")
  expect_equal(attr(res, "repeated_observation"), "source_time")
  expect_equal(nrow(res), nrow(toy$mpd_od))
  expect_equal(metadata$n_fit_rows, nrow(toy$mpd_od) - 1L)
  expect_equal(metadata$n_prediction_rows, nrow(toy$mpd_od))
  expect_equal(metadata$n_zero_filled_prediction_rows, 1L)
  expect_equal(attr(res, "od_audit")$n_scenarios, 4)
  expect_equal(res$model_fit_status[res$mpd_zero_filled], "predicted")
  expect_true(all(is.finite(res$flow_adj)))
})

test_that("internal frequentist scaffold can use lme4 for a mixed model when available", {
  testthat::skip_if_not_installed("lme4")
  toy <- make_multilevel_scenario_toy(periods = c("t1", "t2"))

  res <- suppressWarnings(
    adjust_multilevel_bayes(
      mpd_od_df = toy$mpd_od,
      coverage_df = toy$coverage,
      covariates_df = toy$covariates,
      distance_df = toy$distance,
      model_engine = "frequentist",
      scenario = "s2",
      random_intercept = "origin",
      mobility_formula = ~ log_distance + mpd_time + (1 + log_distance | origin),
      bias_formula = ~ bias_e_origin
    )
  )

  expect_equal(attr(res, "backend"), "frequentist_dev")
  expect_equal(attr(res, "model_engine"), "frequentist")
  expect_equal(attr(res, "random_intercept"), "origin")
  expect_true("(1 + log_distance | origin)" %in% attr(res, "model_terms")$formula_random_effects)
  expect_true(all(is.finite(res$flow_adj)))
})

test_that("formula validation reports missing prepared covariates", {
  toy <- make_multilevel_scenario_toy()

  expect_error(
    adjust_multilevel_bayes(
      mpd_od_df = toy$mpd_od,
      coverage_df = toy$coverage,
      covariates_df = toy$covariates,
      distance_df = toy$distance,
      model_engine = "frequentist",
      scenario = "s1",
      random_intercept = "none",
      mobility_formula = ~ missing_covariate_o,
      bias_formula = ~ bias_e_origin
    ),
    "missing_covariate_o"
  )
})

test_that("split bias formula validates zero-bias counterfactual variables", {
  toy <- make_multilevel_scenario_toy(sources = c("src1", "src2"))

  expect_error(
    adjust_multilevel_bayes(
      mpd_od_df = toy$mpd_od,
      coverage_df = toy$coverage,
      covariates_df = toy$covariates,
      distance_df = toy$distance,
      model_engine = "frequentist",
      scenario = "s3",
      random_intercept = "none",
      mobility_formula = ~ log_distance,
      bias_formula = ~ mpd_source
    ),
    "zero-bias counterfactual"
  )
})

# Independent reference for the zero-bias counterfactual: refit the full model with glm() and
# predict from the first coefficients, which belong to the `mobility` design.
glm_counterfactual <- function(res, formula, mobility, offset = 0) {
  data <- attr(res, "model")$data
  x <- stats::model.matrix(mobility, res)
  b <- stats::coef(suppressWarnings(stats::glm(formula, family = stats::poisson(), data = data)))
  as.numeric(exp(x %*% b[seq_len(ncol(x))] + offset))
}

fit_toy_counterfactual <- function(toy, ...) {
  suppressWarnings(adjust_multilevel_bayes(
    mpd_od_df = toy$mpd_od,
    coverage_df = toy$coverage,
    covariates_df = toy$covariates,
    distance_df = toy$distance,
    model_engine = "frequentist",
    scenario = "s1",
    random_intercept = "none",
    target_scale = "mpd_counterfactual",
    ...
  ))
}

test_that("split bias formula keeps text categories that modify a numeric bias variable", {
  toy <- make_multilevel_scenario_toy(sources = c("src1", "src2"))

  # Setting the numeric bias variable to zero removes the term. A text category on its own
  # is still an error.
  fit <- function(mobility_formula, bias_formula) {
    suppressWarnings(adjust_multilevel_bayes(
      mpd_od_df = toy$mpd_od,
      coverage_df = toy$coverage,
      covariates_df = toy$covariates,
      distance_df = toy$distance,
      model_engine = "frequentist",
      scenario = "s3",
      random_intercept = "none",
      target_scale = "mpd_counterfactual",
      mobility_formula = mobility_formula,
      bias_formula = bias_formula
    ))
  }
  res <- fit(~ log_distance, ~ bias_e_origin + bias_e_origin:mpd_source)
  expect_equal(res$flow_adj, glm_counterfactual(
    res, flow ~ log_distance + bias_e_origin + bias_e_origin:mpd_source, ~ log_distance
  ))
  res <- fit(~ log_distance + mpd_source, ~ bias_e_origin:mpd_source)
  expect_equal(res$flow_adj, glm_counterfactual(
    res, flow ~ log_distance + mpd_source + bias_e_origin:mpd_source,
    ~ log_distance + mpd_source
  ))
  expect_error(
    fit(~ log_distance, ~ bias_e_origin * mpd_source),
    "must be numeric, integer, or logical"
  )
})

test_that("counterfactual sets only bias variables to zero, keeping mobility terms", {
  toy <- make_multilevel_scenario_toy()

  res <- fit_toy_counterfactual(
    toy,
    mobility_formula = ~ log_distance,
    bias_formula = ~ bias_e_origin + bias_e_origin:log_distance
  )
  expect_equal(res$flow_adj, glm_counterfactual(
    res, flow ~ log_distance + bias_e_origin + bias_e_origin:log_distance, ~ log_distance
  ))

  res <- fit_toy_counterfactual(
    toy,
    mobility_formula = ~ offset(log_distance),
    bias_formula = ~ bias_e_origin + bias_e_origin:log_distance
  )
  expect_equal(res$flow_adj, glm_counterfactual(
    res, flow ~ offset(log_distance) + bias_e_origin + bias_e_origin:log_distance, ~ 1,
    offset = res$log_distance
  ))

  my_square <- function(x) x^2
  for (formula in list(
    flow ~ log_distance + I(bias_e_origin^2),
    flow ~ log_distance + bias_e_origin + bias_e_origin:log1p(log_distance),
    flow ~ log_distance + my_square(bias_e_origin)
  )) {
    res <- fit_toy_counterfactual(toy, formula = formula)
    expect_equal(res$flow_adj, glm_counterfactual(res, formula, ~ log_distance))
  }
  res <- fit_toy_counterfactual(
    toy,
    formula = flow ~ splines::ns(log_distance, df = 2) + bias_e_origin
  )
  expect_equal(res$flow_adj, glm_counterfactual(
    res, flow ~ splines::ns(log_distance, df = 2) + bias_e_origin,
    ~ splines::ns(log_distance, df = 2)
  ))
  res <- fit_toy_counterfactual(
    toy,
    mobility_formula = ~ log_distance + bias_e_origin - bias_e_origin,
    bias_formula = ~ bias_e_origin
  )
  expect_equal(res$flow_adj, glm_counterfactual(
    res, flow ~ log_distance + bias_e_origin, ~ log_distance
  ))

  # Factor levels follow the rows the fit uses: log(eligible) drops the only row with level
  # -1, so 0 is the reference level and zeroing removes the bias term.
  level_toy <- toy
  level_toy$mpd_od$eligible <- c(-1, 1, 1, 4, 4, 4, 9, 9, 9)
  level_toy$mpd_od$exposed <- c(-1, 0, 1, 1, 0, 1, 0, 1, 0)
  res <- fit_toy_counterfactual(
    level_toy,
    mobility_formula = ~ log(eligible),
    bias_formula = ~ factor(exposed, levels = c(-1, 0, 1))
  )
  data <- attr(res, "model")$data
  b <- stats::coef(stats::glm(
    flow ~ log(eligible) + factor(exposed, levels = c(-1, 0, 1)),
    family = stats::poisson(),
    data = data[-1, ]
  ))
  expect_equal(res$flow_adj[-1], as.numeric(exp(b[[1]] + b[[2]] * log(data$eligible[-1]))))

  # The fitting rows also follow random-effect expressions.
  res <- fit_toy_counterfactual(
    level_toy,
    mobility_formula = ~ log_distance + (0 + log(eligible) | origin),
    bias_formula = ~ factor(exposed, levels = c(-1, 0, 1))
  )
  b <- lme4::fixef(attr(res, "model"))
  expect_equal(res$flow_adj, as.numeric(exp(b[[1]] + b[["log_distance"]] * res$log_distance)))

  # `scale()` is centred on all fitting rows, as in the fit, before log(eligible) drops row 1:
  # here zero is the centre, so zeroing removes the bias term.
  scale_toy <- level_toy
  scale_toy$mpd_od$exposed <- c(8, -2, 0, -2, 0, -2, 0, -2, 0)
  res <- fit_toy_counterfactual(
    scale_toy,
    mobility_formula = ~ log(eligible),
    bias_formula = ~ scale(exposed)
  )
  data <- attr(res, "model")$data
  b <- stats::coef(suppressWarnings(stats::glm(
    flow ~ log(eligible) + scale(exposed),
    family = stats::poisson(),
    data = data
  )))
  expect_equal(res$flow_adj[-1], as.numeric(exp(b[[1]] + b[[2]] * log(data$eligible[-1]))))

  # The fitting rows also follow the response: the only row with level -1 has an NA response.
  response_toy <- toy
  response_toy$mpd_od$flow <- c(0L, 14L, 9L, 16L, 6L, 18L, 8L, 19L, 7L)
  response_toy$mpd_od$exposed <- c(-1, 0, 1, 1, 0, 1, 0, 1, 0)
  formula <- ifelse(flow == 0, NA_real_, flow) ~ log_distance + factor(exposed)
  res <- fit_toy_counterfactual(
    response_toy,
    formula = ifelse(flow == 0, NA_real_, flow) ~ log_distance +
      factor(sign(bias_e_origin) * exposed)
  )
  data <- attr(res, "model")$data
  b <- stats::coef(stats::glm(formula, family = stats::poisson(), data = data))
  expect_equal(res$flow_adj, as.numeric(exp(b[[1]] + b[[2]] * data$log_distance)))

  # Logical bias variables keep the fitted contrast coding: with one baseline per origin
  # and no intercept, `exposed = FALSE` is still the reference.
  exposed_toy <- toy
  exposed_toy$mpd_od$exposed <- c(FALSE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, TRUE)
  res <- fit_toy_counterfactual(
    exposed_toy,
    mobility_formula = ~ 0 + origin + log_distance,
    bias_formula = ~ exposed
  )
  expect_equal(res$flow_adj, glm_counterfactual(
    res, flow ~ 0 + origin + log_distance + exposed, ~ 0 + origin + log_distance
  ))

  # A bias factor level seen only in the prediction grid does not matter once it is zeroed.
  grid_toy <- make_multilevel_scenario_toy(zero_filled = TRUE)
  grid_toy$mpd_od$exposed <- c(rep(0:1, 4), 2)
  res <- fit_toy_counterfactual(
    grid_toy,
    mobility_formula = ~ log_distance,
    bias_formula = ~ factor(exposed),
    prediction_scope = "complete_grid"
  )
  expect_equal(nrow(res), 9L)
  expect_equal(res$flow_adj, glm_counterfactual(
    res, flow ~ log_distance + factor(exposed), ~ log_distance
  ))
})

test_that("counterfactual treats lme4 covariance wrappers as random-effect terms", {
  fixed <- debiasR:::.multilevel_fixed_effect_formula(
    flow ~ x + diag(1 + x | g) + cs(0 + x | g, hom = TRUE) + cs(hom = TRUE, 0 + x | k) +
      (1 | h) + (0 + x || h) + offset(z)
  )
  expect_equal(attr(stats::terms(fixed), "term.labels"), "x")
  expect_equal(all.vars(fixed), c("x", "z"))
  # A logical `|` that is not written as a bar stays a fixed-effect term, as in the fit.
  fixed <- debiasR:::.multilevel_fixed_effect_formula(flow ~ I(x * base::`|`(x > 0, FALSE)))
  expect_length(attr(stats::terms(fixed), "term.labels"), 1L)

  # lme4 2.0-1 stops on the `cs()` and `ar1()` fits of this toy.
  testthat::skip_if_not_installed("lme4", minimum_version = "2.1-0")
  toy <- make_multilevel_scenario_toy(sources = c("src1", "src2"), periods = c("t1", "t2"))
  fit <- function(...) {
    suppressWarnings(adjust_multilevel_bayes(
      mpd_od_df = toy$mpd_od,
      coverage_df = toy$coverage,
      covariates_df = toy$covariates,
      distance_df = toy$distance,
      model_engine = "frequentist",
      random_intercept = "none",
      target_scale = "mpd_counterfactual",
      ...
    ))
  }
  # Reference: the fitted fixed effects of the mobility terms, without the bias terms and
  # the random effects.
  expect_mobility_flow <- function(res, bias_terms) {
    b <- lme4::fixef(attr(res, "model"))
    expect_setequal(names(b), c("(Intercept)", "log_distance", bias_terms))
    expect_equal(
      res$flow_adj,
      as.numeric(exp(b[["(Intercept)"]] + b[["log_distance"]] * res$log_distance))
    )
  }

  # The number of covariance parameters shows that lme4 fitted the requested structure: an
  # unstructured covariance of two terms has three.
  covariance_parameters <- c(
    "diag(1 + log_distance | origin)" = 2,
    "diag(1 + log_distance | origin, hom = TRUE)" = 1,
    "diag(1 + bias_e_origin | destination)" = 2,
    "cs(1 + bias_e_origin | destination)" = 3,
    "us(1 + bias_e_origin | destination)" = 3,
    "ar1(0 + mpd_time | origin)" = 2
  )
  for (random in names(covariance_parameters)) {
    res <- fit(
      mobility_formula = stats::reformulate(c("log_distance", random)),
      bias_formula = ~ bias_e_origin + bias_e_origin:log_distance
    )
    expect_mobility_flow(res, c("bias_e_origin", "log_distance:bias_e_origin"))
    expect_length(lme4::getME(attr(res, "model"), "par"), covariance_parameters[[random]])
  }
  res <- fit(
    mobility_formula = ~ log_distance,
    bias_formula = ~ bias_e_origin + diag(1 + bias_e_origin | destination)
  )
  expect_mobility_flow(res, "bias_e_origin")
  res <- fit(
    formula = flow ~ log_distance + bias_e_origin + cs(1 + bias_e_origin | destination)
  )
  expect_mobility_flow(res, "bias_e_origin")

  # lme4 fits an unstructured covariance when the random-effect term is not the first
  # argument, and reads any other call around a bar as a random-effect term.
  for (random in c(
    "diag(hom = TRUE, 1 + log_distance | origin)",
    "ifelse(log_distance > 1 | bias_e_origin > 0, 1, 0)"
  )) {
    expect_error(
      fit(formula = stats::reformulate(
        c("log_distance", "(1 | origin:mpd_source)", random), response = "flow"
      )),
      "random-effect term as the first argument"
    )
  }

  # A wrapped random effect does not hide a bias term that zeroing cannot remove.
  expect_error(
    fit(
      mobility_formula = ~ log_distance + diag(1 + log_distance | origin),
      bias_formula = ~ poly(bias_e_origin, 2)
    ),
    "does not remove these bias term"
  )

  # The fitting rows follow the expressions inside a wrapper too: log(eligible) drops the
  # only row with level -1, so 0 is the reference level and zeroing removes the bias term.
  level_toy <- make_multilevel_scenario_toy()
  level_toy$mpd_od$eligible <- c(-1, 1, 1, 4, 4, 4, 9, 9, 9)
  level_toy$mpd_od$exposed <- c(-1, 0, 1, 1, 0, 1, 0, 1, 0)
  res <- fit_toy_counterfactual(
    level_toy,
    formula = flow ~ log_distance + diag(0 + log(eligible) | origin) +
      factor(sign(bias_e_origin) * exposed)
  )
  b <- lme4::fixef(attr(res, "model"))
  expect_equal(res$flow_adj, as.numeric(exp(b[[1]] + b[["log_distance"]] * res$log_distance)))
})

test_that("formulas the fitting engine would not honour are errors before fitting", {
  toy <- make_multilevel_scenario_toy(sources = c("src1", "src2"), periods = c("t1", "t2"))
  # One unobserved pair, so a complete grid predicts a row that is not in the fit.
  grid_toy <- toy
  grid_toy$mpd_od$mpd_observed[3] <- FALSE
  grid_toy$mpd_od$mpd_zero_filled[3] <- TRUE
  grid_toy$mpd_od$mpd_row_status[3] <- "zero_filled"
  grid_toy$mpd_od$flow[3] <- 0L
  fit <- function(..., toy_data = toy) {
    suppressWarnings(adjust_multilevel_bayes(
      mpd_od_df = toy_data$mpd_od,
      coverage_df = toy_data$coverage,
      covariates_df = toy_data$covariates,
      distance_df = toy_data$distance,
      random_intercept = "none",
      ...
    ))
  }

  # rstanarm fits an unstructured covariance for `diag(x | g)` and brms cannot parse it.
  wrapper <- "Covariance-structure wrappers"
  for (backend in c("rstanarm", "brms")) {
    expect_error(
      fit(
        model_engine = "bayesian",
        backend = backend,
        mobility_formula = ~ log_distance + diag(1 + log_distance | origin),
        bias_formula = ~ bias_e_origin
      ),
      wrapper
    )
  }
  for (wrapped in list(
    flow ~ x + cs(1 + x | g, hom = TRUE),
    flow ~ x + cs(hom = TRUE, 1 + x | g),
    flow ~ x + us(1 + x | g)
  )) {
    expect_error(
      debiasR:::.validate_multilevel_covariance_wrappers(wrapped, supported = FALSE),
      wrapper
    )
  }
  expect_true(debiasR:::.validate_multilevel_covariance_wrappers(
    flow ~ x + (1 | g) + (0 + x || g) + offset(z) + I(x * base::`|`(x > 0, FALSE)),
    supported = FALSE
  ))
  expect_true(debiasR:::.validate_multilevel_covariance_wrappers(
    flow ~ x + (1 | g) + diag(1 + x | h, hom = TRUE) + ar1(0 + x | k),
    supported = TRUE
  ))
  # lme4 reads `hom` by name only, not for `us()`, and the random-effect term by position
  # only.
  for (unread in list(
    flow ~ x + diag(hom = TRUE, 1 + x | g),
    flow ~ x + diag(1 + x | g, TRUE),
    flow ~ x + diag(re = 1 + x | g, hom = TRUE),
    flow ~ x + us(1 + x | g, hom = TRUE),
    flow ~ x + (1 | g) + ifelse(x > 1 | z > 0, 1, 0)
  )) {
    expect_error(
      debiasR:::.validate_multilevel_covariance_wrappers(unread, supported = TRUE),
      "random-effect term as the first argument"
    )
  }
  # The fitting engine still fits a random-effect term that the formula removes with `-`.
  for (removed in list(
    flow ~ x - (1 | g),
    flow ~ x + (1 | h) - diag(1 + x | g),
    flow ~ x - (1 + x | g) + diag(1 + x | g)
  )) {
    for (supported in c(TRUE, FALSE)) {
      expect_error(
        debiasR:::.validate_multilevel_covariance_wrappers(removed, supported = supported),
        "must be added as whole terms"
      )
    }
  }

  # Prediction evaluates offsets again on the prediction rows, where an offset centred on
  # the rows present no longer has its fitted values.
  for (engine in c("frequentist", "bayesian")) {
    for (mobility_formula in list(
      ~ offset(scale(log_distance)),
      ~ offset(log_distance - mean(log_distance)),
      ~ offset(1e8 + log_distance - mean(log_distance)),
      ~ I(log_distance - mean(log_distance))
    )) {
      expect_error(
        fit(
          toy_data = grid_toy,
          model_engine = engine,
          prediction_scope = "complete_grid",
          mobility_formula = mobility_formula,
          bias_formula = ~ bias_e_origin
        ),
        "the values they had in the fit"
      )
    }
  }
  # The counterfactual sets the bias variables to zero, here `exposure`, which a mobility
  # term or offset reads without naming it.
  exposure_toy <- toy
  exposure_toy$mpd_od$exposure <- 3:38
  for (engine in c("frequentist", "bayesian")) {
    for (mobility_formula in list(~ offset(log(get("exposure"))), ~ log(get("exposure")))) {
      expect_error(
        fit(
          toy_data = exposure_toy,
          model_engine = engine,
          mobility_formula = mobility_formula,
          bias_formula = ~ bias_e_origin + bias_e_origin:exposure
        ),
        "changes another term or an `offset\\(\\)` term"
      )
    }
  }
  res <- fit(
    toy_data = exposure_toy,
    model_engine = "frequentist",
    mobility_formula = ~ offset(log(exposure)),
    bias_formula = ~ bias_e_origin:mpd_source
  )
  expect_equal(res$flow_adj, exp(stats::coef(attr(res, "model"))[[1]]) * 3:38)
  # `scale()` and `poly()` terms keep their fitted centre and basis in the prediction.
  res <- fit(
    toy_data = grid_toy,
    model_engine = "frequentist",
    prediction_scope = "complete_grid",
    formula = flow ~ scale(log_distance) + poly(rural_pct_o, 2)
  )
  expect_equal(res$flow_adj[res$mpd_observed], as.numeric(stats::fitted(attr(res, "model"))))
  # With the fitted rows as the prediction rows, such an offset is the fitted one.
  res <- fit(model_engine = "frequentist", formula = flow ~ offset(scale(log_distance)))
  expect_equal(res$flow_adj, as.numeric(stats::fitted(attr(res, "model"))))
  rows <- data.frame(
    x = 1:6, z = c(2, 9, 4, 7, 1, 3), mpd_observed = rep(c(TRUE, FALSE), c(4, 2))
  )
  expect_true(debiasR:::.validate_multilevel_prediction_terms(
    flow ~ x + offset(log(z)) + offset(z / 2) + (1 | g), rows[1:4, ], rows
  ))

  # The true-flow prediction sets the coverage offset column to zero, which would also remove
  # a user offset on that column.
  true_flow <- function(...) {
    fit(
      target_scale = "true_flow",
      observation_model = "coverage_offset",
      bias_formula = ~ 0,
      ...
    )
  }
  for (engine in c("frequentist", "bayesian")) {
    for (mobility_formula in list(
      ~ offset(log_observation_probability),
      ~ offset(2 * log_observation_probability),
      ~ offset(2 * get("log_observation_probability")),
      ~ offset(1e8 + 0.4 * log_observation_probability)
    )) {
      expect_error(
        true_flow(model_engine = engine, mobility_formula = mobility_formula),
        "would be removed along with it"
      )
    }
  }
  res <- true_flow(
    model_engine = "frequentist",
    mobility_formula = ~ offset(2 * log(observation_probability))
  )
  expect_equal(
    res$flow_adj,
    exp(stats::coef(attr(res, "model"))[[1]] + 2 * res$log_observation_probability)
  )

  # The latent backend builds its designs without offsets.
  testthat::skip_if_not_installed("rstan")
  expect_error(
    fit(
      model_engine = "bayesian",
      observation_model = "latent_two_level",
      target_scale = "true_flow",
      mobility_formula = ~ offset(log_distance),
      bias_formula = ~ bias_e_origin
    ),
    "not supported by `observation_model = 'latent_two_level'`"
  )
})

test_that("counterfactual stops when zeroing bias variables cannot remove the bias terms", {
  toy <- make_multilevel_scenario_toy()
  logical_toy <- toy
  logical_toy$mpd_od$exposed <- rep(c(TRUE, FALSE, TRUE), 3)
  not_removed <- "does not remove these bias term"

  expect_error(
    fit_toy_counterfactual(toy, formula = flow ~ log_distance + poly(bias_e_origin, 2)),
    not_removed
  )
  expect_error(
    fit_toy_counterfactual(toy, formula = flow ~ log_distance + log(bias_e_origin)),
    not_removed
  )
  expect_error(
    fit_toy_counterfactual(toy, formula = flow ~ log_distance + I(1 - bias_e_origin + 0)),
    not_removed
  )
  expect_error(
    fit_toy_counterfactual(
      toy,
      formula = flow ~ log_distance + I(bias_e_origin / sqrt(bias_e_origin))
    ),
    not_removed
  )
  expect_error(
    fit_toy_counterfactual(
      toy,
      mobility_formula = ~ log_distance,
      bias_formula = ~ I(1 - coverage_rate_o)
    ),
    not_removed
  )
  expect_error(
    fit_toy_counterfactual(
      logical_toy,
      mobility_formula = ~ 0 + log_distance,
      bias_formula = ~ exposed
    ),
    not_removed
  )
  # Prediction keeps the fitted sum contrast, so zero is not the reference level.
  contrast_toy <- toy
  contrast_toy$mpd_od$exposed <- rep(0:1, length.out = 9)
  expect_error(
    fit_toy_counterfactual(
      contrast_toy,
      mobility_formula = ~ log_distance,
      bias_formula = ~ C(factor(exposed, levels = 0:1), "contr.sum")
    ),
    not_removed
  )
  expect_error(
    fit_toy_counterfactual(
      toy,
      mobility_formula = ~ rural_pct_o + log_distance,
      bias_formula = ~ bias_e_origin + rural_pct_o
    ),
    "also in `mobility_formula`"
  )
  for (bias_formula in list(
    ~ bias_e_origin * log_distance - log_distance,
    ~ 0 + bias_e_origin
  )) {
    expect_error(
      fit_toy_counterfactual(
        toy,
        mobility_formula = ~ log_distance,
        bias_formula = bias_formula
      ),
      "changes `mobility_formula` term"
    )
  }
  # An intercept that only `bias_formula` adds belongs to the bias part.
  baseline_toy <- toy
  baseline_toy$mpd_od$baseline <- seq(10, 26, 2)
  expect_error(
    fit_toy_counterfactual(
      baseline_toy,
      mobility_formula = ~ 0 + offset(log(baseline)),
      bias_formula = ~ 1
    ),
    "changes `mobility_formula` term"
  )
  # A `log(0)` offset on the unobserved grid row still gives a prediction, so its undefined
  # bias column counts.
  grid_toy <- make_multilevel_scenario_toy(zero_filled = TRUE)
  grid_toy$mpd_od$eligible <- c(2, 3, 4, 2, 3, 4, 2, 3, 0)
  grid_toy$mpd_od$exposed <- c(1, 0, 2, 1, 3, 0, 2, 1, 0)
  expect_error(
    fit_toy_counterfactual(
      grid_toy,
      mobility_formula = ~ log_distance + offset(log(eligible)),
      bias_formula = ~ I(exposed / eligible),
      prediction_scope = "complete_grid"
    ),
    not_removed
  )
  # The fit drops `sqrt(eligible - 1)`, which is zero on the fitting rows, and still predicts
  # the grid row where it is undefined, so the bias column must be zero there too.
  grid_toy$mpd_od$eligible <- c(rep(1, 8), 0)
  expect_error(
    fit_toy_counterfactual(
      grid_toy,
      mobility_formula = ~ log_distance + sqrt(eligible - 1),
      bias_formula = ~ I(exposed + (eligible == 0)),
      prediction_scope = "complete_grid"
    ),
    not_removed
  )
  # Centred on all fitting rows, zero is no longer the centre of `scale(exposed)`.
  scale_toy <- toy
  scale_toy$mpd_od$eligible <- c(-1, 1, 1, 4, 4, 4, 9, 9, 9)
  scale_toy$mpd_od$exposed <- c(8, -1, 1, -1, 1, -1, 1, -1, 1)
  expect_error(
    fit_toy_counterfactual(
      scale_toy,
      mobility_formula = ~ log(eligible),
      bias_formula = ~ scale(exposed)
    ),
    not_removed
  )
  for (bias_formula in list(
    ~ offset(rep(log(2), 9)),
    ~ offset(log(bias_e_origin)) + bias_e_origin
  )) {
    expect_error(
      fit_toy_counterfactual(
        toy,
        mobility_formula = ~ log_distance,
        bias_formula = bias_formula
      ),
      "`offset\\(\\)` terms in `bias_formula`"
    )
  }
  expect_error(
    fit_toy_counterfactual(
      toy,
      formula = flow ~ log_distance + offset(bias_e_origin) + bias_e_origin
    ),
    "`offset\\(\\)` terms in `formula` that use `bias_e_origin`"
  )
})

test_that("split formula works when no area covariates are required", {
  data(simulated_mpd.od)
  data(simulated_coverage)

  res <- suppressWarnings(
    adjust_multilevel_bayes(
      mpd_od_df = simulated_mpd.od,
      coverage_df = simulated_coverage,
      covariates_df = NULL,
      model_engine = "frequentist",
      random_intercept = "none",
      mobility_formula = ~ log_distance,
      bias_formula = ~ bias_e_origin
    )
  )

  expect_s3_class(res, "tbl_df")
  expect_equal(attr(res, "model_terms")$formula_source, "split_formula")
  expect_equal(attr(res, "bias_terms"), "bias_e_origin")
  expect_true(all(is.finite(res$flow_adj)))
})

test_that("internal frequentist scaffold rejects unsupported zero-inflated families", {
  toy <- make_multilevel_scenario_toy()

  expect_error(
    adjust_multilevel_bayes(
      mpd_od_df = toy$mpd_od,
      coverage_df = toy$coverage,
      covariates_df = toy$covariates,
      distance_df = toy$distance,
      model_engine = "frequentist",
      scenario = "s1",
      random_intercept = "none",
      model_family = "zip"
    ),
    "supports only Poisson and negative-binomial"
  )
})
