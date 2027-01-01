skip_if_not_installed("modeldata")

hpc <- hpc_data[1:150, c(2:5, 8)] |> as.data.frame()

test_that('bad input', {
  expect_snapshot(
    error = TRUE,
    translate(null_model(mode = "regression") |> set_engine())
  )
  expect_snapshot(error = TRUE, translate(null_model() |> set_engine("wat?")))
  expect_warning(
    translate(
      null_model(mode = "regression") |>
        set_engine("parsnip", x = hpc[, 1:3], y = hpc$class)
    ),
    class = "parsnip_protected_arg_warning"
  )
})

# ------------------------------------------------------------------------------

num_pred <- names(hpc)[1:3]

# ------------------------------------------------------------------------------

test_that('nullmodel execution', {
  expect_no_condition(
    res <- fit(
      null_model(mode = "regression") |> set_engine("parsnip"),
      compounds ~ log(input_fields) + class,
      data = hpc
    )
  )
  expect_no_condition(
    res <- fit(
      null_model(mode = "regression"),
      compounds ~ log(input_fields) + class,
      data = hpc
    )
  )
  expect_no_condition(
    res <- fit_xy(
      null_model(mode = "regression") |> set_engine("parsnip"),
      x = hpc[, num_pred],
      y = hpc$num_pending
    )
  )
  expect_no_condition(
    res <- fit_xy(
      null_model(mode = "regression"),
      x = hpc[, num_pred],
      y = hpc$num_pending
    )
  )

  ## multivariate y

  expect_no_condition(
    res <- fit(
      null_model(mode = "regression") |> set_engine("parsnip"),
      cbind(compounds, input_fields) ~ .,
      data = hpc
    )
  )
  expect_no_condition(
    res <- fit(
      null_model(mode = "regression"),
      cbind(compounds, input_fields) ~ .,
      data = hpc
    )
  )
})

test_that('nullmodel prediction', {
  uni_pred <- tibble(.pred = rep(30.1, 5))
  inl_pred <- rep(30.1, 5)
  mw_pred <- tibble(gear = rep(3.6875, 5), carb = rep(2.8125, 5))

  res_xy <- fit_xy(
    null_model(mode = "regression") |> set_engine("parsnip"),
    x = hpc[, num_pred],
    y = hpc$num_pending
  )

  expect_equal(
    uni_pred,
    predict(res_xy, new_data = hpc[1:5, num_pred]),
    tolerance = 0.01
  )

  res_form <- fit(
    null_model(mode = "regression") |> set_engine("parsnip"),
    num_pending ~ log(compounds) + class,
    data = hpc
  )
  expect_equal(inl_pred, predict(res_form, hpc[1:5, ])$.pred, tolerance = 0.01)

  # Multivariate y
  res <- fit(
    null_model(mode = "regression") |> set_engine("parsnip"),
    cbind(gear, carb) ~ .,
    data = mtcars
  )

  expect_equal(
    setNames(mw_pred, paste0(".pred_", names(mw_pred))),
    predict(res, mtcars[1:5, ])
  )
})

test_that("quantile regression", {
  quantile_levels <- c(0.25, 0.5, 0.75)
  dat <- tibble(
    outcome = c(1:9, NA_real_),
    predictor = 1:10
  )
  expected <- quantile(
    dat$outcome,
    probs = quantile_levels,
    na.rm = TRUE
  )

  spec <-
    null_model() |>
    set_mode("quantile regression", quantile_levels = quantile_levels)

  expect_no_condition(
    fit_form <- fit(spec, outcome ~ predictor, data = dat)
  )
  expect_equal(fit_form$fit$value, expected)
  expect_equal(fit_form$fit$quantile_levels, quantile_levels)

  expect_no_condition(
    fit_xy <- fit_xy(spec, x = dat["predictor"], y = dat$outcome)
  )
  expect_equal(fit_xy$fit$value, expected)

  pred <- predict(fit_form, new_data = dat[1:3, ])
  expect_named(pred, ".pred_quantile")
  expect_s3_class(
    pred$.pred_quantile,
    c("quantile_pred", "vctrs_vctr", "list")
  )
  expect_equal(
    attr(pred$.pred_quantile, "quantile_levels"),
    quantile_levels
  )

  pred_long <- as_tibble(pred$.pred_quantile)
  expect_equal(pred_long$.pred_quantile, rep(unname(expected), 3))
  expect_equal(pred_long$.quantile_levels, rep(quantile_levels, 3))
  expect_equal(pred_long$.row, rep(1:3, each = length(quantile_levels)))
})

test_that("quantile regression with one quantile", {
  spec <-
    null_model() |>
    set_mode("quantile regression", quantile_levels = 0.5)

  fit <- fit(spec, mpg ~ ., data = mtcars)
  pred <- predict(fit, new_data = mtcars[1:2, ])

  expect_equal(fit$fit$value, quantile(mtcars$mpg, probs = 0.5))
  expect_equal(
    as_tibble(pred$.pred_quantile)$.pred_quantile,
    rep(median(mtcars$mpg), 2)
  )
})

# ------------------------------------------------------------------------------

test_that('classification', {
  expect_no_condition(
    null_model <- null_model(mode = "classification") |>
      set_engine("parsnip") |>
      fit(class ~ ., data = hpc)
  )
  expect_false(is.null(null_model$fit))
})

# ------------------------------------------------------------------------------

test_that("case weights - regression", {
  spec <- null_model(mode = "regression")
  wts <- seq_len(nrow(mtcars))

  # Frequency weights are the same as replicating the rows
  freq_fit <- fit(
    spec,
    mpg ~ disp,
    data = mtcars,
    case_weights = hardhat::frequency_weights(wts)
  )
  expect_equal(
    predict(freq_fit, mtcars[1:2, ])$.pred,
    rep(mean(rep(mtcars$mpg, wts)), 2)
  )

  # Importance weights are the same as intercept-only weighted least squares,
  # with missing outcomes removed along with their weights
  outcome <- replace(mtcars$mpg, 2, NA)
  imp_fit <- fit_xy(
    spec,
    x = mtcars["disp"],
    y = outcome,
    case_weights = hardhat::importance_weights(wts / 7)
  )
  wls_fit <- lm(outcome ~ 1, weights = wts / 7)
  expect_equal(predict(imp_fit, mtcars[1, ])$.pred, unname(coef(wls_fit)))

  multi_fit <- fit(
    spec,
    cbind(gear, carb) ~ .,
    data = mtcars,
    case_weights = hardhat::frequency_weights(wts)
  )
  expect_equal(
    multi_fit$fit$value,
    colMeans(mtcars[rep(seq_along(wts), wts), c("gear", "carb")])
  )
})

test_that("case weights - classification", {
  spec <- null_model(mode = "classification")
  x <- data.frame(x = 1:7)
  y <- factor(c("a", "a", "a", "b", "b", "c", NA), levels = letters[1:4])
  wts <- c(1L, 1L, 1L, 2L, 5L, 2L, 10L)
  ind <- rep(1:7, wts)

  wt_fit <- fit_xy(spec, x, y, case_weights = hardhat::frequency_weights(wts))
  replicated_fit <- fit_xy(spec, x[ind, , drop = FALSE], y[ind])

  # The weights change the most prevalent class from "a" to "b"
  expect_equal(fit_xy(spec, x, y)$fit$value, "a")
  expect_equal(wt_fit$fit$value, "b")
  expect_equal(predict(wt_fit, x), predict(replicated_fit, x))
  expect_equal(
    predict(wt_fit, x, type = "prob"),
    predict(replicated_fit, x, type = "prob")
  )
  expect_equal(unname(wt_fit$fit$pct), c(3, 7, 2, 0) / 12)
})

test_that("constant case weights give the unweighted results", {
  wts <- hardhat::importance_weights(rep(0.3, nrow(hpc)))

  for (mode in c("regression", "classification")) {
    form <- if (mode == "regression") compounds ~ . else class ~ .
    type <- if (mode == "regression") "numeric" else "prob"
    spec <- null_model(mode = mode)
    expect_equal(
      predict(fit(spec, form, hpc, case_weights = wts), hpc[1, ], type = type),
      predict(fit(spec, form, hpc), hpc[1, ], type = type)
    )
  }
})

test_that("unsupported or invalid case weights", {
  expect_true(case_weights_allowed(null_model(mode = "regression")))
  expect_true(case_weights_allowed(null_model(mode = "classification")))

  quant_spec <-
    null_model() |>
    set_mode("quantile regression", quantile_levels = 0.5)
  expect_snapshot(
    error = TRUE,
    fit(
      quant_spec,
      mpg ~ .,
      data = mtcars,
      case_weights = hardhat::importance_weights(mtcars$cyl)
    )
  )
  expect_snapshot(error = TRUE, {
    nullmodel(y = 1:3, weights = 1:3, quantile_levels = 0.5)
    nullmodel(y = 1:3, weights = 1:2)
    nullmodel(y = 1:3, weights = letters[1:3])
  })
})

# ------------------------------------------------------------------------------

test_that('null_model printing', {
  expect_snapshot(print(null_model(mode = "classification")))
  expect_snapshot(
    print(
      null_model(mode = "classification") |>
        set_engine("parsnip") |>
        translate()
    )
  )
})

test_that("check_args() works", {
  # Here for completeness, no checking is done
  expect_true(TRUE)
})

# ------------------------------------------------------------------------------

test_that("null_model works with sparse matrix data - regression", {
  skip_if_not_installed("sparsevctrs")

  # Make materialization of sparse vectors throw an error
  withr::local_options("sparsevctrs.verbose_materialize" = 3)

  hotel_data <- sparse_hotel_rates()

  spec <- null_model(mode = "regression") |>
    set_engine("parsnip")

  expect_no_error(
    null_fit <- fit_xy(spec, x = hotel_data[, -1], y = hotel_data[, 1])
  )

  expect_no_error(
    preds <- predict(null_fit, hotel_data)
  )

  # All predictions should be the mean of the outcome
  expect_true(all(preds$.pred == preds$.pred[1]))
})

test_that("null_model works with sparse matrix data - classification", {
  skip_if_not_installed("sparsevctrs")

  # Make materialization of sparse vectors throw an error
  withr::local_options("sparsevctrs.verbose_materialize" = 3)

  hotel_data <- sparse_hotel_rates()

  # Create a factor outcome for classification
  y_class <- factor(ifelse(
    hotel_data[, 1] > median(hotel_data[, 1]),
    "high",
    "low"
  ))

  spec <- null_model(mode = "classification") |>
    set_engine("parsnip")

  expect_no_error(
    null_fit <- fit_xy(spec, x = hotel_data[, -1], y = y_class)
  )

  expect_no_error(
    preds <- predict(null_fit, hotel_data)
  )

  # All predictions should be the same (most prevalent class)
  expect_true(all(preds$.pred_class == preds$.pred_class[1]))

  expect_no_error(
    probs <- predict(null_fit, hotel_data, type = "prob")
  )

  # All probability predictions should be identical
  expect_true(all(probs$.pred_high == probs$.pred_high[1]))
  expect_true(all(probs$.pred_low == probs$.pred_low[1]))
})

test_that("null_model works with sparse tibble data - regression", {
  skip_if_not_installed("sparsevctrs")

  # Make materialization of sparse vectors throw an error
  withr::local_options("sparsevctrs.verbose_materialize" = 3)

  hotel_data <- sparse_hotel_rates(tibble = TRUE)

  spec <- null_model(mode = "regression") |>
    set_engine("parsnip")

  expect_no_error(
    null_fit <- fit_xy(spec, x = hotel_data[, -1], y = hotel_data[, 1])
  )

  expect_no_error(
    preds <- predict(null_fit, hotel_data)
  )

  # All predictions should be the mean of the outcome
  expect_true(all(preds$.pred == preds$.pred[1]))
})
