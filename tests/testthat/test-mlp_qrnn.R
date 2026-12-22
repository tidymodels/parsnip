test_that("qrnn activation and derivative functions are passed to mcqrnn.fit()", {
  skip_if_not_installed("qrnn")

  set.seed(1)
  dat <- data.frame(
    y = rnorm(30),
    x1 = rnorm(30),
    x2 = rnorm(30)
  )

  for (act in c("sigmoid", "elu", "relu", "softplus")) {
    captured <- NULL
    local_mocked_bindings(
      mcqrnn.fit = function(...) {
        captured <<- list(...)
        structure(list(mocked = TRUE), class = "mcqrnn_mock")
      },
      .package = "qrnn"
    )

    spec <-
      mlp(hidden_units = 2, epochs = 5, activation = act) |>
      set_engine("qrnn", n.trials = 1) |>
      set_mode("quantile regression", quantile_levels = c(0.1, 0.5, 0.9))

    res <- fit(spec, y ~ ., data = dat)
    expect_s3_class(res, "model_fit")
    expect_identical(captured[["Th"]], getFromNamespace(act, "qrnn"))
    expect_identical(
      captured[["Th.prime"]],
      getFromNamespace(paste0(act, ".prime"), "qrnn")
    )
  }
})

test_that("qrnn execution works with sigmoid and non-sigmoid activations", {
  skip_if_not_installed("qrnn")

  set.seed(48121)
  dat <- data.frame(
    y = rnorm(60),
    x1 = rnorm(60),
    x2 = rnorm(60)
  )

  for (act in c("sigmoid", "elu", "relu", "softplus")) {
    spec <-
      mlp(hidden_units = 2, epochs = 10, activation = act) |>
      set_engine("qrnn", n.trials = 1) |>
      set_mode("quantile regression", quantile_levels = c(0.25, 0.75))

    set.seed(48121)
    fitted <- expect_no_condition(fit(spec, y ~ ., data = dat))
    preds <- predict(fitted, new_data = dat[1:5, ])
    expect_named(preds, ".pred_quantile")
    expect_equal(nrow(preds), 5L)
  }
})

test_that("qrnn accepts function-valued Th and Th.prime and errors on unknown names", {
  skip_if_not_installed("qrnn")

  set.seed(1)
  dat <- data.frame(y = rnorm(30), x1 = rnorm(30))

  captured <- NULL
  local_mocked_bindings(
    mcqrnn.fit = function(...) {
      captured <<- list(...)
      structure(list(mocked = TRUE), class = "mcqrnn_mock")
    },
    .package = "qrnn"
  )

  custom_fn <- function(x) x
  custom_prime <- function(x) rep(1, length(x))

  spec_fn <-
    mlp(hidden_units = 2, epochs = 5, activation = custom_fn) |>
    set_engine("qrnn", Th.prime = custom_prime) |>
    set_mode("quantile regression", quantile_levels = c(0.2, 0.8))

  expect_no_condition(fit(spec_fn, y ~ ., data = dat))
  expect_identical(captured[["Th"]], custom_fn)
  expect_identical(captured[["Th.prime"]], custom_prime)

  # Also verify direct mcqrnn_train() call with function-valued Th/Th.prime
  expect_no_condition(
    mcqrnn_train(
      x = as.matrix(dat["x1"]),
      y = dat$y,
      Th = custom_fn,
      Th.prime = custom_prime,
      trace = FALSE,
      tau = c(0.2, 0.8)
    )
  )
  expect_identical(captured[["Th"]], custom_fn)
  expect_identical(captured[["Th.prime"]], custom_prime)

  spec_bad_act <-
    mlp(hidden_units = 2, epochs = 5, activation = "not_an_activation") |>
    set_engine("qrnn") |>
    set_mode("quantile regression", quantile_levels = c(0.2, 0.8))

  expect_error(
    fit(spec_bad_act, y ~ ., data = dat),
    "Could not find an activation function"
  )

  spec_bad_deriv <-
    mlp(hidden_units = 2, epochs = 5, activation = "softmax") |>
    set_engine("qrnn") |>
    set_mode("quantile regression", quantile_levels = c(0.2, 0.8))

  expect_error(
    fit(spec_bad_deriv, y ~ ., data = dat),
    "Could not find an activation gradient function"
  )
})

test_that("qrnn drops adam-only arguments with a warning unless n.hidden2 and method = 'adam'", {
  skip_if_not_installed("qrnn")

  set.seed(48121)
  dat <- data.frame(
    y = rnorm(60),
    x1 = rnorm(60),
    x2 = rnorm(60)
  )

  # Single hidden layer, default method
  spec_1layer <-
    mlp(hidden_units = 2, epochs = 10, learn_rate = 0.01) |>
    set_engine("qrnn", n.trials = 1) |>
    set_mode("quantile regression", quantile_levels = c(0.25, 0.75))

  set.seed(48121)
  expect_warning(
    res_1layer <- fit(spec_1layer, y ~ ., data = dat),
    class = "parsnip_qrnn_adam_arg_warning"
  )
  expect_s3_class(res_1layer, "model_fit")

  # Single hidden layer, method = "adam" (ignored by qrnn::mcqrnn.fit)
  spec_1layer_adam <-
    mlp(hidden_units = 2, epochs = 10, learn_rate = 0.01) |>
    set_engine("qrnn", n.trials = 1, method = "adam", minibatch = 20) |>
    set_mode("quantile regression", quantile_levels = c(0.25, 0.75))

  set.seed(48121)
  expect_warning(
    res_1layer_adam <- fit(spec_1layer_adam, y ~ ., data = dat),
    class = "parsnip_qrnn_adam_arg_warning"
  )
  expect_s3_class(res_1layer_adam, "model_fit")

  # Two hidden layers, default method ("nlm")
  spec_2layer_nlm <-
    mlp(hidden_units = 2, epochs = 10, learn_rate = 0.01) |>
    set_engine("qrnn", n.trials = 1, n.hidden2 = 2) |>
    set_mode("quantile regression", quantile_levels = c(0.25, 0.75))

  set.seed(48121)
  expect_warning(
    res_2layer_nlm <- fit(spec_2layer_nlm, y ~ ., data = dat),
    class = "parsnip_qrnn_adam_arg_warning"
  )
  expect_s3_class(res_2layer_nlm, "model_fit")

  # Two hidden layers with method = "adam": learn_rate is passed through without warning
  captured <- NULL
  local_mocked_bindings(
    mcqrnn.fit = function(...) {
      captured <<- list(...)
      structure(list(mocked = TRUE), class = "mcqrnn_mock")
    },
    .package = "qrnn"
  )

  spec_2layer_adam <-
    mlp(hidden_units = 2, epochs = 10, learn_rate = 0.05) |>
    set_engine(
      "qrnn",
      n.trials = 1,
      n.hidden2 = 2,
      method = "adam",
      minibatch = 16,
      iterbreak = 5
    ) |>
    set_mode("quantile regression", quantile_levels = c(0.25, 0.75))

  expect_no_condition(fit(spec_2layer_adam, y ~ ., data = dat))
  expect_equal(captured$alpha, 0.05)
  expect_equal(captured$n.hidden2, 2)
  expect_equal(captured$method, "adam")
  expect_equal(captured$minibatch, 16)
  expect_equal(captured$iterbreak, 5)
})
