test_that("NULL engines", {
  # See issue https://github.com/tidymodels/parsnip/issues/1242

  expect_snapshot(
    set_engine(nearest_neighbor(), NULL),
    error = TRUE
  )
})

test_that("missing and unsupported engines list mode/engine combinations", {
  tree <- decision_tree() |> set_mode("classification")

  expect_snapshot(set_engine(tree), error = TRUE)
  expect_snapshot(set_engine(tree, ""), error = TRUE)
  expect_snapshot(set_engine(tree, "unknown"), error = TRUE)

  expect_identical(set_engine(tree, "rpart")$engine, "rpart")
  expect_identical(set_engine(proportional_hazards(), "glmnet")$engine, "glmnet")
})
