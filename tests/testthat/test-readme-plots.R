# The satellite example mixes plotmath expressions and plain text labels.
test_that("a mathematical label cannot change later feature lookups", {
  variables <- c("forestProp_1km", "elev", "DevAll_P1km", "unmapped")
  labels <- label.feature(variables, new_labels = NULL)
  expect_true(is.expression(labels))
  expect_identical(labels[[2]], "Elevation (m)")
  expect_identical(labels[[4]], "unmapped")
  expect_true(is.call(labels[[1]]))
  expect_true(is.call(labels[[3]]))
})

test_that("the README summary wrappers render all satellite predictors", {
  predictors <- setdiff(names(dataXY_df), "diffcwv")
  x <- as.matrix(dataXY_df[1:100, predictors, with = FALSE])
  fit <- xgboost::xgb.train(
    params = list(objective = "reg:squarederror", nthread = 1L, max_depth = 3L),
    data = xgboost::xgb.DMatrix(x, label = dataXY_df[["diffcwv"]][1:100]),
    nrounds = 5L, verbose = 0
  )
  s <- shap.values(fit, x)
  from_scores <- shap.plot.summary.wrap2(s$shap_score, x)
  from_model <- shap.plot.summary.wrap1(fit, x)
  expect_identical(length(unique(from_scores$data$variable)), ncol(x))
  expect_equal(from_scores$data, from_model$data)
  expect_s3_class(ggplot2::ggplotGrob(from_scores), "gtable")
  expect_s3_class(ggplot2::ggplotGrob(from_model), "gtable")
})
