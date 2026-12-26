# Small models with fixed data let us check predictions without saved fixtures.
test_that("each XGBoost output reconstructs its own margin (#35)", {
  x <- as.matrix(iris[, 1:4])
  y <- as.integer(iris$Species) - 1L
  fit <- xgboost::xgb.train(
    params = list(objective = "multi:softprob", num_class = 3L, nthread = 1L),
    data = xgboost::xgb.DMatrix(x, label = y), nrounds = 5L, verbose = 0
  )
  expect_error(shap.values(fit, x), "class_index")
  expect_error(shap.prep(fit, X_train = x), "class_index")
  for (bad in list(0, -1, 4, NA, Inf, 1.5, "1", c(1, 2), numeric())) {
    expect_error(shap.values(fit, x, class_index = bad), "class_index")
  }

  # reshape=TRUE was required for multi-class margins before XGBoost 3.
  margin <- if (utils::packageVersion("xgboost") < "3.0.0") {
    predict(fit, x, outputmargin = TRUE, reshape = TRUE)
  } else {
    predict(fit, x, outputmargin = TRUE)
  }
  for (i in 1:3) {
    scores <- shap.values(fit, x, class_index = i)
    expect_identical(dim(scores$shap_score), dim(x))
    expect_identical(names(scores$shap_score), colnames(x))
    total <- rowSums(scores$shap_score) + scores$BIAS0[[1]]
    expect_lt(max(abs(total - margin[, i])), 1e-5)
    long <- shap.prep(fit, X_train = x, class_index = i)
    expect_equal(nrow(long), length(x))
    for (feature in colnames(x)) {
      rows <- long[as.character(long$variable) == feature, ]
      expect_equal(rows$value[order(rows$ID)], scores$shap_score[[feature]])
    }
  }
  plot <- shap.plot.summary.wrap1(fit, x, class_index = 2L)
  expect_s3_class(ggplot2::ggplotGrob(plot), "gtable")
})

test_that("the high-level xgboost API uses contributions, not responses (#35)", {
  skip_if(utils::packageVersion("xgboost") < "3.0.0")
  x <- as.matrix(iris[, 1:4])
  fit <- xgboost::xgboost(x = x, y = iris$Species, nrounds = 4L, nthreads = 1L)
  raw <- predict(fit, x, type = "contrib")
  scores <- shap.values(fit, x, class_index = 2L)
  expect_equal(unname(as.matrix(scores$shap_score)), unname(raw[, 2, 1:4]))
  expect_equal(scores$BIAS0[[1]], unname(raw[1, 2, 5]))
  one <- shap.values(fit, x[1, , drop = FALSE], class_index = 3L)
  expect_identical(dim(one$shap_score), c(1L, 4L))
})

test_that("older lists and single-row arrays retain their shape (#35)", {
  x <- matrix(0, 1, 2)
  legacy <- list(matrix(1:3, 1), matrix(4:6, 1))
  expect_error(select_contributions(legacy, x, NULL), "class_index")
  expect_identical(select_contributions(legacy, x, 2), legacy[[2]])
  scores <- array(1:6, dim = c(1, 2, 3))
  expect_identical(select_contributions(scores, x, 2), matrix(c(2L, 4L, 6L), 1))
  expect_error(select_contributions(matrix(1, 1, 2), x, NULL), "baseline")
  expect_error(select_contributions(legacy[[1]], x, 1L), "multiple outputs")
})

test_that("LightGBM class blocks stay separate (#35)", {
  skip_if_not_installed("lightgbm", minimum_version = "4.0.0")
  x <- as.matrix(iris[, 1:4])
  fit <- lightgbm::lgb.train(
    params = list(objective = "multiclass", num_class = 3L, num_threads = 1L,
                  verbosity = -1L),
    data = lightgbm::lgb.Dataset(x, label = as.integer(iris$Species) - 1L),
    nrounds = 5L
  )
  expect_error(shap.values(fit, x), "class_index")
  margin <- predict(fit, x, type = "raw")
  for (i in 1:3) {
    scores <- shap.values(fit, x, class_index = i)
    total <- rowSums(scores$shap_score) + scores$BIAS0[[1]]
    expect_lt(max(abs(total - margin[, i])), 1e-5)
  }
})

test_that("binary logistic SHAP values explain the model's encoded event (#36)", {
  x <- as.matrix(iris[1:100, 1:4])
  for (event in c("setosa", "versicolor")) {
    y <- as.integer(iris$Species[1:100] == event)
    fit <- xgboost::xgb.train(
      params = list(objective = "binary:logistic", nthread = 1L),
      data = xgboost::xgb.DMatrix(x, label = y), nrounds = 4L, verbose = 0
    )
    scores <- shap.values(fit, x)
    margin <- rowSums(scores$shap_score) + scores$BIAS0[[1]]
    expect_lt(max(abs(margin - predict(fit, x, outputmargin = TRUE))), 1e-5)
    expect_lt(max(abs(plogis(margin) - predict(fit, x))), 1e-5)
    expect_gt(mean(margin[y == 1]), mean(margin[y == 0]))
  }
})

test_that("colour values use each raw feature's own range (#40)", {
  x <- cbind(a = c(10, 30, 50, NA), b = c(5, 65, 85, 45), flat = rep(2, 4))
  contributions <- data.table::as.data.table(cbind(a = 4:1, b = 8:5, flat = 1:4))
  long <- shap.prep(shap_contrib = contributions, X_train = x)
  expect_equal(long$stdfvalue[long$variable == "a"], c(0, 0.5, 1, NA))
  expect_equal(long$stdfvalue[long$variable == "b"], c(0, 0.75, 1, 0.5))
  expect_true(all(is.na(long$stdfvalue[long$variable == "flat"])))
  expect_equal(long$value[long$variable == "a"], 4:1)
})

test_that("feature labels handle defaults, overrides and unknown names (#42)", {
  expect_equal(label.feature(c("elev", "unmapped"), new_labels = NULL),
               c("Elevation (m)", "unmapped"))
  expect_equal(label.feature(c("elev", "unmapped"), new_labels = list(elev = "Height")),
               c("Height", "unmapped"))
  expect_equal(label.feature(character(), new_labels = NULL), character())
  expect_s3_class(ggplot2::ggplotGrob(shap.plot.summary(shap_long_iris)), "gtable")
})

test_that("unnamed matrices and precomputed scores retain feature order (#35)", {
  x <- unname(as.matrix(iris[, 1:4]))
  fit <- xgboost::xgb.train(
    params = list(objective = "multi:softprob", num_class = 3L, nthread = 1L),
    data = xgboost::xgb.DMatrix(x, label = as.integer(iris$Species) - 1L),
    nrounds = 5L, verbose = 0
  )
  scores <- shap.values(fit, x, class_index = 2L)$shap_score
  expect_identical(names(scores), paste0("V", 1:4))
  direct <- shap.prep(fit, X_train = x, class_index = 2L)
  supplied <- shap.prep(shap_contrib = unname(as.matrix(scores)), X_train = x)
  expect_equal(supplied, direct)
  expect_error(shap.prep(shap_contrib = scores, X_train = x, class_index = 2L),
               "one class")
  expect_error(shap.prep(shap_contrib = cbind(scores, BIAS = 0), X_train = x),
               "baseline")
  for (j in 1:4) {
    rows <- direct[direct$variable == paste0("V", j), ]
    expect_equal(rows$rfvalue[order(rows$ID)], x[, j])
  }
})

test_that("missing and constant features have no color scale (#40)", {
  x <- cbind(a = rep(NA_real_, 4), b = rep(4, 4))
  scores <- cbind(a = 1:4, b = 4:1)
  expect_silent(long <- shap.prep(shap_contrib = scores, X_train = x))
  expect_identical(long$stdfvalue, rep(NA_real_, 8))
})

test_that("single-output regression and caret models keep their interface", {
  x <- as.matrix(iris[, 2:4])
  fit <- xgboost::xgb.train(
    params = list(objective = "reg:squarederror", nthread = 1L),
    data = xgboost::xgb.DMatrix(x, label = iris$Sepal.Length),
    nrounds = 5L, verbose = 0
  )
  scores <- shap.values(fit, x)
  expect_identical(names(scores), c("shap_score", "mean_shap_score", "BIAS0"))
  expect_equal(shap.values(list(finalModel = fit), x), scores)
  total <- rowSums(scores$shap_score) + scores$BIAS0[[1]]
  expect_lt(max(abs(total - predict(fit, x))), 1e-5)
  if (utils::packageVersion("xgboost") >= "3.0.0") {
    high <- xgboost::xgboost(x = x, y = iris$Sepal.Length, nrounds = 5L, nthreads = 1L)
    scores <- shap.values(high, x)
    total <- rowSums(scores$shap_score) + scores$BIAS0[[1]]
    expect_lt(max(abs(total - predict(high, x))), 1e-5)
  }
})
