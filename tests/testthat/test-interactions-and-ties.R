test_that("constant SHAP scores still produce the requested groups (#31)", {
  x <- data.table::data.table(a = rep(0, 20L), b = rep(0, 20L))
  expect_message(groups <- shap.prep.stack.data(x, n_groups = 3L), "tied distances")
  expect_identical(sort(groups$ID), 1:20)
  expect_identical(sort(unique(groups$group)), 1:3)
  expect_equal(groups$a, rep(0, 20L))
})

test_that("XGBoost interactions recover the contributions for each class (#35)", {
  x <- as.matrix(iris[, 1:4])
  y <- as.integer(iris$Species) - 1L
  booster <- xgboost::xgb.train(
    params = list(objective = "multi:softprob", num_class = 3L, nthread = 1L),
    data = xgboost::xgb.DMatrix(x, label = y), nrounds = 4L, verbose = 0
  )
  fits <- list(booster)
  if (utils::packageVersion("xgboost") >= "3.0.0") {
    fits[[2]] <- xgboost::xgboost(x = x, y = iris$Species, nrounds = 4L, nthreads = 1L)
  }
  for (fit in fits) {
    expect_error(shap.prep.interaction(fit, x), "class_index")
    for (i in 1:3) {
      scores <- shap.values(fit, x, class_index = i)
      pairs <- shap.prep.interaction(fit, x, class_index = i)
      expect_identical(dim(pairs), c(150L, 5L, 5L))
      expect_identical(dimnames(pairs)[[2]][1:4], colnames(x))
      summed <- apply(pairs, c(1L, 2L), sum)
      expect_lt(max(abs(summed[, 1:4] - as.matrix(scores$shap_score))), 1e-5)
      expect_lt(max(abs(summed[, 5] - scores$BIAS0[[1]])), 1e-5)
    }
    one <- shap.prep.interaction(fit, x[1, , drop = FALSE], class_index = 1L)
    expect_identical(dim(one), c(1L, 5L, 5L))
    long <- shap.prep(fit, X_train = x, class_index = 3L)
    plot <- shap.plot.dependence(long, x = "Petal.Width", y = "Sepal.Width",
                                 data_int = pairs, smooth = FALSE)
    expect_s3_class(ggplot2::ggplotGrob(plot), "gtable")
  }
})

test_that("the high-level single-output API returns real interactions", {
  skip_if(utils::packageVersion("xgboost") < "3.0.0")
  x <- as.matrix(iris[, 2:4])
  fit <- xgboost::xgboost(x = x, y = iris$Sepal.Length, nrounds = 4L, nthreads = 1L)
  expect_equal(shap.prep.interaction(fit, x), predict(fit, x, type = "interaction"))
})
