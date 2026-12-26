test_that("shap.prep.stack.data clusters on SHAP values without internal ID", {
  set.seed(42)
  n <- 60L
  centers <- rbind(
    c(1, 0, 0, 0),
    c(0, 1, 0, 0),
    c(0, 0, 1, 0)
  )
  idx <- rep(1:3, length.out = n)
  shap_mat <- centers[idx, ] + matrix(rnorm(n * 4L, sd = 0.35), nrow = n, ncol = 4L)
  colnames(shap_mat) <- c("f1", "f2", "f3", "f4")
  shap_dt <- data.table::as.data.table(shap_mat)

  res <- suppressMessages(
    shap.prep.stack.data(shap_contrib = data.table::copy(shap_dt), n_groups = 3L)
  )

  # Direct hclust on scaled SHAP columns (matching internal sample order)
  set.seed(1234)
  sampled_idx <- sample(n, n)
  expected_hc <- stats::hclust(dist(scale(shap_dt[sampled_idx])), method = "ward.D")
  expected_groups <- stats::cutree(expected_hc, 3L)

  res_by_id <- res[order(match(ID, sampled_idx))]
  expect_identical(res_by_id$group, unname(expected_groups))
  expect_identical(
    sort(as.integer(table(res$group))),
    sort(as.integer(table(expected_groups)))
  )
  expect_setequal(res$ID, seq_len(n))
})

test_that("shap.prep.stack.data excludes ID when top_n combines remaining features", {
  set.seed(99)
  n <- 45L
  shap_dt <- data.table::data.table(
    f1 = rep(c(-2, 0, 2), length.out = n) + rnorm(n, sd = 0.05),
    f2 = rep(c(2, -2, 0), length.out = n) + rnorm(n, sd = 0.05),
    f3 = rnorm(n, sd = 0.05),
    f4 = rnorm(n, sd = 0.05)
  )

  res <- suppressMessages(
    shap.prep.stack.data(
      shap_contrib = data.table::copy(shap_dt),
      top_n = 2L,
      n_groups = 3L
    )
  )

  ranked_col <- names(colMeans(abs(shap_dt))[order(colMeans(abs(shap_dt)), decreasing = TRUE)])
  set.seed(1234)
  sampled_idx <- sample(n, n)
  expected_dt <- data.table::copy(shap_dt[sampled_idx, ranked_col, with = FALSE])
  expected_dt[, rest_variables := rowSums(.SD), .SDcols = ranked_col[-(1:2)]]
  expected_cols <- expected_dt[, c(ranked_col[1:2], "rest_variables"), with = FALSE]
  expected_hc <- stats::hclust(dist(scale(expected_cols)), method = "ward.D")
  expected_groups <- stats::cutree(expected_hc, 3L)

  res_by_id <- res[order(match(ID, sampled_idx))]
  expect_identical(res_by_id$group, unname(expected_groups))
  expect_true("rest_variables" %in% names(res))
})

test_that("shap.prep.stack.data clustering is invariant to input row order", {
  set.seed(7)
  n <- 50L
  shap_dt <- data.table::data.table(
    f1 = rep(c(-0.8, 0.8), length.out = n) + rnorm(n, 0, 0.4),
    f2 = rep(c(0.8, -0.8), length.out = n) + rnorm(n, 0, 0.4),
    f3 = rnorm(n, 0, 0.2)
  )
  perm <- sample(n)
  shap_perm <- shap_dt[perm]

  res1 <- suppressMessages(
    shap.prep.stack.data(shap_contrib = data.table::copy(shap_dt), n_groups = 2L)
  )
  res2 <- suppressMessages(
    shap.prep.stack.data(shap_contrib = data.table::copy(shap_perm), n_groups = 2L)
  )

  # Map each observation in res2 back to its original row index in shap_dt
  g1 <- res1[order(ID)]$group
  g2_orig_order <- res2[order(perm[ID])]$group

  # Group labels (1 vs 2) may permute, so compare induced partitions
  expect_true(all(table(g1, g2_orig_order) %in% c(0L, sum(g1 == 1L), sum(g1 == 2L))))
  expect_identical(sort(as.integer(table(g1))), sort(as.integer(table(g2_orig_order))))
})
