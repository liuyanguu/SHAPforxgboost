# Exercise the README in order, preserving each displayed plot as a PNG.
# From the package root run Rscript --vanilla tools/render-readme.R [output-directory].
# Install SHAPforxgboost, xgboost 3.x, gridExtra, ggplot2 and ragg first.
# The default destination is man/figures. Installation examples run separately.
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1] else "man/figures"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
stopifnot(file.exists("README.md"), dir.exists(out))
set.seed(9375)
cat("R", as.character(getRversion()), "SHAPforxgboost",
    as.character(packageVersion("SHAPforxgboost")), "XGBoost",
    as.character(packageVersion("xgboost")), "\n")

# 1. Read the actual fenced examples. The first two blocks are alternative
# installation instructions, which would change the package under test.
lines <- readLines("README.md", encoding = "UTF-8")
starts <- grep("^```r *$", lines)
ends <- grep("^``` *$", lines)
blocks <- lapply(starts, function(start) {
  end <- min(ends[ends > start])
  parse(text = lines[(start + 1L):(end - 1L)])
})
stopifnot(length(blocks) == 9L)
images <- c("summary", "dependence", "interaction", "force", "groups")
written <- character()
plots <- 0L
# Avoid creating Rplots.pdf when grid.arrange draws the six-panel example.
grDevices::pdf(NULL, width = 10, height = 7)
for (i in 3:length(blocks)) {
  cat("Block", i, "starting on line", starts[i], "\n")
  for (expr in blocks[[i]]) {
    cat(format(Sys.time(), "%H:%M:%S"), deparse(expr)[1], "\n")
    flush.console()
    result <- withVisible(eval(expr, envir = .GlobalEnv))
    if (result$visible && inherits(result$value, "ggplot")) {
      print(result$value)
      plots <- plots + 1L
    }
    # The first and second definitions should agree for both interfaces.
    if (i == 3L && identical(expr[[1L]], quote(`<-`)) && identical(expr[[2L]], quote(shap_long))) {
      if (exists("from_model", inherits = FALSE)) {
        stopifnot(isTRUE(all.equal(shap_long, from_model)))
      } else {
        from_model <- data.table::copy(shap_long)
      }
    }
    # 2. Capture the plot that illustrates each section of the README.
    key <- NULL
    if (i == 3L && identical(expr[[1L]], quote(shap.plot.summary.wrap2))) key <- "summary"
    if (i == 4L && identical(expr, blocks[[i]][[length(blocks[[i]])]])) key <- "dependence"
    if (i == 6L && identical(expr[[1L]], quote(shap.plot.dependence))) key <- "interaction"
    if (i == 7L && identical(expr[[1L]], quote(shap.plot.force_plot))) key <- "force"
    if (i == 7L && identical(expr[[1L]], quote(shap.plot.force_plot_bygroup))) key <- "groups"
    if (!is.null(key)) {
      stopifnot(inherits(result$value, "ggplot"))
      name <- file.path(out, paste0("README-", key, ".png"))
      height <- switch(key, summary = 5.2, force = 5.7, groups = 5.5, 4.7)
      figure <- result$value
      if (key == "force") {
        # Leave room for the wider tick labels in the lower panel.
        figure <- figure + ggplot2::theme(
          axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 18))
        )
      }
      ggplot2::ggsave(name, figure, device = ragg::agg_png,
                      width = 8.6, height = height, dpi = 140, bg = "white")
      stopifnot(file.size(name) > 5000)
      written <- c(written, key)
    }
  }
  # 3. Verify model dimensions, grouping and the probability calculation.
  if (i == 3L) {
    stopifnot(identical(dim(shap_values$shap_score), dim(dataX)))
    stopifnot(nrow(shap_long) == length(dataX))
    scores <- rowSums(shap_values$shap_score) + shap_values$BIAS0[[1]]
    stopifnot(max(abs(scores - predict(mod, dataX, outputmargin = TRUE))) < 1e-4)
  }
  if (i == 5L) stopifnot(length(fig_list) == 6L)
  if (i == 6L) {
    direct <- predict(mod, dataX, predinteraction = TRUE)
    stopifnot(dim(shap_int)[1] == nrow(dataX), isTRUE(all.equal(shap_int, direct)))
  }
  if (i == 7L) {
    stopifnot(length(unique(plot_data$group)) == 6L,
              identical(sort(plot_data$ID), seq_len(nrow(plot_data))))
  }
  if (i == 8L) stopifnot(nrow(long) == length(X), dim(pairs)[1] == nrow(X))
  if (i == 9L) stopifnot(max(abs(p - predict(booster, X))) < 1e-5)
}
invisible(grDevices::dev.off())
stopifnot(identical(written, images))
cat("Verified", plots, "plot calls, the six-panel figure and", length(written), "PNG files.\n")
