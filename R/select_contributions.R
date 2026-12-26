# Normalize prediction layouts before interpreting the last column as the
# baseline. Selecting an output explicitly avoids mixing scores across classes.
select_contributions <- function(scores, X, class_index, lightgbm = FALSE) {
  width <- ncol(X) + 1L
  shape <- dim(scores)
  legacy_list <- is.list(scores) && is.null(shape)
  if (legacy_list) {
    # Earlier XGBoost releases returned one matrix for each class.
    count <- length(scores)
  } else if (length(shape) == 3L) {
    # XGBoost returns observations x outputs x (features + baseline).
    count <- shape[2L]
  } else if (lightgbm && is.matrix(scores) && ncol(scores) %% width == 0L) {
    # LightGBM concatenates one full block of columns per class.
    count <- ncol(scores) %/% width
  } else {
    count <- 1L
  }

  index <- output_index(count, class_index)
  if (legacy_list && count > 0L) {
    scores <- scores[[index]]
  } else if (length(shape) == 3L && count > 0L) {
    # Keep one-row predictions as matrices.
    scores <- scores[, index, , drop = FALSE]
    features <- dimnames(scores)[[3L]]
    dim(scores) <- shape[c(1L, 3L)]
    colnames(scores) <- features
  } else if (lightgbm && count > 1L) {
    columns <- (index - 1L) * width + seq_len(width)
    scores <- scores[, columns, drop = FALSE]
  }

  if (!is.matrix(scores) || nrow(scores) != nrow(X) || ncol(scores) != width) {
    stop("Expected one SHAP column per feature and a final baseline column.",
         call. = FALSE)
  }
  scores
}

# Contributions and interactions must use the same one-based output order.
output_index <- function(count, class_index) {
  if (count > 1L && is.null(class_index)) {
    stop("This model has ", count, " outputs. Supply class_index from 1 to ",
         count, " in prediction order.", call. = FALSE)
  }
  if (!is.null(class_index)) {
    if (count == 1L) {
      stop("class_index is only for models with multiple outputs.", call. = FALSE)
    }
    if (!is.numeric(class_index) || length(class_index) != 1L ||
        !is.finite(class_index) || class_index < 1L || class_index > count ||
        class_index != floor(class_index)) {
      stop("class_index must be a single integer from 1 to ", count, ".", call. = FALSE)
    }
  }

  if (is.null(class_index)) 1L else as.integer(class_index)
}
