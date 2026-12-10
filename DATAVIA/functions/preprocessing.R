# ============================================================
# BLACK BOX - Student 2: Data Preprocessing
# Compatible with Student 1's analysis.R
#
# Input: a data.frame returned by read_dataset() from analysis.R
# Output: cleaned / encoded / scaled data and train-test sets
#
# IMPORTANT:
# prepare_ml_data() splits the data BEFORE fitting imputation,
# encoding and scaling parameters. This helps prevent data leakage.
# ============================================================


# 1. BASIC VALIDATION

.validate_dataset <- function(df) {
  if (!is.data.frame(df)) {
    stop("Input must be a data.frame. Use read_dataset() from analysis.R first.")
  }
  if (nrow(df) == 0 || ncol(df) == 0) {
    stop("The dataset is empty.")
  }
  if (anyDuplicated(names(df))) {
    stop("Duplicate column names detected.")
  }
  invisible(TRUE)
}


# 2. REMOVE DUPLICATE ROWS

remove_duplicates <- function(df) {
  .validate_dataset(df)

  before <- nrow(df)
  result <- df[!duplicated(df), , drop = FALSE]
  removed <- before - nrow(result)

  rownames(result) <- NULL

  list(
    data = result,
    rows_before = before,
    rows_after = nrow(result),
    duplicates_removed = removed
  )
}


# 3. HANDLE MISSING VALUES (standalone helper)
# numeric_method: "median", "mean", or "remove"
# categorical_method: "mode", "unknown", or "remove"

.mode_value <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA)
  values <- unique(x)
  values[which.max(tabulate(match(x, values)))]
}

handle_missing_values <- function(df,
                                  numeric_method = c("median", "mean", "remove"),
                                  categorical_method = c("mode", "unknown", "remove")) {
  .validate_dataset(df)
  numeric_method <- match.arg(numeric_method)
  categorical_method <- match.arg(categorical_method)

  result <- df
  rows_before <- nrow(result)

  if (numeric_method == "remove" || categorical_method == "remove") {
    remove_rows <- rep(FALSE, nrow(result))
    for (column in names(result)) {
      if (numeric_method == "remove" && is.numeric(result[[column]])) {
        remove_rows <- remove_rows | is.na(result[[column]])
      }
      if (categorical_method == "remove" && !is.numeric(result[[column]])) {
        remove_rows <- remove_rows | is.na(result[[column]])
      }
    }
    result <- result[!remove_rows, , drop = FALSE]
  }

  for (column in names(result)) {
    x <- result[[column]]

    if (is.numeric(x)) {
      x[!is.finite(x)] <- NA_real_
      if (anyNA(x)) {
        if (numeric_method == "median") {
          replacement <- if (all(is.na(x))) 0 else median(x, na.rm = TRUE)
          x[is.na(x)] <- replacement
        } else if (numeric_method == "mean") {
          replacement <- if (all(is.na(x))) 0 else mean(x, na.rm = TRUE)
          x[is.na(x)] <- replacement
        }
      }
      result[[column]] <- x
    } else {
      x <- as.character(x)
      if (anyNA(x)) {
        if (categorical_method == "mode") {
          replacement <- .mode_value(x)
          if (is.na(replacement)) replacement <- "Unknown"
          x[is.na(x)] <- replacement
        } else if (categorical_method == "unknown") {
          x[is.na(x)] <- "Unknown"
        }
      }
      result[[column]] <- x
    }
  }

  rownames(result) <- NULL
  list(
    data = result,
    rows_before = rows_before,
    rows_after = nrow(result),
    rows_removed = rows_before - nrow(result),
    missing_values_remaining = sum(is.na(result))
  )
}


# 4. ENCODE CATEGORICAL VARIABLES (standalone helper)
# One-hot encoding. Target columns should NOT be included here.

encode_categorical <- function(df, exclude = NULL) {
  .validate_dataset(df)

  result <- df
  selected <- setdiff(
    names(result)[!vapply(result, is.numeric, logical(1))],
    exclude
  )

  if (length(selected) == 0) {
    return(list(data = result, encoded_columns = character(0)))
  }

  for (column in selected) {
    values <- as.character(result[[column]])
    values[is.na(values)] <- "Unknown"
    result[[column]] <- factor(values)
  }

  dummy_matrix <- model.matrix(~ . - 1, data = result[, selected, drop = FALSE])
  dummy_df <- as.data.frame(dummy_matrix, check.names = FALSE)

  result <- result[, setdiff(names(result), selected), drop = FALSE]
  result <- cbind(result, dummy_df)

  list(data = result, encoded_columns = selected)
}


# 5. SCALE NUMERICAL FEATURES (standalone helper)
# standard = z-score; minmax = range 0..1; none = no scaling

scale_features <- function(df, exclude = NULL,
                           method = c("standard", "minmax", "none")) {
  .validate_dataset(df)
  method <- match.arg(method)

  result <- df
  selected <- setdiff(
    names(result)[vapply(result, is.numeric, logical(1))],
    exclude
  )
  parameters <- list()

  for (column in selected) {
    x <- result[[column]]
    x[!is.finite(x)] <- NA_real_

    if (method == "standard") {
      center <- if (all(is.na(x))) 0 else mean(x, na.rm = TRUE)
      spread <- if (sum(!is.na(x)) <= 1) 1 else sd(x, na.rm = TRUE)
      if (!is.finite(spread) || spread == 0) spread <- 1
      result[[column]] <- (x - center) / spread
      parameters[[column]] <- list(center = center, scale = spread)
    } else if (method == "minmax") {
      minimum <- if (all(is.na(x))) 0 else min(x, na.rm = TRUE)
      maximum <- if (all(is.na(x))) 1 else max(x, na.rm = TRUE)
      spread <- maximum - minimum
      if (!is.finite(spread) || spread == 0) spread <- 1
      result[[column]] <- (x - minimum) / spread
      parameters[[column]] <- list(min = minimum, range = spread)
    }
  }

  list(data = result, scaled_columns = selected,
       method = method, parameters = parameters)
}


# 6. TRAIN / TEST SPLIT

split_dataset <- function(df, test_size = 0.2, seed = 123) {
  .validate_dataset(df)

  if (length(test_size) != 1 || !is.numeric(test_size) ||
      test_size <= 0 || test_size >= 1) {
    stop("test_size must be a number greater than 0 and less than 1.")
  }
  if (nrow(df) < 2) stop("At least 2 rows are required for splitting.")

  set.seed(seed)
  test_count <- max(1, min(nrow(df) - 1, floor(nrow(df) * test_size)))
  test_indices <- sample(seq_len(nrow(df)), size = test_count)

  list(
    train = df[-test_indices, , drop = FALSE],
    test = df[test_indices, , drop = FALSE],
    train_rows = nrow(df) - test_count,
    test_rows = test_count
  )
}


# 7. COMPLETE PREPROCESSING PIPELINE FOR STUDENT 3
#
# target: name of the column to predict.
# If target = NULL, the function prepares all columns but does not split.
# For supervised ML, specify target.
#
# The target is never encoded or scaled here.
# Imputation / encoding / scaling are learned from TRAINING data only.

prepare_ml_data <- function(df,
                            target,
                            test_size = 0.2,
                            seed = 123,
                            numeric_method = c("median", "mean"),
                            categorical_method = c("mode", "unknown"),
                            scaling = c("standard", "minmax", "none"),
                            remove_duplicate_rows = TRUE) {
  .validate_dataset(df)

  if (missing(target) || is.null(target) || length(target) != 1 ||
      !target %in% names(df)) {
    stop("Please provide a valid target column name.")
  }

  numeric_method <- match.arg(numeric_method)
  categorical_method <- match.arg(categorical_method)
  scaling <- match.arg(scaling)

  original_rows <- nrow(df)

  if (remove_duplicate_rows) {
    df <- df[!duplicated(df), , drop = FALSE]
  }
  duplicates_removed <- original_rows - nrow(df)

  # Rows without a target cannot be used for supervised learning.
  df <- df[!is.na(df[[target]]), , drop = FALSE]
  if (nrow(df) < 2) {
    stop("Not enough rows remain after removing missing target values.")
  }

  split_result <- split_dataset(df, test_size = test_size, seed = seed)
  train_raw <- split_result$train
  test_raw <- split_result$test

  predictor_names <- setdiff(names(df), target)
  if (length(predictor_names) == 0) {
    stop("The dataset must contain at least one predictor column besides the target.")
  }

  x_train <- train_raw[, predictor_names, drop = FALSE]
  x_test <- test_raw[, predictor_names, drop = FALSE]
  y_train <- train_raw[[target]]
  y_test <- test_raw[[target]]

  # Convert non-finite numeric values to NA.
  for (column in predictor_names) {
    if (is.numeric(x_train[[column]])) {
      x_train[[column]][!is.finite(x_train[[column]])] <- NA_real_
      x_test[[column]][!is.finite(x_test[[column]])] <- NA_real_
    }
  }

  # Learn imputation values from training set only.
  imputation <- list()
  for (column in predictor_names) {
    if (is.numeric(x_train[[column]])) {
      replacement <- if (all(is.na(x_train[[column]]))) {
        0
      } else if (numeric_method == "median") {
        median(x_train[[column]], na.rm = TRUE)
      } else {
        mean(x_train[[column]], na.rm = TRUE)
      }
      x_train[[column]][is.na(x_train[[column]])] <- replacement
      x_test[[column]][is.na(x_test[[column]])] <- replacement
      imputation[[column]] <- replacement
    } else {
      train_values <- as.character(x_train[[column]])
      test_values <- as.character(x_test[[column]])
      replacement <- if (categorical_method == "mode") {
        .mode_value(train_values)
      } else {
        "Unknown"
      }
      if (is.na(replacement)) replacement <- "Unknown"
      train_values[is.na(train_values)] <- replacement
      test_values[is.na(test_values)] <- replacement
      x_train[[column]] <- train_values
      x_test[[column]] <- test_values
      imputation[[column]] <- replacement
    }
  }

  # One-hot encode categorical predictors. Levels are learned from train.
  categorical_columns <- predictor_names[
    !vapply(x_train, is.numeric, logical(1))
  ]
  encoding_levels <- list()

  for (column in categorical_columns) {
    train_values <- as.character(x_train[[column]])
    test_values <- as.character(x_test[[column]])
    levels_train <- unique(train_values)
    if (!"__OTHER__" %in% levels_train) {
      levels_train <- c(levels_train, "__OTHER__")
    }
    test_values[!test_values %in% levels_train] <- "__OTHER__"

    x_train[[column]] <- factor(train_values, levels = levels_train)
    x_test[[column]] <- factor(test_values, levels = levels_train)
    encoding_levels[[column]] <- levels_train
  }

  if (length(categorical_columns) > 0) {
    train_dummy <- as.data.frame(
      model.matrix(~ . - 1, data = x_train[, categorical_columns, drop = FALSE]),
      check.names = FALSE
    )
    test_dummy <- as.data.frame(
      model.matrix(~ . - 1, data = x_test[, categorical_columns, drop = FALSE]),
      check.names = FALSE
    )

    numeric_columns <- setdiff(predictor_names, categorical_columns)
    x_train <- cbind(x_train[, numeric_columns, drop = FALSE], train_dummy)
    x_test <- cbind(x_test[, numeric_columns, drop = FALSE], test_dummy)
  }

  # Make sure train and test have exactly the same predictor columns.
  missing_test_columns <- setdiff(names(x_train), names(x_test))
  for (column in missing_test_columns) x_test[[column]] <- 0
  extra_test_columns <- setdiff(names(x_test), names(x_train))
  if (length(extra_test_columns) > 0) {
    x_test <- x_test[, setdiff(names(x_test), extra_test_columns), drop = FALSE]
  }
  x_test <- x_test[, names(x_train), drop = FALSE]

  # Learn scaling parameters from training predictors only.
  scaling_parameters <- list()
  numeric_predictors <- names(x_train)[
    vapply(x_train, is.numeric, logical(1))
  ]

  if (scaling != "none") {
    for (column in numeric_predictors) {
      train_values <- x_train[[column]]
      test_values <- x_test[[column]]

      if (scaling == "standard") {
        center <- mean(train_values)
        spread <- if (length(train_values) <= 1) 1 else sd(train_values)
        if (!is.finite(spread) || spread == 0) spread <- 1
        x_train[[column]] <- (train_values - center) / spread
        x_test[[column]] <- (test_values - center) / spread
        scaling_parameters[[column]] <- list(center = center, scale = spread)
      } else {
        minimum <- min(train_values)
        spread <- max(train_values) - minimum
        if (!is.finite(spread) || spread == 0) spread <- 1
        x_train[[column]] <- (train_values - minimum) / spread
        x_test[[column]] <- (test_values - minimum) / spread
        scaling_parameters[[column]] <- list(min = minimum, range = spread)
      }
    }
  }

  # Return both separated X/Y objects and combined data frames.
  train_data <- cbind(as.data.frame(x_train), target = y_train)
  test_data <- cbind(as.data.frame(x_test), target = y_test)
  names(train_data)[ncol(train_data)] <- target
  names(test_data)[ncol(test_data)] <- target

  list(
    x_train = as.data.frame(x_train),
    y_train = y_train,
    x_test = as.data.frame(x_test),
    y_test = y_test,
    train_data = train_data,
    test_data = test_data,
    target = target,
    summary = list(
      original_rows = original_rows,
      duplicates_removed = duplicates_removed,
      rows_without_target_removed = original_rows - duplicates_removed -
        nrow(df),
      train_rows = nrow(x_train),
      test_rows = nrow(x_test),
      original_predictors = predictor_names,
      encoded_columns = categorical_columns,
      final_predictor_count = ncol(x_train),
      missing_values_remaining = sum(is.na(x_train)) + sum(is.na(x_test)),
      scaling = scaling
    ),
    preprocessing_parameters = list(
      imputation = imputation,
      encoding_levels = encoding_levels,
      scaling = scaling_parameters
    )
  )
}


# 8. QUICK EXAMPLE
# Run this only after sourcing analysis.R and preprocessing.R:
#
# df <- read_dataset("your_dataset.csv")
# result <- prepare_ml_data(df, target = "Species")
#
# Student 3 can use:
# result$x_train
# result$y_train
# result$x_test
# result$y_test
#
# Do not run the example automatically when sourcing this file.
