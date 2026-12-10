
# ============================================================
# DATAVIA - Export Kit Module
# Packs everything the platform produced into one ZIP so the user
# can continue the work in their own code:
#   cleaned data, settings, analysis tables, trained models,
#   and ready-to-run R scripts that reproduce the pipeline.
# ============================================================

.kit_csv <- function(df, path) {
  if (is.null(df)) return(invisible(FALSE))
  utils::write.csv(as.data.frame(df), path, row.names = FALSE, fileEncoding = "UTF-8")
  invisible(TRUE)
}

.kit_json <- function(x, path) {
  writeLines(jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA), path, useBytes = TRUE)
}

.r_vec <- function(x) {
  if (!length(x)) return("character(0)")
  paste0("c(", paste(sprintf("\"%s\"", gsub("\"", "\\\\\"", x)), collapse = ", "), ")")
}

# سكريبت تجهيز البيانات (مستقل تماماً عن المنصة)
.kit_preprocess_script <- function(settings) {
  paste0(
    '# ============================================================
# DATAVIA - Reproduce the preprocessing step
# Run from the Export Kit folder:  source("code/01_preprocess.R")
# Uses base R only. Produces x_train, x_test, y_train, y_test.
# ============================================================

# ---- Settings used in DATAVIA --------------------------------
TARGET      <- "', settings$target, '"
DROP_COLS   <- ', .r_vec(settings$drop_cols), '
TEST_SIZE   <- ', settings$test_size, '
SEED        <- ', settings$seed, '
NUM_METHOD  <- "', settings$numeric_method, '"   # "median" or "mean"
CAT_METHOD  <- "', settings$categorical_method, '"   # "mode" or "unknown"
SCALING     <- "', settings$scaling, '"   # "standard", "minmax" or "none"
REMOVE_DUPS <- ', settings$remove_duplicates, '

# ---- 1. Load raw data ----------------------------------------
df <- read.csv("data/raw_data.csv", stringsAsFactors = FALSE, check.names = FALSE)
df <- df[, setdiff(names(df), DROP_COLS), drop = FALSE]

# ---- 2. Duplicates & missing target --------------------------
if (REMOVE_DUPS) df <- df[!duplicated(df), , drop = FALSE]
df <- df[!is.na(df[[TARGET]]), , drop = FALSE]

# ---- 3. Train / test split (same seed => same split) ----------
set.seed(SEED)
n_test   <- max(1, min(nrow(df) - 1, floor(nrow(df) * TEST_SIZE)))
test_idx <- sample(seq_len(nrow(df)), size = n_test)
train <- df[-test_idx, , drop = FALSE]
test  <- df[test_idx, , drop = FALSE]

predictors <- setdiff(names(df), TARGET)
x_train <- train[, predictors, drop = FALSE]; y_train <- train[[TARGET]]
x_test  <- test[, predictors, drop = FALSE];  y_test  <- test[[TARGET]]

# ---- 4. Impute missing values (learned from TRAIN only) -------
mode_of <- function(x) { x <- x[!is.na(x)]; if (!length(x)) return(NA); u <- unique(x); u[which.max(tabulate(match(x, u)))] }
for (col in predictors) {
  if (is.numeric(x_train[[col]])) {
    x_train[[col]][!is.finite(x_train[[col]])] <- NA
    x_test[[col]][!is.finite(x_test[[col]])]   <- NA
    fill <- if (all(is.na(x_train[[col]]))) 0 else if (NUM_METHOD == "median")
      median(x_train[[col]], na.rm = TRUE) else mean(x_train[[col]], na.rm = TRUE)
  } else {
    x_train[[col]] <- as.character(x_train[[col]]); x_test[[col]] <- as.character(x_test[[col]])
    fill <- if (CAT_METHOD == "mode") mode_of(x_train[[col]]) else "Unknown"
    if (is.na(fill)) fill <- "Unknown"
  }
  x_train[[col]][is.na(x_train[[col]])] <- fill
  x_test[[col]][is.na(x_test[[col]])]   <- fill
}

# ---- 5. One-hot encode text columns --------------------------
cat_cols <- predictors[!vapply(x_train, is.numeric, logical(1))]
if (length(cat_cols) > 0) {
  for (col in cat_cols) {
    lv <- unique(c(unique(x_train[[col]]), "__OTHER__"))
    te <- x_test[[col]]; te[!te %in% lv] <- "__OTHER__"
    x_train[[col]] <- factor(x_train[[col]], levels = lv)
    x_test[[col]]  <- factor(te, levels = lv)
  }
  num_cols <- setdiff(predictors, cat_cols)
  x_train <- cbind(x_train[, num_cols, drop = FALSE],
                   as.data.frame(model.matrix(~ . - 1, data = x_train[, cat_cols, drop = FALSE]), check.names = FALSE))
  x_test  <- cbind(x_test[, num_cols, drop = FALSE],
                   as.data.frame(model.matrix(~ . - 1, data = x_test[, cat_cols, drop = FALSE]), check.names = FALSE))
  for (col in setdiff(names(x_train), names(x_test))) x_test[[col]] <- 0
  x_test <- x_test[, names(x_train), drop = FALSE]
}

# ---- 6. Scale (parameters learned from TRAIN only) ------------
if (SCALING != "none") {
  for (col in names(x_train)) {
    v <- x_train[[col]]
    if (SCALING == "standard") {
      ctr <- mean(v); spr <- if (length(v) <= 1) 1 else sd(v)
    } else {
      ctr <- min(v); spr <- max(v) - ctr
    }
    if (!is.finite(spr) || spr == 0) spr <- 1
    x_train[[col]] <- (x_train[[col]] - ctr) / spr
    x_test[[col]]  <- (x_test[[col]]  - ctr) / spr
  }
}

cat("Preprocessing done:", nrow(x_train), "train rows,", nrow(x_test), "test rows,",
    ncol(x_train), "features.\\n")

# Save your own copy (optional)
# write.csv(cbind(x_train, target = y_train), "data/my_clean_train.csv", row.names = FALSE)
')
}

# سكريبت التدريب (بيدرب أفضل موديل بنفس الإعدادات)
.kit_train_script <- function(task, algo, params, model_name) {
  p <- params
  num <- function(v, d) if (is.null(v)) d else v
  paste0(
    '# ============================================================
# DATAVIA - Train the best model again in your own R session
# Run from the Export Kit folder:  source("code/02_train_model.R")
# Best model in DATAVIA: ', model_name, '
# Results can differ very slightly from the app (the app also drops
# constant columns automatically and runs cross-validation).
# ============================================================

source("code/01_preprocess.R")

TASK  <- "', task, '"          # "classification" or "regression"
MODEL <- "', algo, '"          # linear_regression, logistic_regression, decision_tree,
                                # random_forest, knn, naive_bayes

xtr <- x_train; xte <- x_test
names(xtr) <- names(xte) <- make.names(names(x_train), unique = TRUE)
if (TASK == "classification") {
  lv <- sort(unique(as.character(y_train)))
  ytr <- factor(as.character(y_train), levels = lv)
  yte <- factor(as.character(y_test), levels = lv)
} else { ytr <- as.numeric(y_train); yte <- as.numeric(y_test) }
train_df <- cbind(xtr, .target = ytr)

simple_knn <- function(train_x, train_y, test_x, k) {
  train_x <- as.matrix(train_x); test_x <- as.matrix(test_x)
  apply(test_x, 1, function(r) {
    d <- colSums((t(train_x) - r)^2); nn <- train_y[order(d)[seq_len(k)]]
    if (is.numeric(nn)) mean(nn) else names(which.max(table(nn)))
  })
}

set.seed(123)
pred <- switch(MODEL,
  linear_regression = {
    fit <- lm(.target ~ ., data = train_df); predict(fit, newdata = xte)
  },
  logistic_regression = {
    if (nlevels(ytr) == 2) {
      fit <- glm(.target ~ ., data = train_df, family = binomial())
      ifelse(predict(fit, newdata = xte, type = "response") > 0.5, lv[2], lv[1])
    } else {
      fit <- nnet::multinom(.target ~ ., data = train_df, trace = FALSE, maxit = 200, MaxNWts = 1e6)
      as.character(predict(fit, newdata = xte))
    }
  },
  decision_tree = {
    fit <- rpart::rpart(.target ~ ., data = train_df,
                        method = if (TASK == "classification") "class" else "anova",
                        control = rpart::rpart.control(cp = ', num(p$cp, 0.01), ', maxdepth = ', num(p$maxdepth, 30),
', minsplit = ', num(p$minsplit, 20), ', xval = 0))
    if (TASK == "classification") as.character(predict(fit, newdata = xte, type = "class")) else predict(fit, newdata = xte)
  },
  random_forest = {
    fit <- ranger::ranger(.target ~ ., data = train_df, num.trees = ', num(p$num.trees, 300),
if (!is.null(p$mtry)) paste0(", mtry = ", p$mtry) else "",
if (!is.null(p$min.node.size)) paste0(", min.node.size = ", p$min.node.size) else "", ', seed = 123)
    pr <- predict(fit, data = xte)$predictions
    if (TASK == "classification") as.character(pr) else pr
  },
  knn = simple_knn(xtr, if (TASK == "classification") as.character(ytr) else ytr, xte, k = ', num(p$k, 5), '),
  naive_bayes = {
    fit <- e1071::naiveBayes(x = xtr, y = ytr); as.character(predict(fit, newdata = xte))
  }
)

if (TASK == "classification") {
  cat("Test accuracy:", round(mean(pred == as.character(yte)), 4), "\\n")
  print(table(Actual = yte, Predicted = factor(pred, levels = lv)))
} else {
  cat("Test RMSE:", round(sqrt(mean((yte - pred)^2)), 4),
      " | R2:", round(1 - sum((yte - pred)^2) / sum((yte - mean(yte))^2), 4), "\\n")
}
if (exists("fit")) saveRDS(fit, "models/my_retrained_model.rds")
')
}

.kit_use_model_script <- function(best_name, task) {
  paste0(
    '# ============================================================
# DATAVIA - Use the exact models trained inside DATAVIA
# Run from the Export Kit folder:  source("code/03_use_saved_models.R")
# ============================================================

# The saved models need the DATAVIA helper functions (copied in this kit)
source("code/datavia_functions/training.R")

result <- readRDS("models/all_models.rds")   # every trained model + metrics
print(result$summary)

model <- result$models[["', best_name, '"]]
x_test <- read.csv("data/clean_test.csv", check.names = FALSE)
x_test <- x_test[, model$feature_names, drop = FALSE]

', if (task == "classification") 'pred  <- predict_ml_model(model, x_test, type = "class")
probs <- predict_ml_model(model, x_test, type = "prob")
head(data.frame(predicted = pred, probs, check.names = FALSE))' else
  'pred <- predict_ml_model(model, x_test, type = "response")
head(pred)', '

# New data must go through the same preprocessing first
# (see code/01_preprocess.R and preprocessing/parameters.json).
')
}

.kit_readme <- function(dataset_name, settings, has_models, best_name) {
  paste0(
    '# DATAVIA Export Kit

Dataset: ', dataset_name, '
Exported: ', format(Sys.time(), "%Y-%m-%d %H:%M"), '
Target: ', settings$target, '

## What is inside

| Folder | Contents |
|---|---|
| data/ | raw_data.csv (original upload), clean_train.csv and clean_test.csv (cleaned, encoded, scaled, target as last column), clean_full.csv (both with a `split` column) |
| preprocessing/ | settings.json (every option you chose), parameters.json (imputation values, text levels, scaling numbers), cleaning_log.txt |
| analysis/ | data types, missing values, statistics, correlation matrix, health findings |
', if (has_models) paste0('| models/ | model_comparison.csv, overfitting.csv, feature_importance.csv, test predictions for every model, all_models.rds, best_model.rds (', best_name, ') |\n') else "",
    '| code/ | Ready-to-run R scripts + a copy of the DATAVIA helper functions |

## How to continue the work

1. Unzip the kit and open R (or RStudio) **inside the kit folder** (`setwd("path/to/DATAVIA_Export_Kit")`).
2. `source("code/01_preprocess.R")` rebuilds the exact cleaning steps from raw data using base R only.
', if (has_models) '3. `source("code/02_train_model.R")` retrains the best model with the same settings (needs the model\'s package: rpart, ranger, e1071 or nnet).
4. `source("code/03_use_saved_models.R")` loads the exact models trained in DATAVIA and makes predictions.
' else '3. Train models in DATAVIA, then export again to get the model files and training scripts.
',
    '
Working in Python or another tool? Use `data/clean_train.csv` and `data/clean_test.csv` directly:
they are already cleaned, encoded and scaled, with the target as the last column.
')
}

# الدالة الرئيسية لبناء الـ ZIP
build_export_kit <- function(zip_file, dataset_name, df, health, prep, settings, result = NULL) {
  root <- file.path(tempfile("datavia_"), "DATAVIA_Export_Kit")
  dirs <- file.path(root, c("data", "preprocessing", "analysis", "models", "code", "code/datavia_functions"))
  for (d in dirs) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(root), recursive = TRUE), add = TRUE)
  f <- function(...) file.path(root, ...)
  has_models <- !is.null(result)
  
  # البيانات
  .kit_csv(df, f("data", "raw_data.csv"))
  .kit_csv(prep$train_data, f("data", "clean_train.csv"))
  .kit_csv(prep$test_data, f("data", "clean_test.csv"))
  .kit_csv(rbind(cbind(prep$train_data, split = "train"), cbind(prep$test_data, split = "test")), f("data", "clean_full.csv"))
  
  # الإعدادات وخطوات التنظيف
  .kit_json(settings, f("preprocessing", "settings.json"))
  .kit_json(prep$preprocessing_parameters, f("preprocessing", "parameters.json"))
  s <- prep$summary
  writeLines(c(
    "DATAVIA - Cleaning log", strrep("=", 40),
    sprintf("Original rows: %d", s$original_rows),
    sprintf("Ignored columns: %s", if (length(settings$drop_cols)) paste(settings$drop_cols, collapse = ", ") else "none"),
    sprintf("Duplicate rows removed: %d", s$duplicates_removed),
    sprintf("Rows with missing target removed: %d", s$rows_without_target_removed),
    sprintf("Train rows: %d | Test rows: %d (test ratio %.2f, seed %s)", s$train_rows, s$test_rows, settings$test_size, settings$seed),
    sprintf("Numeric NAs filled with: %s | Text NAs filled with: %s", settings$numeric_method, settings$categorical_method),
    sprintf("Text columns one-hot encoded: %s", if (length(s$encoded_columns)) paste(s$encoded_columns, collapse = ", ") else "none"),
    sprintf("Scaling: %s", s$scaling),
    sprintf("Final feature count: %d", s$final_predictor_count),
    sprintf("Missing values remaining: %d", s$missing_values_remaining)
  ), f("preprocessing", "cleaning_log.txt"))
  
  # جداول التحليل
  try({
    ov <- data_overview(df); md <- missing_duplicates(df)
    .kit_csv(ov$data_types, f("analysis", "data_types.csv"))
    .kit_csv(md$missing, f("analysis", "missing_values.csv"))
    .kit_csv(statistical_summary(df), f("analysis", "statistical_summary.csv"))
    cr <- plot_correlation(df)
    if (!is.null(cr)) utils::write.csv(round(cr$matrix, 4), f("analysis", "correlation_matrix.csv"))
    if (!is.null(health)) .kit_csv(do.call(rbind, lapply(health$findings, as.data.frame)), f("analysis", "health_findings.csv"))
  }, silent = TRUE)
  
  # الموديلات
  best_name <- NULL
  if (has_models) {
    comp <- compare_models(result)
    best_name <- if (!is.null(result$best_model_cv)) result$best_model_cv else comp$Model[1]
    .kit_csv(comp, f("models", "model_comparison.csv"))
    try(.kit_csv(detect_overfitting(result), f("models", "overfitting.csv")), silent = TRUE)
    try(.kit_csv(get_feature_importance(result, best_name, dataset = "test", repeats = 5),
                 f("models", "feature_importance.csv")), silent = TRUE)
    for (nm in names(result$predictions$test)) {
      .kit_csv(result$predictions$test[[nm]], f("models", paste0("test_predictions_", gsub("[^A-Za-z0-9]+", "_", nm), ".csv")))
    }
    saveRDS(result, f("models", "all_models.rds"))
    saveRDS(result$models[[best_name]], f("models", "best_model.rds"))
    
    algo <- result$models[[best_name]]$algorithm
    writeLines(.kit_train_script(result$task, algo, result$models[[best_name]]$params, best_name), f("code", "02_train_model.R"))
    writeLines(.kit_use_model_script(best_name, result$task), f("code", "03_use_saved_models.R"))
  }
  
  writeLines(.kit_preprocess_script(settings), f("code", "01_preprocess.R"))
  fn_files <- list.files("functions", pattern = "\\.R$", full.names = TRUE)
  if (length(fn_files)) file.copy(fn_files, f("code", "datavia_functions"), overwrite = TRUE)
  writeLines(.kit_readme(dataset_name, settings, has_models, best_name), f("README.md"))
  
  # الضغط
  if (requireNamespace("zip", quietly = TRUE)) {
    zip::zipr(zip_file, root)
  } else {
    owd <- setwd(dirname(root)); on.exit(setwd(owd), add = TRUE, after = FALSE)
    status <- utils::zip(zip_file, basename(root), flags = "-r9Xq")
    if (!identical(as.integer(status), 0L)) stop("Could not create the ZIP. Install the 'zip' package: install.packages('zip')")
  }
  invisible(zip_file)
}
