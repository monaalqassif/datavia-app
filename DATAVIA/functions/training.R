.ML_ALGORITHMS <- data.frame(
  Model = c("Linear Regression", "Logistic Regression", "Decision Tree",
            "Random Forest", "KNN", "Naive Bayes"),
  Key = c("linear_regression", "logistic_regression", "decision_tree",
          "random_forest", "knn", "naive_bayes"),
  Regression = c(TRUE, FALSE, TRUE, TRUE, TRUE, FALSE),
  Classification = c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE),
  Tunable = c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE),
  stringsAsFactors = FALSE
)

.require_pkg <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("Package '%s' is required. Install it with install.packages('%s').",
                 pkg, pkg), call. = FALSE)
  }
}

.default_params <- function(algo) {
  switch(algo,
    decision_tree = list(cp = 0.01, maxdepth = 30, minsplit = 20),
    random_forest = list(num.trees = 300),
    knn           = list(k = 5),
    list()
  )
}

available_models <- function(task = c("both", "classification", "regression")) {
  task <- match.arg(task)
  out <- .ML_ALGORITHMS
  if (task == "classification") out <- out[out$Classification, ]
  if (task == "regression") out <- out[out$Regression, ]
  rownames(out) <- NULL
  out
}

detect_task_type <- function(y) {
  y <- y[!is.na(y)]
  if (is.factor(y) || is.character(y) || is.logical(y)) return("classification")
  if (is.numeric(y)) {
    values <- unique(y)
    if (length(values) <= 10 && all(values == round(values))) {
      return("classification")
    }
    return("regression")
  }
  stop("Unsupported target type.")
}

.ml_metrics <- function(task, actual, predicted) {
  if (task == "regression") {
    err <- actual - predicted
    ss_tot <- sum((actual - mean(actual))^2)
    return(c(
      RMSE = sqrt(mean(err^2)),
      MAE  = mean(abs(err)),
      R2   = if (ss_tot > 0) 1 - sum(err^2) / ss_tot else NA_real_
    ))
  }
  lv <- levels(actual)
  cm <- table(factor(actual, levels = lv), factor(predicted, levels = lv))
  tp <- diag(cm)
  predicted_n <- colSums(cm)
  actual_n <- rowSums(cm)
  precision <- ifelse(predicted_n > 0, tp / predicted_n, 0)
  recall <- ifelse(actual_n > 0, tp / actual_n, 0)
  f1 <- ifelse(precision + recall > 0,
               2 * precision * recall / (precision + recall), 0)
  c(
    Accuracy  = sum(tp) / sum(cm),
    Precision = mean(precision),
    Recall    = mean(recall),
    F1        = mean(f1)
  )
}

.fit_algo <- function(x, y, algo, task, params = list(), seed = 123) {
  x <- as.data.frame(x)
  if (!all(vapply(x, is.numeric, logical(1)))) {
    stop("All predictors must be numeric. Run prepare_ml_data() first.")
  }
  feature_names <- names(x)
  keep <- vapply(x, function(col) {
    length(unique(col[is.finite(col)])) > 1
  }, logical(1))
  if (!any(keep)) stop("No usable predictor columns (all are constant).")
  if (algo == "naive_bayes" && task == "classification") {
    within_ok <- vapply(names(x)[keep], function(column) {
      spreads <- tapply(x[[column]], y, function(v) {
        if (length(v) > 1) stats::sd(v) else NA_real_
      })
      all(!is.na(spreads) & spreads > 1e-8)
    }, logical(1))
    if (!any(within_ok)) {
      stop("Naive Bayes cannot be trained: no feature has usable variance ",
           "within every class (all features are constant inside at least one class).")
    }
    keep[names(x)[keep][!within_ok]] <- FALSE
  }
  used <- feature_names[keep]
  safe <- make.names(used, unique = TRUE)
  xs <- x[, used, drop = FALSE]
  names(xs) <- safe
  target_col <- ".bb_target"
  while (target_col %in% safe) target_col <- paste0(".", target_col)
  dat <- xs
  dat[[target_col]] <- y
  fml <- stats::as.formula(paste0("`", target_col, "` ~ ."))
  set.seed(seed)
  p <- utils::modifyList(.default_params(algo), params)
  if (!is.null(p$mtry)) p$mtry <- max(1, min(p$mtry, length(used)))
  class_levels <- if (task == "classification") levels(y) else NULL
  fit <- suppressWarnings(switch(algo,
    linear_regression = stats::lm(fml, data = dat),
    logistic_regression = {
      if (nlevels(y) == 2) {
        stats::glm(fml, data = dat, family = stats::binomial())
      } else {
        .require_pkg("nnet")
        nnet::multinom(fml, data = dat, trace = FALSE,
                       maxit = 200, MaxNWts = 1e6)
      }
    },
    decision_tree = {
      .require_pkg("rpart")
      rpart::rpart(
        fml, data = dat,
        method = if (task == "classification") "class" else "anova",
        control = rpart::rpart.control(
          cp = p$cp, maxdepth = p$maxdepth, minsplit = p$minsplit, xval = 0
        )
      )
    },
    random_forest = {
      .require_pkg("ranger")
      ranger::ranger(
        dependent.variable.name = target_col, data = dat,
        num.trees = p$num.trees, mtry = p$mtry,
        min.node.size = p$min.node.size,
        probability = (task == "classification"), seed = seed
      )
    },
    knn = list(x = as.matrix(xs), y = y, k = max(1, min(p$k, nrow(xs)))),
    naive_bayes = {
      .require_pkg("e1071")
      e1071::naiveBayes(x = xs, y = y)
    },
    stop("Unknown algorithm: ", algo)
  ))
  structure(
    list(
      algorithm = algo,
      task = task,
      fit = fit,
      params = p,
      feature_names = feature_names,
      used_features = used,
      safe_names = safe,
      class_levels = class_levels
    ),
    class = "bb_model"
  )
}

print.bb_model <- function(x, ...) {
  name <- .ML_ALGORITHMS$Model[match(x$algorithm, .ML_ALGORITHMS$Key)]
  cat("<bb_model>", name, "-", x$task, "\n")
  cat("Features used:", length(x$used_features), "of", length(x$feature_names), "\n")
  if (length(x$params) > 0) {
    cat("Parameters:", .params_to_string(x$params), "\n")
  }
  invisible(x)
}

.knn_predict <- function(fit, q, task, class_levels = NULL,
                         exclude_self = FALSE, chunk = 500) {
  train_x <- fit$x
  k <- fit$k
  n <- nrow(train_x)
  q <- as.matrix(q)
  train_sq <- rowSums(train_x^2)
  n_levels <- length(class_levels)
  y_index <- if (task == "classification") as.integer(fit$y) else NULL
  out <- if (task == "regression") {
    numeric(nrow(q))
  } else {
    matrix(0, nrow(q), n_levels, dimnames = list(NULL, class_levels))
  }
  if (nrow(q) == 0) return(out)
  kk <- if (exclude_self) max(1, min(k, n - 1)) else k
  for (start in seq(1, nrow(q), by = chunk)) {
    rows <- start:min(start + chunk - 1, nrow(q))
    qm <- q[rows, , drop = FALSE]
    d2 <- outer(rowSums(qm^2), train_sq, "+") - 2 * (qm %*% t(train_x))
    if (exclude_self) d2[cbind(seq_along(rows), rows)] <- Inf
    nn <- matrix(
      vapply(seq_len(nrow(d2)), function(i) {
        r <- d2[i, ]
        threshold <- sort.int(r, partial = kk)[kk]
        idx <- which(r <= threshold)
        if (length(idx) > kk) idx <- idx[order(r[idx])][seq_len(kk)]
        idx
      }, integer(kk)),
      nrow = kk
    )
    if (task == "regression") {
      out[rows] <- vapply(seq_along(rows),
                          function(j) mean(fit$y[nn[, j]]), numeric(1))
    } else {
      out[rows, ] <- t(vapply(seq_along(rows), function(j) {
        tabulate(y_index[nn[, j]], nbins = n_levels) / kk
      }, numeric(n_levels)))
    }
  }
  out
}

predict_ml_model <- function(model, newdata,
                             type = c("auto", "class", "prob", "response"),
                             .exclude_self = FALSE) {
  if (!inherits(model, "bb_model")) stop("'model' must be a bb_model object.")
  type <- match.arg(type)
  if (type == "auto") {
    type <- if (model$task == "classification") "class" else "response"
  }
  if (model$task == "regression" && type != "response") {
    stop("Regression models only support type = 'response'.")
  }
  if (model$task == "classification" && type == "response") {
    stop("Classification models support type = 'class' or 'prob'.")
  }
  newdata <- as.data.frame(newdata)
  missing_cols <- setdiff(model$feature_names, names(newdata))
  if (length(missing_cols) > 0) {
    stop("newdata is missing columns: ", paste(missing_cols, collapse = ", "))
  }
  xs <- newdata[, model$used_features, drop = FALSE]
  xs[] <- lapply(xs, as.numeric)
  if (anyNA(xs)) {
    stop("newdata contains missing values. Apply the preprocessing first.")
  }
  names(xs) <- model$safe_names
  algo <- model$algorithm
  fit <- model$fit
  lv <- model$class_levels
  if (model$task == "regression") {
    pred <- switch(algo,
      linear_regression = suppressWarnings(stats::predict(fit, newdata = xs)),
      decision_tree     = stats::predict(fit, newdata = xs),
      random_forest     = stats::predict(fit, data = xs)$predictions,
      knn               = .knn_predict(fit, xs, "regression",
                                       exclude_self = .exclude_self)
    )
    return(as.numeric(pred))
  }
  probs <- switch(algo,
    logistic_regression = {
      if (length(lv) == 2) {
        p1 <- suppressWarnings(stats::predict(fit, newdata = xs, type = "response"))
        cbind(1 - p1, p1)
      } else {
        pr <- stats::predict(fit, newdata = xs, type = "probs")
        if (is.null(dim(pr))) pr <- matrix(pr, nrow = nrow(xs), byrow = TRUE)
        pr
      }
    },
    decision_tree = stats::predict(fit, newdata = xs, type = "prob"),
    random_forest = stats::predict(fit, data = xs)$predictions,
    knn           = .knn_predict(fit, xs, "classification", lv,
                                 exclude_self = .exclude_self),
    naive_bayes   = stats::predict(fit, newdata = xs, type = "raw")
  )
  probs <- as.matrix(probs)
  if (is.null(colnames(probs)) || !all(lv %in% colnames(probs))) {
    colnames(probs) <- lv
  }
  probs <- probs[, lv, drop = FALSE]
  if (type == "prob") {
    return(as.data.frame(probs, check.names = FALSE, row.names = NULL))
  }
  factor(lv[max.col(probs, ties.method = "first")], levels = lv)
}

.predictions_table <- function(model, x, y, is_train = FALSE) {
  exclude <- is_train && model$algorithm == "knn"
  if (model$task == "regression") {
    pred <- predict_ml_model(model, x, "response", .exclude_self = exclude)
    return(data.frame(actual = y, predicted = pred, residual = y - pred))
  }
  probs <- predict_ml_model(model, x, "prob", .exclude_self = exclude)
  cls <- factor(model$class_levels[max.col(as.matrix(probs), ties.method = "first")],
                levels = model$class_levels)
  names(probs) <- paste0("prob_", names(probs))
  data.frame(actual = y, predicted = cls, probs, check.names = FALSE)
}

.make_folds <- function(y, k, task, seed) {
  set.seed(seed)
  n <- length(y)
  if (task == "classification") {
    folds <- integer(n)
    for (level in levels(y)) {
      idx <- which(y == level)
      if (length(idx) > 0) folds[idx] <- sample(rep_len(seq_len(k), length(idx)))
    }
    return(folds)
  }
  sample(rep_len(seq_len(k), n))
}

.cv_model <- function(x, y, algo, task, params, k = 5, seed = 123) {
  n <- nrow(x)
  if (task == "classification") {
    k <- min(k, min(table(y)[table(y) > 0]))
  }
  k <- min(k, n)
  if (k < 2 || n < 4) return(NULL)
  folds <- .make_folds(y, k, task, seed)
  errors <- character(0)
  results <- lapply(seq_len(k), function(f) {
    tryCatch({
      is_train <- folds != f
      model <- .fit_algo(x[is_train, , drop = FALSE], y[is_train],
                         algo, task, params, seed)
      pred <- predict_ml_model(model, x[!is_train, , drop = FALSE])
      .ml_metrics(task, y[!is_train], pred)
    }, error = function(e) {
      errors <<- c(errors, sprintf("fold %d: %s", f, conditionMessage(e)))
      NULL
    })
  })
  results <- Filter(Negate(is.null), results)
  failed_n <- k - length(results)
  if (length(results) == 0) {
    return(list(mean = NULL, sd = NULL, folds = 0L,
                folds_failed = failed_n, errors = errors))
  }
  metrics <- do.call(rbind, results)
  list(
    mean = colMeans(metrics, na.rm = TRUE),
    sd = apply(metrics, 2, stats::sd, na.rm = TRUE),
    folds = nrow(metrics),
    folds_failed = failed_n,
    errors = errors
  )
}

.param_grid <- function(algo, n_features, n_rows) {
  switch(algo,
    decision_tree = expand.grid(cp = c(0.001, 0.01, 0.05),
                                maxdepth = c(3, 5, 10, 20)),
    random_forest = expand.grid(
      mtry = unique(pmin(n_features,
                         pmax(1, round(c(sqrt(n_features), n_features / 3,
                                         n_features / 2))))),
      min.node.size = c(1, 5, 10)
    ),
    knn = data.frame(k = c(3, 5, 7, 11, 15, 21)[c(3, 5, 7, 11, 15, 21) < n_rows]),
    NULL
  )
}

.tune_model <- function(x, y, algo, task, base_params, k = 3, seed = 123,
                        max_rows = 5000) {
  grid <- .param_grid(algo, ncol(x), nrow(x))
  if (is.null(grid) || nrow(grid) == 0) return(NULL)
  if (nrow(x) > max_rows) {
    set.seed(seed)
    keep_rows <- sample(nrow(x), max_rows)
    x <- x[keep_rows, , drop = FALSE]
    y <- y[keep_rows]
  }
  primary <- if (task == "classification") "Accuracy" else "RMSE"
  scores <- rep(NA_real_, nrow(grid))
  for (i in seq_len(nrow(grid))) {
    params <- utils::modifyList(base_params, as.list(grid[i, , drop = FALSE]))
    cv <- .cv_model(x, y, algo, task, params, k = k, seed = seed)
    if (!is.null(cv) && !is.null(cv$mean)) scores[i] <- cv$mean[[primary]]
  }
  if (all(is.na(scores))) return(NULL)
  best <- if (task == "classification") which.max(scores) else which.min(scores)
  table <- cbind(grid, Score = scores)
  names(table)[ncol(table)] <- paste0("CV_", primary)
  list(
    best_params = utils::modifyList(base_params, as.list(grid[best, , drop = FALSE])),
    table = table[order(if (task == "classification") -scores else scores), ],
    metric = primary
  )
}

.params_to_string <- function(p) {
  if (length(p) == 0) return("default")
  paste(names(p), vapply(p, function(v) format(v), character(1)),
        sep = "=", collapse = ", ")
}

train_models <- function(prep,
                         task = c("auto", "classification", "regression"),
                         models = NULL,
                         cv_folds = 5,
                         tune = FALSE,
                         params = list(),
                         seed = 123,
                         progress = NULL) {
  needed <- c("x_train", "y_train", "x_test", "y_test")
  if (!is.list(prep) || !all(needed %in% names(prep))) {
    stop("'prep' must be the output of prepare_ml_data() ",
         "(x_train, y_train, x_test, y_test).")
  }
  task <- match.arg(task)
  if (anyNA(prep$y_train)) {
    stop("The training target has ", sum(is.na(prep$y_train)),
         " missing value(s). Remove rows without a target (prepare_ml_data() does this).")
  }
  if (anyNA(prep$y_test)) {
    stop("The test target has ", sum(is.na(prep$y_test)),
         " missing value(s). Remove rows without a target (prepare_ml_data() does this).")
  }
  task_auto <- (task == "auto")
  if (task_auto) {
    detected <- suggest_task_type(prep$y_train)
    task <- detected$task
    message("Task auto-detected as '", task, "' (", detected$reason,
            "). Pass task = 'classification' or 'regression' to override.")
  }
  data_notes <- list()
  x_train <- as.data.frame(prep$x_train)
  x_test <- as.data.frame(prep$x_test)
  if (nrow(x_train) == 0 || nrow(x_test) == 0) {
    stop("Training and test sets must both contain at least one row.")
  }
  if (length(prep$y_train) != nrow(x_train) || length(prep$y_test) != nrow(x_test)) {
    stop("The target length does not match the number of predictor rows.")
  }
  if (anyNA(x_train) || anyNA(x_test)) {
    stop("Predictors contain missing values. Use prepare_ml_data() first.")
  }
  if (!all(vapply(x_train, is.numeric, logical(1)))) {
    stop("Predictors must be numeric. Use prepare_ml_data() first.")
  }
  if (ncol(x_train) > max(100, nrow(x_train) / 2)) {
    warning("The data has ", ncol(x_train), " predictors for ", nrow(x_train),
            " training rows. This usually means ID-like or text columns ",
            "(e.g. Name, Ticket) were one-hot encoded. Remove them before ",
            "preprocessing; results and speed will be much worse otherwise.",
            call. = FALSE)
  }
  if (task == "classification") {
    y_train_raw <- prep$y_train
    if (is.numeric(y_train_raw) && any(y_train_raw != round(y_train_raw), na.rm = TRUE)) {
      stop("The target is a continuous numeric column (it has decimal values), ",
           "so it cannot be used for classification. Choose task = 'regression'.")
    }
    class_levels <- if (is.numeric(y_train_raw)) {
      as.character(sort(unique(y_train_raw)))
    } else {
      sort(unique(as.character(y_train_raw)))
    }
    if (length(class_levels) < 2) {
      stop("Classification needs at least 2 classes in the training target.")
    }
    if (length(class_levels) > 30) {
      stop("The target has ", length(class_levels),
           " distinct values. Choose task = 'regression' instead.")
    }
    y_train <- factor(as.character(y_train_raw), levels = class_levels)
    y_test <- factor(as.character(prep$y_test), levels = class_levels)
    unseen <- is.na(y_test)
    if (any(unseen)) {
      unseen_n <- sum(unseen)
      unseen_pct <- unseen_n / length(unseen)
      unseen_classes <- sort(unique(as.character(prep$y_test)[unseen]))
      if (all(unseen)) {
        stop("None of the test classes appear in the training data.")
      }
      if (unseen_pct > 0.2) {
        stop(sprintf(paste0("%d of %d test rows (%.0f%%) belong to classes missing from ",
                            "training (%s). Too many to drop safely: use a stratified ",
                            "split or merge rare classes."),
                     unseen_n, length(unseen), 100 * unseen_pct,
                     paste(unseen_classes, collapse = ", ")))
      }
      warning(sprintf(paste0("%d of %d test rows (%.1f%%) belong to classes missing from ",
                             "training (%s) and were excluded from evaluation."),
                      unseen_n, length(unseen), 100 * unseen_pct,
                      paste(unseen_classes, collapse = ", ")),
              call. = FALSE)
      data_notes$unseen_test_rows <- list(count = unseen_n,
                                          percent = round(100 * unseen_pct, 2),
                                          classes = unseen_classes)
      x_test <- x_test[!unseen, , drop = FALSE]
      y_test <- y_test[!unseen]
    }
  } else {
    if (!is.numeric(prep$y_train)) {
      stop("Regression needs a numeric target. Choose task = 'classification'.")
    }
    class_levels <- NULL
    y_train <- as.numeric(prep$y_train)
    y_test <- as.numeric(prep$y_test)
  }
  catalogue <- available_models(task)
  if (is.null(models)) {
    selected <- catalogue
  } else {
    wanted <- tolower(trimws(models))
    hit <- tolower(catalogue$Model) %in% wanted | tolower(catalogue$Key) %in% wanted
    selected <- catalogue[hit, , drop = FALSE]
    if (nrow(selected) == 0) {
      stop("None of the requested models support ", task, ". Available: ",
           paste(catalogue$Model, collapse = ", "))
    }
    ignored <- wanted[!(wanted %in% tolower(catalogue$Model) |
                          wanted %in% tolower(catalogue$Key))]
    if (length(ignored) > 0) {
      warning("Ignored (not available for ", task, "): ",
              paste(ignored, collapse = ", "))
    }
  }
  if ("knn" %in% selected$Key) {
    col_sd <- vapply(x_train, function(col) stats::sd(col), numeric(1))
    col_sd <- col_sd[is.finite(col_sd) & col_sd > 0]
    if (length(col_sd) > 1 && max(col_sd) / min(col_sd) > 10) {
      warning("KNN is distance-based and the predictors are on very different ",
              "scales. Use scaling = 'standard' or 'minmax' in prepare_ml_data().",
              call. = FALSE)
      data_notes$knn_unscaled <- TRUE
    }
  }
  cv_issues <- list()
  fitted <- list()
  failed <- list()
  summary_rows <- list()
  pred_train <- list()
  pred_test <- list()
  cv_results <- list()
  tuning <- list()
  for (i in seq_len(nrow(selected))) {
    name <- selected$Model[i]
    algo <- selected$Key[i]
    if (is.function(progress)) progress(name, i, nrow(selected))
    outcome <- tryCatch({
      started <- proc.time()[["elapsed"]]
      base <- utils::modifyList(.default_params(algo),
                                if (is.null(params[[name]])) list() else params[[name]])
      tuned <- NULL
      if (tune && selected$Tunable[i]) {
        tuned <- .tune_model(x_train, y_train, algo, task, base,
                             k = min(3, max(cv_folds, 2)), seed = seed)
        if (!is.null(tuned)) base <- tuned$best_params
      }
      cv <- if (cv_folds >= 2) {
        .cv_model(x_train, y_train, algo, task, base, k = cv_folds, seed = seed)
      } else NULL
      model <- .fit_algo(x_train, y_train, algo, task, base, seed)
      elapsed <- proc.time()[["elapsed"]] - started
      train_table <- .predictions_table(model, x_train, y_train, is_train = TRUE)
      test_table <- .predictions_table(model, x_test, y_test)
      list(model = model, cv = cv, tuned = tuned, params = base,
           train_table = train_table, test_table = test_table, time = elapsed)
    }, error = function(e) conditionMessage(e))
    if (is.character(outcome)) {
      failed[[name]] <- outcome
      next
    }
    fitted[[name]] <- outcome$model
    pred_train[[name]] <- outcome$train_table
    pred_test[[name]] <- outcome$test_table
    cv_results[[name]] <- outcome$cv
    if (!is.null(outcome$cv) && outcome$cv$folds_failed > 0) {
      reasons <- unique(sub("^fold [0-9]+: ", "", outcome$cv$errors))
      msg <- sprintf("%s: %d of %d CV folds failed (%s)", name,
                     outcome$cv$folds_failed,
                     outcome$cv$folds + outcome$cv$folds_failed,
                     paste(utils::head(reasons, 2), collapse = " | "))
      cv_issues[[name]] <- msg
      warning(msg, call. = FALSE)
    }
    if (!is.null(outcome$tuned)) tuning[[name]] <- outcome$tuned$table
    train_m <- .ml_metrics(task, outcome$train_table$actual, outcome$train_table$predicted)
    test_m <- .ml_metrics(task, outcome$test_table$actual, outcome$test_table$predicted)
    cv_m <- outcome$cv$mean
    cv_s <- outcome$cv$sd
    pick <- function(v, nm) if (is.null(v) || is.na(v[nm])) NA_real_ else unname(v[nm])
    row <- if (task == "classification") {
      data.frame(
        Model = name,
        CV_Accuracy = pick(cv_m, "Accuracy"),
        CV_Accuracy_SD = pick(cv_s, "Accuracy"),
        CV_F1 = pick(cv_m, "F1"),
        CV_Folds_OK = if (is.null(outcome$cv)) NA_integer_ else as.integer(outcome$cv$folds),
        Train_Accuracy = train_m[["Accuracy"]],
        Test_Accuracy = test_m[["Accuracy"]],
        Test_Precision = test_m[["Precision"]],
        Test_Recall = test_m[["Recall"]],
        Test_F1 = test_m[["F1"]],
        Overfit_Gap = train_m[["Accuracy"]] - test_m[["Accuracy"]],
        Train_Time_Sec = round(outcome$time, 3),
        Parameters = .params_to_string(outcome$params),
        stringsAsFactors = FALSE
      )
    } else {
      data.frame(
        Model = name,
        CV_RMSE = pick(cv_m, "RMSE"),
        CV_RMSE_SD = pick(cv_s, "RMSE"),
        CV_R2 = pick(cv_m, "R2"),
        CV_Folds_OK = if (is.null(outcome$cv)) NA_integer_ else as.integer(outcome$cv$folds),
        Train_RMSE = train_m[["RMSE"]],
        Test_RMSE = test_m[["RMSE"]],
        Test_MAE = test_m[["MAE"]],
        Test_R2 = test_m[["R2"]],
        RMSE_Ratio = if (train_m[["RMSE"]] > 0) test_m[["RMSE"]] / train_m[["RMSE"]] else NA_real_,
        Train_Time_Sec = round(outcome$time, 3),
        Parameters = .params_to_string(outcome$params),
        stringsAsFactors = FALSE
      )
    }
    summary_rows[[name]] <- row
  }
  if (length(fitted) == 0) {
    stop("All models failed: ",
         paste(names(failed), unlist(failed), sep = " -> ", collapse = "; "))
  }
  summary_table <- do.call(rbind, summary_rows)
  rownames(summary_table) <- NULL
  num_cols <- vapply(summary_table, is.numeric, logical(1))
  summary_table[num_cols] <- lapply(summary_table[num_cols], round, 4)
  primary_cv <- if (task == "classification") "CV_Accuracy" else "CV_RMSE"
  best_cv <- NULL
  if (!all(is.na(summary_table[[primary_cv]]))) {
    best_idx <- if (task == "classification") {
      which.max(summary_table[[primary_cv]])
    } else {
      which.min(summary_table[[primary_cv]])
    }
    best_cv <- summary_table$Model[best_idx]
  }
  list(
    task = task,
    target = if (is.null(prep$target)) "target" else prep$target,
    class_levels = class_levels,
    models = fitted,
    summary = summary_table,
    best_model_cv = best_cv,
    predictions = list(train = pred_train, test = pred_test),
    cv = cv_results,
    tuning = tuning,
    failed = failed,
    notes = c(data_notes, list(cv_issues = cv_issues)),
    task_source = if (task_auto) "auto" else "user",
    data = list(x_train = x_train, y_train = y_train,
                x_test = x_test, y_test = y_test),
    settings = list(cv_folds = cv_folds, tune = tune, seed = seed,
                    params = params)
  )
}

make_dalex_predict_function <- function(model) {
  if (model$task == "regression") {
    function(m, newdata) predict_ml_model(m, newdata, type = "response")
  } else if (length(model$class_levels) == 2) {
    function(m, newdata) predict_ml_model(m, newdata, type = "prob")[[2]]
  } else {
    function(m, newdata) as.matrix(predict_ml_model(m, newdata, type = "prob"))
  }
}

get_explainer_inputs <- function(result, model_name, dataset = c("test", "train")) {
  dataset <- match.arg(dataset)
  if (!model_name %in% names(result$models)) {
    stop("Unknown model. Available: ", paste(names(result$models), collapse = ", "))
  }
  model <- result$models[[model_name]]
  x <- result$data[[paste0("x_", dataset)]]
  y <- result$data[[paste0("y_", dataset)]]
  if (result$task == "classification" && length(result$class_levels) == 2) {
    y <- as.numeric(y == result$class_levels[2])
  }
  list(
    model = model,
    data = x,
    y = y,
    predict_function = make_dalex_predict_function(model),
    label = model_name,
    type = result$task
  )
}

suggest_task_type <- function(y) {
  y <- y[!is.na(y)]
  if (length(y) == 0) stop("The target has no non-missing values.")
  task <- detect_task_type(y)
  n_unique <- length(unique(y))
  categorical <- is.factor(y) || is.character(y) || is.logical(y)
  reason <- if (categorical) {
    "target is categorical"
  } else if (task == "classification") {
    sprintf("whole-number target with only %d distinct values", n_unique)
  } else {
    sprintf("numeric target with %d distinct values", n_unique)
  }
  list(task = task, reason = reason, n_unique = n_unique,
       ambiguous = (!categorical && task == "classification"))
}

save_training_result <- function(result, file) {
  if (!is.list(result) || is.null(result$models) || is.null(result$summary)) {
    stop("'result' must be the output of train_models().")
  }
  folder <- dirname(file)
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  saveRDS(result, file)
  invisible(file)
}

load_training_result <- function(file) {
  if (!file.exists(file)) stop("File not found: ", file)
  result <- readRDS(file)
  ok <- is.list(result) && !is.null(result$models) && !is.null(result$summary) &&
    all(vapply(result$models, inherits, logical(1), what = "bb_model"))
  if (!ok) stop("The file does not contain a valid train_models() result.")
  result
}

save_ml_model <- function(model, file) {
  if (!inherits(model, "bb_model")) stop("'model' must be a bb_model object.")
  folder <- dirname(file)
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  saveRDS(model, file)
  invisible(file)
}

load_ml_model <- function(file) {
  if (!file.exists(file)) stop("File not found: ", file)
  model <- readRDS(file)
  if (!inherits(model, "bb_model")) stop("The file does not contain a bb_model object.")
  model
}
