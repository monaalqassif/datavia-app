

# 1. VALIDATE INPUT
.validate_result <- function(result) {
  
  if (!is.list(result) ||
      is.null(result$models) ||
      is.null(result$summary) ||
      is.null(result$data)) {
    
    stop("Invalid input. Use train_models() result.")
  }
  
  if (length(result$models) == 0) {
    stop("No trained models found.")
  }
  
  invisible(TRUE)
}


# 2. MODEL COMPARISON
compare_models <- function(result) {
  
  .validate_result(result)
  
  comparison <- result$summary
  
  if (result$task == "classification") {
    
    metric <- "Test_Accuracy"
    decreasing <- TRUE
    
  } else {
    
    metric <- "Test_RMSE"
    decreasing <- FALSE
  }
  
  if (!metric %in% names(comparison)) {
    stop("Required evaluation metric not found: ", metric)
  }
  
  comparison <- comparison[
    order(comparison[[metric]], decreasing = decreasing),
    ,
    drop = FALSE
  ]
  
  rownames(comparison) <- NULL
  
  comparison
}


# 3. EVALUATE ONE MODEL
evaluate_model <- function(result, model_name) {
  
  .validate_result(result)
  
  if (!model_name %in% names(result$models)) {
    stop("Model not found.")
  }
  
  output <- result$summary[
    result$summary$Model == model_name,
    ,
    drop = FALSE
  ]
  
  if (nrow(output) == 0) {
    stop("Model evaluation not found.")
  }
  
  output
}


# 4. PERMUTATION FEATURE IMPORTANCE
get_feature_importance <- function(
    result,
    model_name,
    dataset = "test",
    repeats = 10,
    seed = 123
) {
  
  .validate_result(result)
  
  if (!model_name %in% names(result$models)) {
    stop("Model not found.")
  }
  
  if (!dataset %in% c("train", "test")) {
    stop("Dataset must be train or test.")
  }
  
  if (repeats < 1) {
    stop("Repeats must be at least 1.")
  }
  
  model <- result$models[[model_name]]
  
  x <- result$data[[paste0("x_", dataset)]]
  y <- result$data[[paste0("y_", dataset)]]
  
  if (is.null(x) || is.null(y)) {
    stop("Dataset not found in training result.")
  }
  
  # Baseline performance
  if (result$task == "regression") {
    
    baseline_pred <- predict_ml_model(
      model, x, type = "response"
    )
    
    baseline <- sqrt(mean((y - baseline_pred)^2))
    
  } else {
    
    baseline_pred <- predict_ml_model(
      model, x, type = "class"
    )
    
    baseline <- mean(
      as.character(y) == as.character(baseline_pred)
    )
  }
  
  set.seed(seed)
  
  importance <- lapply(names(x), function(feature) {
    
    scores <- replicate(repeats, {
      
      shuffled <- x
      
      shuffled[[feature]] <- sample(
        shuffled[[feature]]
      )
      
      if (result$task == "regression") {
        
        pred <- predict_ml_model(
          model, shuffled, type = "response"
        )
        
        sqrt(mean((y - pred)^2))
        
      } else {
        
        pred <- predict_ml_model(
          model, shuffled, type = "class"
        )
        
        mean(
          as.character(y) == as.character(pred)
        )
      }
    })
    
    if (result$task == "regression") {
      difference <- scores - baseline
    } else {
      difference <- baseline - scores
    }
    
    data.frame(
      Feature = feature,
      Importance = mean(difference),
      SD = stats::sd(difference)
    )
  })
  
  importance <- do.call(rbind, importance)
  
  importance <- importance[
    order(-importance$Importance),
    ,
    drop = FALSE
  ]
  
  rownames(importance) <- NULL
  
  importance
}


# 5. EXPLAIN INDIVIDUAL PREDICTION USING DALEX
explain_prediction <- function(
    result,
    model_name,
    row = 1,
    dataset = "test"
) {
  
  .validate_result(result)
  
  if (!requireNamespace("DALEX", quietly = TRUE)) {
    stop("Install DALEX first.")
  }
  
  if (!model_name %in% names(result$models)) {
    stop("Model not found.")
  }
  
  if (!dataset %in% c("train", "test")) {
    stop("Dataset must be train or test.")
  }
  
  model <- result$models[[model_name]]
  
  if (result$task == "classification" &&
      length(result$class_levels) != 2) {
    
    stop("This explanation function supports binary classification only.")
  }
  
  x <- result$data[[paste0("x_", dataset)]]
  y <- result$data[[paste0("y_", dataset)]]
  
  if (row < 1 || row > nrow(x) || row != as.integer(row)) {
    stop("Invalid row number.")
  }
  
  if (result$task == "classification") {
    
    positive_class <- result$class_levels[2]
    
    y_explain <- as.numeric(
      as.character(y) == positive_class
    )
    
    predict_function <- function(m, newdata) {
      
      predict_ml_model(
        m,
        newdata,
        type = "prob"
      )[[2]]
    }
    
  } else {
    
    y_explain <- as.numeric(y)
    
    predict_function <- function(m, newdata) {
      
      predict_ml_model(
        m,
        newdata,
        type = "response"
      )
    }
  }
  
  explainer <- DALEX::explain(
    model = model,
    data = x,
    y = y_explain,
    predict_function = predict_function,
    label = model_name,
    verbose = FALSE
  )
  
  explanation <- DALEX::predict_parts(
    explainer,
    new_observation = x[row, , drop = FALSE],
    type = "break_down"
  )
  
  list(
    model = model_name,
    observation = x[row, , drop = FALSE],
    explanation = explanation,
    plot = plot(explanation)
  )
}


# 6. OVERFITTING DETECTION
detect_overfitting <- function(result) {
  
  .validate_result(result)
  
  summary <- result$summary
  
  if (result$task == "classification") {
    
    train_metric <- "Train_Accuracy"
    test_metric <- "Test_Accuracy"
    
    if (!all(c(train_metric, test_metric) %in% names(summary))) {
      stop("Training and testing accuracy columns are required.")
    }
    
    gap <- summary[[train_metric]] - summary[[test_metric]]
    
    status <- ifelse(
      gap > 0.10,
      "Possible Overfitting",
      ifelse(
        gap > 0.05,
        "Moderate Performance Gap",
        "No Large Performance Gap"
      )
    )
    
  } else {
    
    if (!"RMSE_Ratio" %in% names(summary)) {
      stop("RMSE_Ratio not found.")
    }
    
    gap <- summary$RMSE_Ratio
    
    status <- ifelse(
      is.na(gap),
      "Unavailable",
      ifelse(
        gap > 1.5,
        "Possible Overfitting",
        ifelse(
          gap > 1.2,
          "Moderate Performance Gap",
          "No Large Performance Gap"
        )
      )
    )
  }
  
  data.frame(
    Model = summary$Model,
    Performance_Gap = round(gap, 4),
    Status = status
  )
}


# 7. MODEL COMPARISON PLOT
plot_model_comparison <- function(result) {
  
  comparison <- compare_models(result)
  
  if (result$task == "classification") {
    
    metric <- "Test_Accuracy"
    label <- "Accuracy"
    
  } else {
    
    metric <- "Test_RMSE"
    label <- "RMSE"
  }
  
  ggplot2::ggplot(
    comparison,
    ggplot2::aes(
      x = reorder(Model, .data[[metric]]),
      y = .data[[metric]]
    )
  ) +
    
    ggplot2::geom_col(
      fill = "#A8D83A"
    ) +
    
    ggplot2::coord_flip() +
    
    ggplot2::labs(
      title = "Model Performance Comparison",
      x = "Machine Learning Models",
      y = label
    ) +
    
    ggplot2::theme_minimal()
}


# 8. FEATURE IMPORTANCE PLOT
plot_feature_importance <- function(
    result,
    model_name,
    dataset = "test"
) {
  
  importance <- get_feature_importance(
    result,
    model_name,
    dataset
  )
  
  ggplot2::ggplot(
    importance,
    ggplot2::aes(
      x = reorder(Feature, Importance),
      y = Importance
    )
  ) +
    
    ggplot2::geom_col(
      fill = "#A8D83A"
    ) +
    
    ggplot2::coord_flip() +
    
    ggplot2::labs(
      title = paste("Feature Importance -", model_name),
      x = "Features",
      y = "Permutation Importance"
    ) +
    
    ggplot2::theme_minimal()
}


# 9. STUDENT 4 MODULE INFORMATION
student4_info <- function() {
  
  cat("\n")
  cat("====================================\n")
  cat(" BLACK BOX - STUDENT 4\n")
  cat(" Explainability & Evaluation\n")
  cat("====================================\n")
  
  cat("Available Functions:\n")
  cat("1. compare_models()\n")
  cat("2. evaluate_model()\n")
  cat("3. get_feature_importance()\n")
  cat("4. explain_prediction()\n")
  cat("5. detect_overfitting()\n")
  cat("6. plot_model_comparison()\n")
  cat("7. plot_feature_importance()\n")
  
  cat("====================================\n")
}

