bb_plot_theme <- function(theme_mode = "dark") {
  is_dark <- identical(theme_mode, "dark")
  bg_col   <- if (is_dark) "#1B1824" else "#FFFFFF"
  text_col <- if (is_dark) "#F8F7FC" else "#161224"
  mute_col <- if (is_dark) "#A9A2BD" else "#5C5470"
  grid_col <- if (is_dark) "#2D2444" else "#EDE9FE"
  
  ggplot2::theme(
    plot.background   = ggplot2::element_rect(fill = bg_col, color = NA),
    panel.background  = ggplot2::element_rect(fill = bg_col, color = NA),
    panel.grid.major  = ggplot2::element_line(color = grid_col, linewidth = 0.4),
    panel.grid.minor  = ggplot2::element_blank(),
    text              = ggplot2::element_text(color = text_col),
    plot.title        = ggplot2::element_text(color = text_col, face = "bold", size = 13),
    axis.text         = ggplot2::element_text(color = mute_col, size = 10),
    axis.title        = ggplot2::element_text(color = text_col, face = "bold", size = 11)
  )
}

plotly_bb_layout <- function(p, theme_mode = "dark", title_txt = NULL, l_margin = 40) {
  is_dark <- identical(theme_mode, "dark")
  txt_col <- if (is_dark) "#F8F7FC" else "#161224"
  grd_col <- if (is_dark) "rgba(167,139,250,0.14)" else "rgba(124,58,237,0.12)"
  
  p |>
    plotly::layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font = list(color = txt_col, family = "Inter", size = 12),
      xaxis = list(gridcolor = grd_col, zerolinecolor = grd_col, automargin = TRUE),
      yaxis = list(gridcolor = grd_col, zerolinecolor = grd_col, automargin = TRUE),
      margin = list(l = l_margin, r = 20, t = 60, b = 40),
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.18, yanchor = "bottom", font = list(size = 11))
    ) |>
    plotly::config(displaylogo = FALSE, responsive = TRUE)
}

compute_data_health <- function(df) {
  ov <- data_overview(df)
  md <- missing_duplicates(df)
  total_cells <- ov$rows * ov$columns
  missing_pct <- if (total_cells > 0) (md$total_missing / total_cells) * 100 else 0
  dup_pct <- md$duplicate_percentage
  
  const_cols <- names(df)[vapply(df, function(col) length(unique(col[!is.na(col)])) <= 1, logical(1))]
  high_card_cols <- names(df)[vapply(df, function(col) {
    !is.numeric(col) && length(unique(col[!is.na(col)])) > max(30, 0.5 * nrow(df))
  }, logical(1))]
  
  outlier_cols <- names(df)[vapply(df, function(col) {
    if (!is.numeric(col)) return(FALSE)
    x <- col[is.finite(col)]
    if (length(x) < 8) return(FALSE)
    q <- stats::quantile(x, c(0.25, 0.75), na.rm = TRUE)
    iqr <- q[2] - q[1]
    if (iqr <= 0) return(FALSE)
    mean(x < (q[1] - 1.5 * iqr) | x > (q[2] + 1.5 * iqr)) > 0.05
  }, logical(1))]
  
  score <- max(0, round(100 - min(35, missing_pct * 1.5) - min(20, dup_pct * 1.2) -
                          min(20, length(const_cols) * 8) - min(25, length(high_card_cols) * 10)))
  
  findings <- list()
  if (md$total_missing > 0) {
    miss_cols <- md$missing[md$missing$Missing_Count > 0, , drop = FALSE]
    findings[[length(findings) + 1]] <- list(
      level = "warning",
      title = sprintf("Missing Values: %s cells (%.2f%%)", format(md$total_missing, big.mark = ","), missing_pct),
      explanation = paste("Affected columns:", paste(utils::head(miss_cols$Column, 4), collapse = ", ")),
      advice = "Use Median imputation (if skewed) or Mean in Preprocessing."
    )
  }
  if (md$duplicate_count > 0) {
    findings[[length(findings) + 1]] <- list(
      level = "warning",
      title = sprintf("Duplicate Rows: %d rows (%.2f%%)", md$duplicate_count, dup_pct),
      explanation = "Repeated rows can bias model accuracy.",
      advice = "Keep 'Remove duplicates' checked in Preprocessing."
    )
  }
  if (length(outlier_cols) > 0) {
    findings[[length(findings) + 1]] <- list(
      level = "info",
      title = sprintf("Outliers Detected in %d numeric columns", length(outlier_cols)),
      explanation = paste("Columns with >5% extreme values:", paste(utils::head(outlier_cols, 4), collapse = ", ")),
      advice = "Check these values. Median imputation and tree-based models are less sensitive to outliers."
    )
  }
  if (length(const_cols) > 0) {
    findings[[length(findings) + 1]] <- list(
      level = "info",
      title = sprintf("Constant Columns: %d", length(const_cols)),
      explanation = paste("Single-value columns:", paste(const_cols, collapse = ", ")),
      advice = "Exclude them in Preprocessing; they carry no signal."
    )
  }
  if (length(high_card_cols) > 0) {
    findings[[length(findings) + 1]] <- list(
      level = "warning",
      title = sprintf("Text / Date ID Columns: %d", length(high_card_cols)),
      explanation = paste("High unique values:", paste(utils::head(high_card_cols, 3), collapse = ", ")),
      advice = "Auto-selected in Ignore Columns during Preprocessing."
    )
  }
  if (length(findings) == 0) {
    findings[[1]] <- list(
      level = "good",
      title = "Dataset Health: Excellent (100%)",
      explanation = "No missing cells, duplicates, constant columns, or heavy outliers found.",
      advice = "Proceed straight to Preprocessing and select your Target."
    )
  }
  
  list(score = score, missing_pct = round(missing_pct, 2), duplicate_count = md$duplicate_count,
       const_cols = const_cols, high_card_cols = high_card_cols, outlier_cols = outlier_cols, findings = findings)
}

plotly_distribution <- function(df, col, bins = 25, theme_mode = "dark") {
  x <- df[[col]]
  if (is.numeric(x)) {
    xv <- x[is.finite(x)]
    h <- graphics::hist(xv, breaks = bins, plot = FALSE)
    p <- plotly::plot_ly(
      x = h$mids, y = h$counts, type = "bar",
      marker = list(
        color = h$counts,
        colorscale = list(c(0, "#DDD6FE"), c(0.5, "#A78BFA"), c(1, "#6D28D9")),
        line = list(color = "rgba(255,255,255,0.35)", width = 1)
      ),
      hovertemplate = paste0(col, ": %{x:.2f}<br>Count: %{y}<extra></extra>")
    )
    plotly_bb_layout(p, theme_mode)
  } else {
    tb <- sort(table(as.character(x[!is.na(x)])), decreasing = TRUE)
    tb <- utils::head(tb, 12)
    cats <- rev(names(tb))
    vals <- rev(as.numeric(tb))
    pal <- grDevices::colorRampPalette(c("#DDD6FE", "#A78BFA", "#6D28D9"))(length(cats))
    p <- plotly::plot_ly(
      x = vals, y = factor(cats, levels = cats), type = "bar", orientation = "h",
      marker = list(color = pal),
      hovertemplate = "%{y}: %{x}<extra></extra>"
    )
    plotly_bb_layout(p, theme_mode)
  }
}

plotly_correlation <- function(df, theme_mode = "dark") {
  corr <- plot_correlation(df)
  if (is.null(corr)) return(NULL)
  m <- round(corr$matrix, 2)
  p <- plotly::plot_ly(
    x = colnames(m), y = rownames(m), z = m, type = "heatmap",
    colorscale = list(c(0, "#F43F5E"), c(0.5, "#F5F3FF"), c(1, "#6D28D9")),
    zmin = -1, zmax = 1,
    hovertemplate = "%{x} × %{y}<br>Corr: %{z}<extra></extra>"
  )
  plotly_bb_layout(p, theme_mode)
}

plotly_model_comparison <- function(result, theme_mode = "dark") {
  comp <- compare_models(result)
  metric <- if (result$task == "classification") "Test_Accuracy" else "Test_RMSE"
  vals <- comp[[metric]]
  models <- comp$Model
  ord <- if (result$task == "classification") order(vals) else order(-vals)
  models <- models[ord]
  vals <- vals[ord]
  pal <- grDevices::colorRampPalette(c("#DDD6FE", "#A78BFA", "#6D28D9"))(length(models))
  p <- plotly::plot_ly(
    x = vals, y = factor(models, levels = models), type = "bar", orientation = "h",
    text = round(vals, 4), textposition = "outside",
    marker = list(color = pal)
  )
  plotly_bb_layout(p, theme_mode) |> plotly::layout(xaxis = list(title = metric, rangemode = "tozero"))
}

plotly_train_vs_test <- function(result, theme_mode = "dark") {
  comp <- compare_models(result)
  if (result$task == "classification") {
    p <- plotly::plot_ly(comp, x = ~Model, y = ~Train_Accuracy, type = "bar", name = "Train Acc", marker = list(color = "#DDD6FE")) |>
      plotly::add_trace(y = ~CV_Accuracy, name = "CV Acc", marker = list(color = "#A78BFA")) |>
      plotly::add_trace(y = ~Test_Accuracy, name = "Test Acc", marker = list(color = "#6D28D9"))
    plotly_bb_layout(p, theme_mode) |> plotly::layout(barmode = "group", yaxis = list(title = "Accuracy"))
  } else {
    p <- plotly::plot_ly(comp, x = ~Model, y = ~Train_RMSE, type = "bar", name = "Train RMSE", marker = list(color = "#DDD6FE")) |>
      plotly::add_trace(y = ~CV_RMSE, name = "CV RMSE", marker = list(color = "#A78BFA")) |>
      plotly::add_trace(y = ~Test_RMSE, name = "Test RMSE", marker = list(color = "#6D28D9"))
    plotly_bb_layout(p, theme_mode) |> plotly::layout(barmode = "group", yaxis = list(title = "RMSE"))
  }
}

plotly_feature_importance <- function(imp_df, model_name, theme_mode = "dark") {
  imp <- utils::head(imp_df[!grepl("__OTHER__", imp_df$Feature), , drop = FALSE], 12)
  imp <- imp[order(imp$Importance), , drop = FALSE]
  pal <- grDevices::colorRampPalette(c("#DDD6FE", "#A78BFA", "#6D28D9"))(nrow(imp))
  p <- plotly::plot_ly(
    x = imp$Importance, y = factor(imp$Feature, levels = imp$Feature),
    type = "bar", orientation = "h",
    marker = list(color = pal),
    hovertemplate = "%{y}<br>Importance: %{x:.4f}<extra></extra>"
  )
  plotly_bb_layout(p, theme_mode)
}

plot_confusion_matrix <- function(result, model_name, dataset = "test", theme_mode = "dark") {
  pred_tbl <- result$predictions[[dataset]][[model_name]]
  lv <- result$class_levels
  cm <- table(Actual = factor(pred_tbl$actual, levels = lv), Predicted = factor(pred_tbl$predicted, levels = lv))
  cm_df <- as.data.frame(cm)
  ggplot2::ggplot(cm_df, ggplot2::aes(x = Predicted, y = Actual, fill = Freq)) +
    ggplot2::geom_tile(color = "#ffffff") +
    ggplot2::geom_text(ggplot2::aes(label = Freq), fontface = "bold", size = 4.5) +
    ggplot2::scale_fill_gradient(low = "#EDE9FE", high = "#6D28D9") +
    ggplot2::scale_y_discrete(limits = rev(lv)) +
    ggplot2::labs(title = paste("Confusion Matrix -", model_name)) +
    ggplot2::theme_minimal() + bb_plot_theme(theme_mode)
}

plotly_confusion_matrix <- function(result, model_name, dataset = "test", theme_mode = "dark") {
  pred_tbl <- result$predictions[[dataset]][[model_name]]
  lv <- result$class_levels
  m <- unclass(table(Actual = factor(pred_tbl$actual, levels = lv),
                     Predicted = factor(pred_tbl$predicted, levels = lv)))
  p <- plotly::plot_ly(
    x = colnames(m), y = rownames(m), z = m, type = "heatmap",
    colorscale = list(c(0, "#EDE9FE"), c(0.5, "#A78BFA"), c(1, "#6D28D9")),
    hovertemplate = "Actual: %{y}<br>Predicted: %{x}<br>Count: %{z}<extra></extra>"
  ) |>
    plotly::add_annotations(
      x = rep(colnames(m), each = nrow(m)),
      y = rep(rownames(m), times = ncol(m)),
      text = as.character(as.vector(m)),
      showarrow = FALSE, font = list(color = "#161224", size = 14), bgcolor = "rgba(255,255,255,0.8)"
    )
  plotly_bb_layout(p, theme_mode) |> plotly::layout(yaxis = list(autorange = "reversed"))
}

get_per_class_metrics <- function(result, model_name, dataset = "test") {
  pred_tbl <- result$predictions[[dataset]][[model_name]]
  lv <- result$class_levels
  cm <- table(Actual = factor(pred_tbl$actual, levels = lv), Predicted = factor(pred_tbl$predicted, levels = lv))
  tp <- diag(cm); actual_n <- rowSums(cm); pred_n <- colSums(cm)
  prec <- ifelse(pred_n > 0, tp / pred_n, 0)
  rec  <- ifelse(actual_n > 0, tp / actual_n, 0)
  f1   <- ifelse(prec + rec > 0, 2 * prec * rec / (prec + rec), 0)
  data.frame(Class = lv, Support = as.integer(actual_n), Precision = round(prec, 4),
             Recall = round(rec, 4), F1_Score = round(f1, 4), stringsAsFactors = FALSE)
}

plotly_roc_curve <- function(result, model_name, dataset = "test", theme_mode = "dark") {
  if (!requireNamespace("pROC", quietly = TRUE)) return(NULL)
  pred_tbl <- result$predictions[[dataset]][[model_name]]
  lv <- result$class_levels
  actual <- factor(pred_tbl$actual, levels = lv)
  pal <- c("#8B5CF6", "#EC4899", "#38BDF8", "#F59E0B", "#10B981")
  p <- plotly::plot_ly() |>
    plotly::add_segments(x = 0, xend = 1, y = 0, yend = 1, line = list(dash = "dash", color = "#94a3b8"), name = "Random")
  
  added <- FALSE
  targets <- if (length(lv) == 2) lv[2] else lv
  for (i in seq_along(targets)) {
    cls <- targets[i]
    pcol <- paste0("prob_", cls)
    if (!pcol %in% names(pred_tbl)) next
    bin_y <- ifelse(as.character(actual) == cls, 1, 0)
    if (length(unique(bin_y)) < 2) next
    r <- tryCatch(pROC::roc(bin_y, pred_tbl[[pcol]], levels = c(0, 1), direction = "<", quiet = TRUE), error = function(e) NULL)
    if (!is.null(r)) {
      added <- TRUE
      auc_v <- round(as.numeric(pROC::auc(r)), 3)
      df_r <- data.frame(fpr = 1 - r$specificities, tpr = r$sensitivities)
      df_r <- df_r[order(df_r$fpr, df_r$tpr), ]
      p <- p |> plotly::add_trace(x = df_r$fpr, y = df_r$tpr, type = "scatter", mode = "lines",
                                  name = paste0(cls, " (AUC=", auc_v, ")"),
                                  line = list(color = pal[(i - 1) %% length(pal) + 1], width = 3))
    }
  }
  if (!added) return(NULL)
  plotly_bb_layout(p, theme_mode)
}

plot_actual_vs_predicted <- function(result, model_name, dataset = "test", theme_mode = "dark") {
  pred_tbl <- result$predictions[[dataset]][[model_name]]
  ggplot2::ggplot(pred_tbl, ggplot2::aes(x = actual, y = predicted)) +
    ggplot2::geom_point(color = "#8B5CF6", alpha = 0.65) +
    ggplot2::geom_abline(slope = 1, intercept = 0, color = "#F43F5E", linetype = "dashed") +
    ggplot2::labs(title = paste("Actual vs Predicted -", model_name)) +
    ggplot2::theme_minimal() + bb_plot_theme(theme_mode)
}

plotly_avp <- function(result, model_name, dataset = "test", theme_mode = "dark") {
  pred_tbl <- utils::head(result$predictions[[dataset]][[model_name]], 3000)
  rng <- range(c(pred_tbl$actual, pred_tbl$predicted), na.rm = TRUE)
  p <- plotly::plot_ly(pred_tbl, x = ~actual, y = ~predicted, type = "scatter", mode = "markers",
                       marker = list(color = ~abs(residual), colorscale = list(c(0, "#A78BFA"), c(1, "#F43F5E")), opacity = 0.75),
                       name = "Predictions") |>
    plotly::add_segments(x = rng[1], xend = rng[2], y = rng[1], yend = rng[2],
                         line = list(color = "#6D28D9", dash = "dash", width = 2), name = "Ideal")
  plotly_bb_layout(p, theme_mode)
}

plotly_residuals <- function(result, model_name, dataset = "test", theme_mode = "dark") {
  pred_tbl <- utils::head(result$predictions[[dataset]][[model_name]], 3000)
  rng <- range(pred_tbl$predicted, na.rm = TRUE)
  p <- plotly::plot_ly(pred_tbl, x = ~predicted, y = ~residual, type = "scatter", mode = "markers",
                       marker = list(color = "#A78BFA", opacity = 0.65), name = "Residuals") |>
    plotly::add_segments(x = rng[1], xend = rng[2], y = 0, yend = 0,
                         line = list(color = "#F43F5E", dash = "dash", width = 2), name = "Zero Error")
  plotly_bb_layout(p, theme_mode)
}

get_worst_errors <- function(result, model_name, dataset = "test", n = 15) {
  pred_tbl <- result$predictions[[dataset]][[model_name]]
  x_df <- result$data[[paste0("x_", dataset)]]
  if (result$task == "classification") {
    wrong <- which(as.character(pred_tbl$actual) != as.character(pred_tbl$predicted))
    if (length(wrong) == 0) return(data.frame())
    pcols <- grep("^prob_", names(pred_tbl), value = TRUE)
    conf <- apply(as.matrix(pred_tbl[wrong, pcols, drop = FALSE]), 1, max)
    out <- cbind(Row = wrong, Actual = as.character(pred_tbl$actual[wrong]),
                 Predicted = as.character(pred_tbl$predicted[wrong]), Confidence = round(conf, 4),
                 x_df[wrong, utils::head(names(x_df), 4), drop = FALSE])
    utils::head(out[order(-out$Confidence), , drop = FALSE], n)
  } else {
    ord <- utils::head(order(-abs(pred_tbl$residual)), n)
    cbind(Row = ord, Actual = round(pred_tbl$actual[ord], 3),
          Predicted = round(pred_tbl$predicted[ord], 3),
          Abs_Error = round(abs(pred_tbl$residual[ord]), 3),
          x_df[ord, utils::head(names(x_df), 4), drop = FALSE])
  }
}

safe_explain_prediction <- function(result, model_name, row = 1, dataset = "test", new_obs = NULL) {
  if (is.null(new_obs) && (result$task == "regression" || length(result$class_levels) == 2)) {
    return(explain_prediction(result, model_name, row = row, dataset = dataset))
  }
  inp <- get_explainer_inputs(result, model_name, dataset = dataset)
  obs <- if (!is.null(new_obs)) new_obs else inp$data[row, , drop = FALSE]
  explainer <- DALEX::explain(model = inp$model, data = inp$data, y = inp$y,
                              predict_function = inp$predict_function, label = model_name, verbose = FALSE)
  explanation <- DALEX::predict_parts(explainer, new_observation = obs, type = "break_down")
  list(model = model_name, observation = obs, explanation = explanation, plot = plot(explanation))
}

transform_new_observation <- function(raw_values, prep) {
  orig_preds <- prep$summary$original_predictors
  params <- prep$preprocessing_parameters
  df_one <- as.data.frame(raw_values, stringsAsFactors = FALSE)
  for (col in orig_preds) {
    if (!col %in% names(df_one) || is.na(df_one[[col]]) || identical(df_one[[col]], "")) df_one[[col]] <- params$imputation[[col]]
  }
  cat_cols <- names(params$encoding_levels)
  num_cols <- setdiff(orig_preds, cat_cols)
  for (col in num_cols) df_one[[col]] <- as.numeric(df_one[[col]])
  for (col in cat_cols) {
    val <- as.character(df_one[[col]])
    lv <- params$encoding_levels[[col]]
    if (!val %in% lv) val <- "__OTHER__"
    df_one[[col]] <- factor(val, levels = lv)
  }
  out <- if (length(cat_cols) > 0) {
    cbind(df_one[, num_cols, drop = FALSE], as.data.frame(stats::model.matrix(~ . - 1, data = df_one[, cat_cols, drop = FALSE]), check.names = FALSE))
  } else df_one[, num_cols, drop = FALSE]
  for (col in setdiff(names(prep$x_train), names(out))) out[[col]] <- 0
  out <- out[, names(prep$x_train), drop = FALSE]
  sc_mode <- prep$summary$scaling
  if (!identical(sc_mode, "none") && length(params$scaling) > 0) {
    for (col in names(params$scaling)) {
      if (col %in% names(out)) {
        sc <- params$scaling[[col]]
        out[[col]] <- if (identical(sc_mode, "standard")) (out[[col]] - sc$center) / sc$scale else (out[[col]] - sc$min) / sc$range
      }
    }
  }
  out
}