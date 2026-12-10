plotly_distribution <- function(df, col, bins = 25, theme_mode = "dark") {
  pal <- bb_palette(theme_mode)
  x <- df[[col]]
  if (is.numeric(x)) {
    xv <- x[is.finite(x)]
    h <- graphics::hist(xv, breaks = bins, plot = FALSE)
    p <- plotly::plot_ly(
      x = h$mids, y = h$counts, type = "bar",
      marker = list(
        color = h$counts,
        colorscale = list(c(0, pal$ramp[1]), c(0.5, pal$ramp[2]), c(1, pal$ramp[3])),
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
    p <- plotly::plot_ly(
      x = vals, y = factor(cats, levels = cats), type = "bar", orientation = "h",
      marker = list(color = bb_ramp(length(cats), theme_mode)),
      hovertemplate = "%{y}: %{x}<extra></extra>"
    )
    plotly_bb_layout(p, theme_mode)
  }
}

plotly_correlation <- function(df, theme_mode = "dark") {
  pal <- bb_palette(theme_mode)
  corr <- plot_correlation(df)
  if (is.null(corr)) return(NULL)
  m <- round(corr$matrix, 2)
  p <- plotly::plot_ly(
    x = colnames(m), y = rownames(m), z = m, type = "heatmap",
    colorscale = pal$heat,
    zmin = -1, zmax = 1,
    hovertemplate = "%{x} × %{y}<br>Corr: %{z}<extra></extra>"
  )
  plotly_bb_layout(p, theme_mode)
}

plotly_model_comparison <- function(result, theme_mode = "dark") {
  spec <- bb_resolve_task(result)
  pal <- bb_palette(theme_mode)
  comp <- bb_rank(result$summary, result$task)
  vals <- comp[[spec$headline]]
  models <- comp$Model
  ord <- if (spec$is_class) order(vals) else order(-vals)
  models <- models[ord]
  vals <- vals[ord]
  p <- plotly::plot_ly(
    x = vals, y = factor(models, levels = models), type = "bar", orientation = "h",
    text = round(vals, 4), textposition = "outside",
    marker = list(color = bb_ramp(length(models), theme_mode))
  )
  plotly_bb_layout(p, theme_mode) |> plotly::layout(xaxis = list(title = spec$headline, rangemode = "tozero"))
}

plotly_train_vs_test <- function(result, theme_mode = "dark") {
  bb_split_traces(result, theme_mode)
}

plotly_feature_importance <- function(imp_df, model_name, theme_mode = "dark") {
  imp <- utils::head(imp_df[!grepl("__OTHER__", imp_df$Feature), , drop = FALSE], 12)
  imp <- imp[order(imp$Importance), , drop = FALSE]
  p <- plotly::plot_ly(
    x = imp$Importance, y = factor(imp$Feature, levels = imp$Feature),
    type = "bar", orientation = "h",
    marker = list(color = bb_ramp(nrow(imp), theme_mode)),
    hovertemplate = "%{y}<br>Importance: %{x:.4f}<extra></extra>"
  )
  plotly_bb_layout(p, theme_mode)
}

plotly_confusion_matrix <- function(result, model_name, dataset = "test", theme_mode = "dark") {
  pal <- bb_palette(theme_mode)
  m <- unclass(bb_confusion(result, model_name, dataset))
  p <- plotly::plot_ly(
    x = colnames(m), y = rownames(m), z = m, type = "heatmap",
    colorscale = pal$confusion,
    hovertemplate = "Actual: %{y}<br>Predicted: %{x}<br>Count: %{z}<extra></extra>"
  ) |>
    plotly::add_annotations(
      x = rep(colnames(m), each = nrow(m)),
      y = rep(rownames(m), times = ncol(m)),
      text = as.character(as.vector(m)),
      showarrow = FALSE, font = list(color = pal$label_text, size = 14), bgcolor = pal$label_bg
    )
  plotly_bb_layout(p, theme_mode) |> plotly::layout(yaxis = list(autorange = "reversed"))
}

plotly_roc_curve <- function(result, model_name, dataset = "test", theme_mode = "dark") {
  pal <- bb_palette(theme_mode)
  if (!requireNamespace("pROC", quietly = TRUE)) return(NULL)
  pred_tbl <- result$predictions[[dataset]][[model_name]]
  lv <- result$class_levels
  actual <- factor(pred_tbl$actual, levels = lv)
  p <- plotly::plot_ly() |>
    plotly::add_segments(x = 0, xend = 1, y = 0, yend = 1,
                         line = list(dash = "dash", color = pal$dash), name = "Random")

  added <- FALSE
  targets <- if (length(lv) == 2) lv[2] else lv
  for (i in seq_along(targets)) {
    cls <- targets[i]
    pcol <- paste0("prob_", cls)
    if (!pcol %in% names(pred_tbl)) next
    bin_y <- ifelse(as.character(actual) == cls, 1, 0)
    if (length(unique(bin_y)) < 2) next
    r <- tryCatch(pROC::roc(bin_y, pred_tbl[[pcol]], levels = c(0, 1), direction = "<", quiet = TRUE),
                  error = function(e) NULL)
    if (!is.null(r)) {
      added <- TRUE
      auc_v <- round(as.numeric(pROC::auc(r)), 3)
      df_r <- data.frame(fpr = 1 - r$specificities, tpr = r$sensitivities)
      df_r <- df_r[order(df_r$fpr, df_r$tpr), ]
      p <- p |> plotly::add_trace(x = df_r$fpr, y = df_r$tpr, type = "scatter", mode = "lines",
                                  name = paste0(cls, " (AUC=", auc_v, ")"),
                                  line = list(color = pal$curves[(i - 1) %% length(pal$curves) + 1], width = 3))
    }
  }
  if (!added) return(NULL)
  plotly_bb_layout(p, theme_mode)
}

plotly_avp <- function(result, model_name, dataset = "test", theme_mode = "dark") {
  pal <- bb_palette(theme_mode)
  pred_tbl <- utils::head(result$predictions[[dataset]][[model_name]], 3000)
  rng <- range(c(pred_tbl$actual, pred_tbl$predicted), na.rm = TRUE)
  p <- plotly::plot_ly(pred_tbl, x = ~actual, y = ~predicted, type = "scatter", mode = "markers",
                       marker = list(color = ~abs(residual), colorscale = pal$residual, opacity = 0.75),
                       name = "Predictions") |>
    plotly::add_segments(x = rng[1], xend = rng[2], y = rng[1], yend = rng[2],
                         line = list(color = pal$accent, dash = "dash", width = 2), name = "Ideal")
  plotly_bb_layout(p, theme_mode)
}

plotly_residuals <- function(result, model_name, dataset = "test", theme_mode = "dark") {
  pal <- bb_palette(theme_mode)
  pred_tbl <- utils::head(result$predictions[[dataset]][[model_name]], 3000)
  p <- plotly::plot_ly(pred_tbl, x = ~predicted, y = ~residual, type = "scatter", mode = "markers",
                       marker = list(color = pal$accent, opacity = 0.65), name = "Residuals") |>
    plotly::add_segments(x = min(pred_tbl$predicted), xend = max(pred_tbl$predicted), y = 0, yend = 0,
                         line = list(color = pal$danger, dash = "dash", width = 2), name = "Zero Error")
  plotly_bb_layout(p, theme_mode)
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
