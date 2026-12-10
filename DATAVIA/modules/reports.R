
# ============================================================
# DATAVIA - Report Generator Module (Student 5)
# Generates a standalone styled HTML Report.
# Charts are drawn as pure HTML/SVG (no ggplot / png device),
# so the report never fails because of a graphics error.
# ============================================================

.esc <- function(x) htmltools::htmlEscape(as.character(x))

# تشغيل أي جزء من التقرير بأمان: لو حصل خطأ يظهر تنبيه بدل ما التقرير كله يقع
.safe_section <- function(expr, label = "this section") {
  tryCatch(expr, error = function(e) {
    sprintf('<div class="callout warn">Could not build %s: %s</div>', .esc(label), .esc(conditionMessage(e)))
  })
}

# جدول HTML من الداتا
.df_to_html_table <- function(df, max_rows = 25) {
  if (is.null(df) || nrow(df) == 0) return("<p><em>No data available.</em></p>")
  df <- utils::head(as.data.frame(df), max_rows)
  headers <- paste0("<th>", .esc(names(df)), "</th>", collapse = "")
  rows_html <- vapply(seq_len(nrow(df)), function(i) {
    cells <- vapply(df[i, , drop = FALSE], function(v) {
      v <- v[[1]]
      val <- if (is.numeric(v)) format(round(v, 4), big.mark = ",") else as.character(v)
      paste0("<td>", .esc(val), "</td>")
    }, character(1))
    paste0("<tr>", paste(cells, collapse = ""), "</tr>")
  }, character(1))
  paste0('<div class="tbl"><table><thead><tr>', headers,
         '</tr></thead><tbody>', paste(rows_html, collapse = ""), '</tbody></table></div>')
}

# رسم أعمدة أفقية بالـ HTML
.html_bars <- function(labels, values, fmt = "%.4f", highlight = 1, note = NULL) {
  if (!length(values)) return("<p><em>No data available.</em></p>")
  rng <- max(abs(values), na.rm = TRUE); if (!is.finite(rng) || rng == 0) rng <- 1
  rows <- vapply(seq_along(values), function(i) {
    w <- max(1, round(100 * abs(values[i]) / rng, 1))
    sprintf('<div class="bar-row"><div class="bar-lbl">%s</div><div class="bar-track"><div class="bar-fill%s" style="width:%s%%"></div></div><div class="bar-val">%s</div></div>',
            .esc(labels[i]), if (i == highlight) " top" else "", w, .esc(sprintf(fmt, values[i])))
  }, character(1))
  paste0('<div class="bars">', paste(rows, collapse = ""), '</div>',
         if (!is.null(note)) paste0('<p class="note">', .esc(note), '</p>') else "")
}

# مصفوفة الالتباس كجدول ملوّن
.html_confusion <- function(result, model_name) {
  pt <- result$predictions$test[[model_name]]
  lv <- result$class_levels
  cm <- table(factor(pt$actual, levels = lv), factor(pt$predicted, levels = lv))
  mx <- max(cm); if (mx == 0) mx <- 1
  head_html <- paste0("<th>Actual \\ Predicted</th>", paste0("<th>", .esc(lv), "</th>", collapse = ""))
  body <- vapply(seq_along(lv), function(i) {
    cells <- vapply(seq_along(lv), function(j) {
      a <- round(0.08 + 0.82 * cm[i, j] / mx, 2)
      col <- if (cm[i, j] / mx > 0.55) "#fff" else "#1e1b4b"
      sprintf('<td style="background:rgba(79,70,229,%s);color:%s;font-weight:700;text-align:center">%d</td>', a, col, cm[i, j])
    }, character(1))
    paste0("<tr><th>", .esc(lv[i]), "</th>", paste(cells, collapse = ""), "</tr>")
  }, character(1))
  paste0('<div class="tbl"><table class="cm"><thead><tr>', head_html, '</tr></thead><tbody>',
         paste(body, collapse = ""), '</tbody></table></div>')
}

# Scatter (Actual vs Predicted) كـ SVG
.svg_scatter <- function(actual, predicted, w = 640, h = 380) {
  ok <- is.finite(actual) & is.finite(predicted)
  actual <- actual[ok]; predicted <- predicted[ok]
  if (!length(actual)) return("<p><em>No data available.</em></p>")
  if (length(actual) > 1500) { idx <- seq(1, length(actual), length.out = 1500); actual <- actual[idx]; predicted <- predicted[idx] }
  rng <- range(c(actual, predicted)); if (diff(rng) == 0) rng <- rng + c(-1, 1)
  pad <- 46
  sx <- function(v) pad + (v - rng[1]) / diff(rng) * (w - pad - 16)
  sy <- function(v) h - pad - (v - rng[1]) / diff(rng) * (h - pad - 16)
  pts <- paste(sprintf('<circle cx="%.1f" cy="%.1f" r="3.2" fill="#6D28D9" fill-opacity="0.55"/>', sx(actual), sy(predicted)), collapse = "")
  ticks <- pretty(rng, 5); ticks <- ticks[ticks >= rng[1] & ticks <= rng[2]]
  grid <- paste(sprintf('<line x1="%.1f" x2="%.1f" y1="16" y2="%.1f" stroke="#ede9fe"/><text x="%.1f" y="%.1f" font-size="10" fill="#5c5470" text-anchor="middle">%s</text><line x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f" stroke="#ede9fe"/><text x="%.1f" y="%.1f" font-size="10" fill="#5c5470" text-anchor="end">%s</text>',
                        sx(ticks), sx(ticks), h - pad, sx(ticks), h - pad + 16, format(ticks),
                        pad, w - 16, sy(ticks), sy(ticks), pad - 6, sy(ticks) + 3, format(ticks)), collapse = "")
  sprintf('<svg viewBox="0 0 %d %d" width="100%%" style="max-width:%dpx;display:block;margin:10px 0" role="img" aria-label="Actual vs predicted">%s<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="#F43F5E" stroke-dasharray="6 5" stroke-width="2"/>%s<text x="%d" y="%d" font-size="11" font-weight="700" fill="#161224" text-anchor="middle">Actual</text><text x="12" y="%d" font-size="11" font-weight="700" fill="#161224" transform="rotate(-90 12 %d)" text-anchor="middle">Predicted</text></svg>',
          w, h, w, grid, sx(rng[1]), sy(rng[1]), sx(rng[2]), sy(rng[2]), pts, (w + pad) %/% 2, h - 6, h %/% 2, h %/% 2)
}

# دالة توليد التقرير النهائي الشامل
generate_bb_report <- function(file_out, dataset_name, df, health, prep, result, focus_model) {
  ov <- data_overview(df)
  md <- missing_duplicates(df)
  comp <- compare_models(result)
  is_cls <- result$task == "classification"
  best_model <- if (!is.null(result$best_model_cv)) result$best_model_cv else comp$Model[1]
  chosen_model <- if (!is.null(focus_model) && length(focus_model) == 1 && nzchar(focus_model) &&
                      focus_model %in% names(result$models)) focus_model else best_model
  
  overfit <- tryCatch(detect_overfitting(result), error = function(e) NULL)
  if (!is.null(overfit) && !is_cls) names(overfit)[2] <- "Test_Train_RMSE_Ratio"
  overfit_msg <- if (!is.null(overfit) && any(overfit$Model == best_model)) overfit$Status[overfit$Model == best_model][1] else "Checked"
  
  bi <- match(best_model, comp$Model)
  best_metric_text <- if (is_cls) {
    sprintf("Best Model: <strong>%s</strong> (Test Accuracy = %.2f%%, F1 = %.3f)", .esc(best_model), comp$Test_Accuracy[bi] * 100, comp$Test_F1[bi])
  } else {
    sprintf("Best Model: <strong>%s</strong> (Test RMSE = %.4f, R2 = %.4f)", .esc(best_model), comp$Test_RMSE[bi], comp$Test_R2[bi])
  }
  
  imp <- tryCatch(get_feature_importance(result, chosen_model, dataset = "test", repeats = 5), error = function(e) NULL)
  top_feats <- if (!is.null(imp)) paste(utils::head(imp$Feature[!grepl("__OTHER__", imp$Feature)], 3), collapse = ", ") else "N/A"
  
  # 1) صحة البيانات
  health_html <- .safe_section({
    paste(vapply(health$findings, function(f) {
      sprintf('<div class="callout %s"><strong>%s</strong><br><span>%s</span><br><em>Advice: %s</em></div>',
              if (f$level == "warning") "warn" else "", .esc(f$title), .esc(f$explanation), .esc(f$advice))
    }, character(1)), collapse = "")
  }, "health findings")
  
  # 3) مقارنة الموديلات
  metric <- if (is_cls) "Test_Accuracy" else "Test_RMSE"
  comp_chart <- .safe_section(
    .html_bars(comp$Model, comp[[metric]], fmt = if (is_cls) "%.4f" else "%.4f",
               highlight = bi, note = paste(metric, if (is_cls) "(higher is better)" else "(lower is better)")),
    "model comparison chart")
  
  # 4) أهم المتغيرات
  imp_chart <- .safe_section({
    if (is.null(imp)) "<p><em>Feature importance unavailable.</em></p>" else {
      top <- utils::head(imp[!grepl("__OTHER__", imp$Feature), , drop = FALSE], 12)
      .html_bars(top$Feature, top$Importance, fmt = "%.4f", note = "Permutation importance on the test set")
    }
  }, "feature importance chart")
  
  # 5) تحليل الأخطاء
  err_html <- .safe_section({
    if (is_cls) {
      paste0("<h3>Confusion Matrix (", .esc(chosen_model), ", test set)</h3>", .html_confusion(result, chosen_model),
             "<h3>Per-Class Metrics</h3>", .df_to_html_table(get_per_class_metrics(result, chosen_model, "test")))
    } else {
      pt <- result$predictions$test[[chosen_model]]
      paste0("<h3>Actual vs Predicted (", .esc(chosen_model), ", test set)</h3>", .svg_scatter(pt$actual, pt$predicted))
    }
  }, "error analysis")
  
  s <- prep$summary
  prep_html <- paste0(
    '<div class="callout">Target: <strong>', .esc(result$target), '</strong> | Task: <strong>', toupper(result$task), '</strong><br>',
    'Train Rows: <strong>', s$train_rows, '</strong> | Test Rows: <strong>', s$test_rows,
    '</strong> | Final Features: <strong>', s$final_predictor_count, '</strong> | Scaling: <strong>', .esc(s$scaling), '</strong></div>',
    '<ul><li>Removed ', s$duplicates_removed, ' duplicate row(s)</li>',
    '<li>Removed ', s$rows_without_target_removed, ' row(s) with missing target</li>',
    '<li>Encoded ', length(s$encoded_columns), ' text column(s)',
    if (length(s$encoded_columns)) paste0(': ', .esc(paste(s$encoded_columns, collapse = ", "))) else "", '</li>',
    '<li>Missing values remaining: ', s$missing_values_remaining, '</li></ul>')
  
  html <- paste0(
    '<!DOCTYPE html><html lang="en"><head><meta charset="UTF-8"><meta name="viewport" content="width=device-width, initial-scale=1">',
    '<title>DATAVIA Report</title><style>',
    'body{font-family:-apple-system,BlinkMacSystemFont,"Segoe UI",Roboto,sans-serif;background:#f7f6fa;color:#161224;margin:0;padding:32px 16px;line-height:1.6;}',
    '.container{max-width:960px;margin:0 auto;background:#fff;border-radius:18px;padding:36px 42px;box-shadow:0 12px 32px rgba(109,40,217,0.12);}',
    '.header{border-bottom:3px solid #6D28D9;padding-bottom:18px;margin-bottom:28px;display:flex;justify-content:space-between;align-items:center;gap:16px;flex-wrap:wrap;}',
    '.brand{font-size:26px;font-weight:800;letter-spacing:0.06em;}.brand span{color:#6D28D9;}',
    'h2{color:#161224;border-left:4px solid #6D28D9;padding-left:12px;margin-top:34px;}h3{font-size:15px;margin:18px 0 6px;}',
    '.grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(150px,1fr));gap:14px;margin:18px 0;}',
    '.kpi{background:#f1eef9;border-radius:12px;padding:14px 16px;border:1px solid #ddd6fe;}',
    '.kpi .lbl{font-size:11px;text-transform:uppercase;color:#5c5470;font-weight:700;}',
    '.kpi .val{font-size:22px;font-weight:800;margin-top:4px;color:#4c1d95;}',
    '.callout{background:#f5f3ff;border:1px solid #ddd6fe;border-left:5px solid #6D28D9;padding:12px 16px;border-radius:10px;margin:10px 0;}',
    '.callout.warn{border-left-color:#F43F5E;background:#fff5f7;}',
    '.tbl{overflow-x:auto;}table{width:100%;border-collapse:collapse;margin:14px 0;font-size:13px;font-variant-numeric:tabular-nums;}',
    'th,td{padding:8px 12px;border-bottom:1px solid #ede9fe;text-align:left;white-space:nowrap;}',
    'th{background:#f1eef9;font-weight:700;text-transform:uppercase;font-size:11px;color:#4c1d95;}',
    'table.cm td,table.cm th{border:1px solid #fff;}',
    '.bars{margin:14px 0;}.bar-row{display:grid;grid-template-columns:minmax(90px,200px) 1fr 80px;gap:10px;align-items:center;margin:6px 0;font-size:13px;}',
    '.bar-lbl{overflow:hidden;text-overflow:ellipsis;white-space:nowrap;font-weight:600;}',
    '.bar-track{background:#f1eef9;border-radius:6px;height:16px;overflow:hidden;}',
    '.bar-fill{height:100%;background:#A78BFA;border-radius:6px;}.bar-fill.top{background:#6D28D9;}',
    '.bar-val{font-variant-numeric:tabular-nums;text-align:right;color:#4c1d95;font-weight:700;}',
    '.note{font-size:12px;color:#5c5470;margin:2px 0 0;}',
    '@media (max-width:600px){.container{padding:22px 18px;}.bar-row{grid-template-columns:90px 1fr 64px;}}',
    '@media print{body{background:#fff;padding:0}.container{box-shadow:none}}',
    '</style></head><body><div class="container">',
    '<div class="header"><div><div class="brand">DATA<span>VIA</span></div>',
    '<div style="color:#5c5470;font-size:13px;">Interactive ML &amp; Explainable AI Report</div></div>',
    '<div style="font-size:12px;color:#5c5470;">Dataset: <strong>', .esc(dataset_name),
    '</strong><br>Generated: ', format(Sys.time(), "%Y-%m-%d %H:%M"), '</div></div>',
    
    '<h2>1. Dataset Overview &amp; Data Health</h2><div class="grid">',
    '<div class="kpi"><div class="lbl">Rows</div><div class="val">', format(ov$rows, big.mark = ","), '</div></div>',
    '<div class="kpi"><div class="lbl">Columns</div><div class="val">', ov$columns, '</div></div>',
    '<div class="kpi"><div class="lbl">Missing Cells</div><div class="val">', format(md$total_missing, big.mark = ","), '</div></div>',
    '<div class="kpi"><div class="lbl">Duplicates</div><div class="val">', md$duplicate_count, '</div></div>',
    '<div class="kpi"><div class="lbl">Health Score</div><div class="val">', health$score, '/100</div></div></div>',
    health_html,
    
    '<h2>2. Preprocessing Summary</h2>', prep_html,
    
    '<h2>3. Model Performance Comparison</h2>',
    '<div class="callout">', best_metric_text, '<br>Selected by cross-validation.</div>',
    comp_chart, .safe_section(.df_to_html_table(comp[, setdiff(names(comp), "Parameters"), drop = FALSE]), "comparison table"),
    
    '<h2>4. Top Influencing Features (', .esc(chosen_model), ')</h2>',
    '<p>Top predictors: <strong>', .esc(top_feats), '</strong>.</p>', imp_chart,
    
    '<h2>5. Error Analysis &amp; Overfitting Check</h2>',
    '<p>Overfitting status of ', .esc(best_model), ': <strong>', .esc(overfit_msg), '</strong>.</p>',
    .safe_section(.df_to_html_table(overfit), "overfitting table"), err_html,
    
    '<h2>6. Final Recommendations</h2><ul>',
    '<li>Recommended model: <strong>', .esc(best_model), '</strong>.</li>',
    '<li>Key predictors to monitor: <strong>', .esc(top_feats), '</strong>.</li>',
    '<li>Overfitting status: <strong>', .esc(overfit_msg), '</strong>.</li>',
    '<li>Download the <strong>Export Kit</strong> from the Reports page to get the cleaned data, settings, and ready-to-run R code.</li>',
    '</ul></div></body></html>'
  )
  
  writeLines(enc2utf8(html), file_out, useBytes = TRUE)
  invisible(file_out)
}
