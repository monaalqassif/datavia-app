`%||%` <- function(a, b) if (is.null(a)) b else a

options(shiny.maxRequestSize = 50 * 1024^2)
#يعرف مكان الملف الاساسي ال التطبيق شغال منه

  bb_app_dir <- local({
  n <- sys.nframe()
  for (i in seq_len(n)) {
    f <- sys.frame(i)$ofile
    if (!is.null(f) && nzchar(f)) return(dirname(normalizePath(f)))
  }
  getwd()
})
# التاكد من وجود المكتبات المطلوبه

bb_require <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1))]
  if (length(missing) > 0) {
    stop(paste0("Missing packages: ", paste(missing, collapse = ", "), " — install with install.packages(c(", paste(sQuote(missing), collapse = ", "), "))"))
  }
  invisible(TRUE)
}
# تجمع المكتبات في قاىمه واحده  مثل شايني لعمل تطبيق تفاعلي وربط الواجهة بالخلفيه و بوت سترات لتصميم الواجهة و جداول ورسوم تفاعليه 

bb_require(c("shiny", "bslib", "DT", "plotly", "ggplot2", "DALEX", "htmltools", "readr", "readxl"))
# بيحمل المكتبات

library(shiny)
library(bslib)
library(DT)
library(plotly)
library(ggplot2)
library(htmltools)
library(readr)
library(readxl)



# داله تحمل ملفات ار الاخرى 

bb_source <- function(...) {
  target <- parent.frame()
  for (rel in c(...)) source(file.path(bb_app_dir, rel), local = target)
}


# التطبيق بيحمل الملفات 
bb_source( "functions/analysis.R", "functions/preprocessing.R", "functions/training.R", "functions/explainability.R",
  "modules/error_analysis.R", "modules/reports.R", "modules/export_kit.R"
)





# الالوان الرئيسيه  و الوضع الافتراضي 
bb_palette <- function(theme_mode = "dark") {
  is_dark <- identical(theme_mode, "dark")
  list( text = if (is_dark) "#F8F7FC" else "#161224", grid = if (is_dark) "rgba(167,139,250,0.14)" else "rgba(124,58,237,0.12)",
    bg = if (is_dark) "#191624" else "#F5F3FF", accent = if (is_dark) "#A78BFA" else "#6D28D9",
    ramp = c("#DDD6FE", "#A78BFA", "#6D28D9"), heat = list(c(0, "#F43F5E"), c(0.5, "#F5F3FF"), c(1, "#6D28D9")),
    confusion = list(c(0, "#EDE9FE"), c(0.5, "#A78BFA"), c(1, "#6D28D9")), residual = list(c(0, "#A78BFA"), c(1, "#F43F5E")),
    curves = c("#8B5CF6", "#EC4899", "#38BDF8", "#F59E0B", "#10B981"), dash = "#94a3b8", danger = "#F43F5E", label_bg = "rgba(255,255,255,0.8)", label_text = "#161224"
  )
}


       # تدرج الالوان 
bb_ramp <- function(n, theme_mode = "dark") { grDevices::colorRampPalette(bb_palette(theme_mode)$ramp)(max(1, n)) }
bb_split_colors <- function(theme_mode = "dark") { bb_palette(theme_mode)$ramp }



       # تنسيق رسوم البيانيه بلوتلي
plotly_bb_layout <- function(p, theme_mode = "dark", title_txt = NULL, l_margin = 40) {
  pal <- bb_palette(theme_mode)
  p |>
    plotly::layout( paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", font = list(color = pal$text, family = "Inter", size = 11.5),
      xaxis = list(gridcolor = pal$grid, zerolinecolor = pal$grid, automargin = TRUE, title = list(font = list(family = "Inter", size = 12, color = pal$text))),
      yaxis = list(gridcolor = pal$grid, zerolinecolor = pal$grid, automargin = TRUE,
                   title = list(font = list(family = "Inter", size = 12, color = pal$text))), margin = list(l = l_margin, r = 20, t = 60, b = 40),
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.18, yanchor = "bottom", font = list(family = "Inter", size = 11, color = pal$text))
    ) |>
    plotly::config(displaylogo = FALSE, responsive = TRUE)
}



       # تحديد نوع الخط 
bb_plot_family <- function() {
  fams <- tryCatch(names(grDevices::pdfFonts()$family), error = function(e) character())
  if ("Inter" %in% fams) "Inter" else ""
}


 # تنسيق رسوم ggplot2                  
bb_plot_theme <- function(theme_mode = "dark") {
  #تجيب الالوان و الخط المتاح 
  pal <- bb_palette(theme_mode)
  fam <- bb_plot_family()
  base <- if (nzchar(fam)) {
    ggplot2::element_text(family = fam, color = pal$text)
  } else { ggplot2::element_text(color = pal$text) }


  
  # يوحد شكل رسوم التطبيق 
  ggplot2::theme( plot.background = ggplot2::element_rect(fill = pal$bg, color = NA),
    panel.background = ggplot2::element_rect(fill = pal$bg, color = NA), panel.grid = ggplot2::element_line(color = pal$grid, linewidth = 0.4),
    axis.text = base, axis.text.x = base, axis.text.y = base, axis.title = ggplot2::element_text(colour = pal$text, size = 11.5, face = "bold"),
    plot.title = ggplot2::element_text(colour = pal$text, size = 14, face = "bold", hjust = 0),
    plot.subtitle = ggplot2::element_text(colour = pal$text, size = 10.5), legend.position = "top",
    legend.text = base, legend.title = ggplot2::element_text(colour = pal$text, size = 10.5, face = "bold"),
    strip.text = ggplot2::element_text(colour = pal$text, size = 10.5, face = "bold"), plot.margin = ggplot2::margin(10, 12, 8, 8)
  )
}




 #تحديد نوع مهمه الماشيين وترتيب النماذج     
                   # بتحدد هل المهمه كلاسيفيكيشن او لا 
bb_task <- function(task) {
  cls <- identical(task, "classification")
  list( name = if (cls) "classification" else "regression", is_class = cls,

       # المقياس المستخدم لترتيب النماذج 
       # لو مقياس غير متاح او فيه قيم ناقصه يستخدم مقياس الاختبار البديل 
    rank = if (cls) "CV_Accuracy" else "CV_RMSE", rank_fallback = if (cls) "Test_Accuracy" else "Test_RMSE", headline = if (cls) "Test_Accuracy" else "Test_RMSE",
    splits = if (cls) c("Train_Accuracy", "CV_Accuracy", "Test_Accuracy") else c("Train_RMSE", "CV_RMSE", "Test_RMSE"),
    split_labels = if (cls) c("Train Acc", "CV Acc", "Test Acc") else c("Train RMSE", "CV RMSE", "Test RMSE"), axis = if (cls) "Accuracy" else "RMSE",
    headline_label = if (cls) "Test accuracy:" else "Test RMSE (lower is better):", overfit_ratio_label = "Test_Train_RMSE_Ratio",
    format_headline = function(v) if (cls) sprintf("%.1f%%", v * 100) else sprintf("%.3f", v),
    banner = function(v) if (cls) sprintf("Acc: %.1f%%", v * 100) else sprintf("RMSE: %.3f", v), row_banner = function(model, row, actual, predicted) {
      if (cls) {
        sprintf("Model: <strong>%s</strong> | Row #%d | Actual: <strong>%s</strong> | Predicted: <strong>%s</strong>", model, row, actual, predicted)
      } else {
        sprintf("Model: <strong>%s</strong> | Row #%d | Actual: <strong>%.2f</strong> | Predicted: <strong>%.2f</strong>", model, row, actual, predicted)
      }
    }, prediction_banner = function(model, predicted) {
      if (cls) sprintf("Model: <strong>%s</strong> | Predicted: <strong>%s</strong>", model, as.character(predicted))
      else sprintf("Model: <strong>%s</strong> | Predicted: <strong>%.3f</strong>", model, predicted)
    }
  )
}


      # تحديد مواصفات المهمه من النتائج 
bb_resolve_task <- function(result) bb_task(result$task)
#  ترتب النتائج 
bb_rank <- function(summary, task) {
  spec <- bb_task(task)
  metric <- spec$rank
  # لو مقياس معين قيمه ناقصه تستخدم مقياس بديل 
  if (!metric %in% names(summary)) stop("Required evaluation metric not found: ", metric)
  if (all(is.na(summary[[metric]]))) metric <- spec$rank_fallback
  ordered <- summary[order(summary[[metric]], decreasing = spec$is_class), , drop = FALSE]
  rownames(ordered) <- NULL
  ordered
}



      # اختيار افضل موديل و بيتحدد بكروس فاليديشن اولا مش مجرد اختيار اعلي سكور 
bb_best_model <- function(result) bb_rank(result$summary, result$task)$Model[1]



      # رسم مقارنه ترين و تيست و سي في 
bb_split_traces <- function(result, theme_mode = "dark") {
  spec <- bb_resolve_task(result)
  comp <- bb_rank(result$summary, result$task)
  cols <- bb_split_colors(theme_mode)
  p <- plotly::plot_ly(comp, x = ~Model, y = as.formula(paste0("~", spec$splits[1])), type = "bar", name = spec$split_labels[1], marker = list(color = cols[1]))
  for (i in 2:3) { p <- p |> plotly::add_trace(y = as.formula(paste0("~", spec$splits[i])), name = spec$split_labels[i], marker = list(color = cols[i])) }
  plotly_bb_layout(p, theme_mode) |> plotly::layout(barmode = "group", yaxis = list(title = spec$axis))
}


      #اداره حاله التطبيق و البيانات و حفظ الداتا في حاله تنقل المستخدم بين الصفحات  اولا  حاله التطبيق و عمل متغيرات تفاعليه في شايني
bb_state <- function() {
  reactiveValues( raw_df = NULL, dataset_name = NULL, health = NULL, prep = NULL, result = NULL,
    active_page = "welcome", local_xai = NULL, local_pred_summary = NULL, prep_settings = NULL,


                 # عمل جدول فارغ لحفظ نتائج التدريب
    history = data.frame(Run = integer(), Dataset = character(), Target = character(),
                         Task = character(), Best_Model = character(), Score = character(), Time = character(), stringsAsFactors = FALSE)
  )
}



      # معرفه المراحل المكتمله 
bb_state_ready <- function(st) list(data = !is.null(st$raw_df), prep = !is.null(st$prep), result = !is.null(st$result))


      # مسح التفسير المحلي في حاله تغيير المستخدم للموديل 
bb_state_drop_local <- function(st) {
  st$local_xai <- NULL
  st$local_pred_summary <- NULL
}


       # مسح النتائج التابعه للبيانات القديمه 
bb_state_drop_downstream <- function(st) {
  st$prep <- NULL
  st$prep_settings <- NULL
  st$result <- NULL
  bb_state_drop_local(st)
}


       # تحميل داتا سيت جديده
bb_state_load <- function(st, session, df, name) {
  st$raw_df <- df
  st$dataset_name <- name
  st$health <- compute_data_health(df)
  bb_state_drop_downstream(st)
  cols <- names(df)
  nums <- cols[vapply(df, is.numeric, logical(1))]
  updateSelectInput(session, "eda_col", choices = cols, selected = if (length(nums) > 0) nums[1] else cols[1])
  updateSelectInput(session, "prep_target", choices = cols, selected = cols[length(cols)])
}


  # حفظ نتائج البروسيسينج  بتحفظ المعالجه و الاعدادات و تمسح نتائج التدريب و التفسير القديمه لانها مبنيه علي نسخ بيانات سابقه و تحدد الموديلات المناسبه للداتا
bb_state_set_prep <- function(st, session, prep, settings) {
  st$prep <- prep
  st$prep_settings <- settings
  st$result <- NULL
  bb_state_drop_local(st)
  updateSelectInput(session, "train_task", selected = "auto")
  updateCheckboxGroupInput(session, "train_models_chk", choices = bb_default_models(prep), selected = bb_default_models(prep))
}



                    # حفظ نتائج التدريب  بتجيب  الموديلات المتدربه و احفضل موديل و بتحدث اختيار الموديل في ايرور و انالايزيز و تختار افضل موديل تلقائيا
bb_state_set_result <- function(st, session, result) {
  st$result <- result
  bb_state_drop_local(st)
  names_m <- names(result$models)
  best <- bb_best_model(result)
  updateRadioButtons(session, "xai_model", choices = names_m, selected = best, inline = TRUE)
  updateRadioButtons(session, "err_model", choices = names_m, selected = best, inline = TRUE)
  updateNumericInput(session, "xai_row_id", max = nrow(result$data$x_test), value = 1)
}


                    # داله تضيف تجربه جديده للهيستوري
bb_state_log_run <- function(st, result) {
  spec <- bb_resolve_task(result)
  best <- bb_best_model(result)
  top <- bb_rank(result$summary, result$task)
  st$history <- rbind( st$history, data.frame(Run = nrow(st$history) + 1L, Dataset = st$dataset_name %||% "Data",
               Target = result$target, Task = result$task, Best_Model = best,
               Score = spec$banner(top[[spec$headline]][1]), Time = format(Sys.time(), "%H:%M:%S"), stringsAsFactors = FALSE)
  )
  best
}


                    # حفظ التنبؤ و التفسير 
bb_state_set_prediction <- function(st, summary_html) { st$local_pred_summary <- summary_html }
bb_state_set_local <- function(st, explanation) { st$local_xai <- explanation }


                    # تحديد موديلات افتراضيه  و لو مش متحدد بتحاول تستنجه نمن عمود تارجت 
bb_default_models <- function(prep, task = NULL) {
  tk <- if (is.null(task)) suggest_task_type(prep$y_train)$task else task
  models <- available_models(tk)$Model
  if (nrow(prep$x_train) > 5000) setdiff(models, "KNN") else models
}

                    # المكتبات الاضافيه للموديلات مثل مكتبات للرسوم و الخوارزميات 
bb_ml_packages <- c("nnet", "rpart", "ranger", "e1071", "pROC", "zip")

bb_missing_packages <- function(pkgs = bb_ml_packages) { pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)] }


                    # تحديد الوضع اللوني 
bb_theme_mode <- function(input) {
  if (is.null(input$app_theme) || !nzchar(input$app_theme)) "light" else input$app_theme
}


                    # حسابات تحليل الاخطاء و جوده البيانات  تكوين Confusion Matrix بتستقبل نتيجه التدريب و اسم الموديل و مجموعه بيانات افتراضيه  بتعمل مقارنه بين صفوف الفئات الحقيقيه و الاعمده المتوقعه
bb_confusion <- function(result, model_name, dataset = "test") {
  pred_tbl <- result$predictions[[dataset]][[model_name]]
  lv <- result$class_levels
  table(Actual = factor(pred_tbl$actual, levels = lv), Predicted = factor(pred_tbl$predicted, levels = lv))
}


                    #  حساب المقاييس داله تحسب ال  اف ١ و بعض المقاييس الاخرى
get_per_class_metrics <- function(result, model_name, dataset = "test") {
  cm <- bb_confusion(result, model_name, dataset)
  tp <- diag(cm)
  actual_n <- rowSums(cm)
  pred_n <- colSums(cm)
  prec <- ifelse(pred_n > 0, tp / pred_n, 0)
  rec <- ifelse(actual_n > 0, tp / actual_n, 0)
  f1 <- ifelse(prec + rec > 0, 2 * prec * rec / (prec + rec), 0)
  data.frame(Class = rownames(cm), Support = as.integer(actual_n), Precision = round(prec, 4), Recall = round(rec, 4), F1_Score = round(f1, 4), stringsAsFactors = FALSE)
}


                    # استخراج الاخطاء
get_worst_errors <- function(result, model_name, dataset = "test", n = 15) {
  pred_tbl <- result$predictions[[dataset]][[model_name]]
  x_df <- result$data[[paste0("x_", dataset)]]
  if (result$task == "classification") {
    wrong <- which(as.character(pred_tbl$actual) != as.character(pred_tbl$predicted))
    if (length(wrong) == 0) return(data.frame())
    pcols <- grep("^prob_", names(pred_tbl), value = TRUE)
    conf <- apply(as.matrix(pred_tbl[wrong, pcols, drop = FALSE]), 1, max)
    out <- cbind(Row = wrong, Actual = as.character(pred_tbl$actual[wrong]), Predicted = as.character(pred_tbl$predicted[wrong]), Confidence = round(conf, 4),
                 x_df[wrong, utils::head(names(x_df), 4), drop = FALSE])
    utils::head(out[order(-out$Confidence), , drop = FALSE], n)
  } else {
    ord <- utils::head(order(-abs(pred_tbl$residual)), n)
    cbind(Row = ord, Actual = round(pred_tbl$actual[ord], 3), Predicted = round(pred_tbl$predicted[ord], 3),
          Abs_Error = round(abs(pred_tbl$residual[ord]), 3), x_df[ord, utils::head(names(x_df), 4), drop = FALSE])
  }
}

                    # حساب جوده البيانات  عدد الصفوف و الاعمده و القيم المكرره و الناقصه 
compute_data_health <- function(df) {
  ov <- data_overview(df)
  md <- missing_duplicates(df)
  total_cells <- ov$rows * ov$columns
  missing_pct <- if (total_cells > 0) (md$total_missing / total_cells) * 100 else 0
  dup_pct <- md$duplicate_percentage


  #  بتحدد الاعمده اللي مش فيها قيم ناقصه 
  const_cols <- names(df)[vapply(df, function(col) length(unique(col[!is.na(col)])) <= 1, logical(1))]
                                 
    # بتحدد الاعمده اللي فيها عدد كبير من قيم مختلفه 
  high_card_cols <- names(df)[vapply(df, function(col) {
    !is.numeric(col) && length(unique(col[!is.na(col)])) > max(30, 0.5 * nrow(df))
  }, logical(1))]


                                 # تحدد الاعمده اللي فيها نسبه ملحوظه من قيم متطرفه 
  outlier_cols <- names(df)[vapply(df, function(col) {
    if (!is.numeric(col)) return(FALSE)
    x <- col[is.finite(col)]
    if (length(x) < 8) return(FALSE)
    q <- stats::quantile(x, c(0.25, 0.75), na.rm = TRUE)
    iqr <- q[2] - q[1]
    if (iqr <= 0) return(FALSE)
    mean(x < (q[1] - 1.5 * iqr) | x > (q[2] + 1.5 * iqr)) > 0.05
  }, logical(1))]


                                 # حساب هيلز سكور  بيحسب جوده الداتا من ١٠٠
  score <- max(0, round(100 - min(35, missing_pct * 1.5) - min(20, dup_pct * 1.2) - min(20, length(const_cols) * 8) - min(25, length(high_card_cols) * 10)))


                                 # تكوين رسائل تحذير و نصائح  بيحدد الاعمده اللي فيها قيم مفقوده  و يضيف عنصر جديد للقائمه  لو مفيش مشكله يضيف ان البيانات ممتازه 
  findings <- list()
  if (md$total_missing > 0) {
    miss_cols <- md$missing[md$missing$Missing_Count > 0, , drop = FALSE]
    findings[[length(findings) + 1]] <- list( level = "warning",
      title = sprintf("Missing Values: %s cells (%.2f%%)", format(md$total_missing, big.mark = ","), missing_pct),
      explanation = paste("Affected columns:", paste(utils::head(miss_cols$Column, 4), collapse = ", ")),
      advice = "Use Median imputation (if skewed) or Mean in Preprocessing."
    )
  }
  if (md$duplicate_count > 0) {
    findings[[length(findings) + 1]] <- list( level = "warning", title = sprintf("Duplicate Rows: %d rows (%.2f%%)", md$duplicate_count, dup_pct),
      explanation = "Repeated rows can bias model accuracy.", advice = "Keep 'Remove duplicates' checked in Preprocessing."
    )
  }
  if (length(outlier_cols) > 0) {
    findings[[length(findings) + 1]] <- list( level = "info", title = sprintf("Outliers Detected in %d numeric columns", length(outlier_cols)),
      explanation = paste("Columns with >5% extreme values:", paste(utils::head(outlier_cols, 4), collapse = ", ")),
      advice = "Check these values. Median imputation and tree-based models are less sensitive to outliers."
    )
  }
  if (length(const_cols) > 0) {
    findings[[length(findings) + 1]] <- list( level = "info", title = sprintf("Constant Columns: %d", length(const_cols)),
      explanation = paste("Single-value columns:", paste(const_cols, collapse = ", ")), advice = "Exclude them in Preprocessing; they carry no signal."
    )
  }
  if (length(high_card_cols) > 0) {
    findings[[length(findings) + 1]] <- list( level = "warning", title = sprintf("Text / Date ID Columns: %d", length(high_card_cols)),
      explanation = paste("High unique values:", paste(utils::head(high_card_cols, 3), collapse = ", ")),
      advice = "Auto-selected in Preprocessing; consider dropping identifiers."
    )
    # يرجع كل نتائج الفحص في قائمه واحده
  }
  if (length(findings) == 0) {
    findings[[1]] <- list( level = "good", title = "Dataset Health: Excellent (100%)",
      explanation = "No missing cells, duplicates, constant columns, or heavy outliers found.", advice = "Proceed straight to Preprocessing and select your Target."
    )
  }

  list(score = score, missing_pct = round(missing_pct, 2), duplicate_count = md$duplicate_count,
       const_cols = const_cols, high_card_cols = high_card_cols, outlier_cols = outlier_cols, findings = findings)
}





                                 # زر التنقل بين الصفحات  الايدي اسم الصفحه ليبل اسم الظاهر للمستخدم و اكتق هل نشط حاليا ام لا 
bb_nav_item <- function(id, label, active = FALSE) {
  # ال اتش تي ام ال بيعمل زر و نسقته في سي اس اس 
  tags$button( type = "button", class = paste("bb-nav-btn", if (active) "active" else ""), `data-page` = id,
    onclick = sprintf("Shiny.setInputValue('nav_page', '%s', {priority: 'event'})", id), span(label)
  )
}



              # عمل الروبوت  بنعمل واجهة الروبوت و حاويه اتش تي ام ال الخاصه بيه و عمل الخواص الخاصه بيه اضافه متغيرات ليها 
bb_robot <- function() {
  div( class = "bb-bot", div( id = "bb-robot", class = "bb-bot-rig", `data-face` = "happy", div( class = "bb-jumper", div( class = "bb-rig", div(class = "bb-halo"),
          div(class = "bb-zzz", `aria-hidden` = "true", div("z"), div("z"), div("z")), div(class = "bb-antenna"), div(
            class = "bb-headbob", div( class = "bb-head", div( class = "bb-screen", div(class = "bb-eyes",
                    div(class = "bb-eye", div(class = "bb-pupil")), div(class = "bb-eye", div(class = "bb-pupil"))), div(class = "bb-mouth")
              )
            ), div(class = "bb-neck")
          ), div(class = "bb-torso", div(class = "bb-arm l"), div(class = "bb-chest"), div(class = "bb-arm r"))
        )
      ), div(class = "bb-ground")
    )
  )
}

              # انشاء كارت موحد قابل لاعاده الاستخدام 
bb_card <- function(title, brief, ..., extra_class = "") {
  div( class = paste("bb-card", extra_class), div(class = "bb-card-head", h4(class = "bb-card-title", title),
        div(class = "bb-card-brief", brief)), div(class = "bb-card-body", ...)
  )
}

              # انشاء جدول تفاعلي موحد  داله بتستقبل الداتا فريم و بتحدد الاعمده الرقميه 
bb_dt <- function(df, page_len = 7, dom_str = "ftip") {
  num_cols <- vapply(df, is.numeric, logical(1))
  if (any(num_cols)) df[num_cols] <- lapply(df[num_cols], round, 3)
  #بيحول الجدول لجدول تفاعلي بيخفي ارقام الصفوف و بيقلل المسافات جوا الجدول
  DT::datatable( df, rownames = FALSE, class = "compact stripe hover", options = list( pageLength = page_len,
      dom = dom_str, autoWidth = FALSE, columnDefs = list(list(className = "dt-left", targets = "_all"))
    )
  )
}

              # داله لانشاء بطاقه تعرض رقما او مؤشر مهم 
kpi <- function(label, value, hint = NULL) {
  div(class = "bb-kpi-card", div(class = "bb-kpi-label", label), div(class = "bb-kpi-value", value), div(class = "bb-kpi-hint", hint %||% HTML("&nbsp;")))
}
kpi_row <- function(...) div(class = "bb-kpi-grid", ...)

              
# رسائل الحمايه و البتنبيهات  زي حمل داتا الاول 
bb_guard <- function(msg) div(class = "bb-card", style = "text-align:center;padding:30px;", h4(msg))

bb_insight <- function(txt, level = NULL) { div(class = paste("bb-insight-box", level %||% ""), txt) }
bb_empty <- function(txt, pad = 18) { p(style = paste0("color:var(--bb-text-muted);padding:", pad, "px 0;"), txt) }

              # كروت جوده الداتا 
bb_health_cards <- function(health) {
  lapply(health$findings, function(f) {
    # بتعمل كار ت و تضيف له نوع التنبيه حسب مستوي المشكله  و يعرض نصيحه مقترحه 
    div(class = paste("bb-insight-box", if (!is.null(f$level) && f$level %in% c("warning", "info")) f$level else ""),
        div(style = "font-weight:700;font-size:13.5px;", f$title), div(style = "font-size:12.5px;color:var(--bb-text-muted);margin-top:2px;", f$explanation),
        div(style = "font-size:12px;color:var(--bb-accent);margin-top:4px;font-weight:600;", paste("Advice:", f$advice)))
  })
}
# صفحات التطبيق و عناوينها 
bb_pages <- c("welcome", "upload", "dashboard", "analysis", "prep", "training", "explain", "errors", "reports")

bb_page_titles <- list( welcome = "Welcome", upload = "Upload Data", dashboard = "Dashboard",
  analysis = "Data Analysis", prep = "Preprocessing", training = "Train & Compare", explain = "Explain AI", errors = "Error Analysis", reports = "Reports"
)


         
# بناء الصفحات اولا 
bb_page_welcome <- function() {
  div( class = "bb-landing", div( class = "bb-landing-hero", div( class = "bb-landing-copy", tags$h1(
          class = "bb-hero-display", "Clean it, train it, explain it", tags$br(), span(class = "bb-hl-shine", "Understand your model")
        ), p(class = "bb-landing-about", "Upload a dataset, compare machine learning models, and see why each prediction was made."),
        tags$ol(class = "bb-flow", tags$li("Upload"), tags$li("Analyze"), tags$li("Train"), tags$li("Explain")), div(class = "bb-hero-actions",
            actionButton("start_journey_btn", "Get Started", class = "btn-bb-primary bb-start-btn"))
      ), bb_robot()
    )
  )
}

bb_page_upload <- function() {
  tagList( p(class = "bb-stage-desc", "Upload CSV/Excel (up to 50 MB) or load a demo dataset."),
    fluidRow(class = "bb-equal-row", column(5, bb_card("Upload Dataset", "Choose a file or try a quick demo.",
                            fileInput("dataset_file", "Choose CSV or Excel", accept = c(".csv", ".xlsx", ".xls")),
                            div(style = "display:flex;gap:10px;flex-wrap:wrap;margin-top:8px;",
                                actionButton("demo_titanic", "Titanic", class = "btn-bb-secondary btn-sm"),
                                actionButton("demo_iris", "Iris", class = "btn-bb-secondary btn-sm"),
                                actionButton("demo_air", "Airquality", class = "btn-bb-secondary btn-sm")))), column(7,
                    bb_card("Dataset Summary", "Snapshot of rows, missing cells, and duplicates.", uiOutput("upload_overview_kpis")))
    ), fluidRow(class = "bb-equal-row", column(4, bb_card("Column Types", "Detected numeric and text types.",
                               div(class = "bb-dt-scroll", DT::DTOutput("upload_dtypes_tbl")))),
             column(8, bb_card("Data Preview", "First 50 rows (rounded for clean alignment).", div(class = "bb-dt-scroll", DT::DTOutput("upload_preview_tbl"))))
    )
  )
}

bb_page_dashboard <- function() {
  tagList( p(class = "bb-stage-desc", "Live summary of your dataset health and model performance."), uiOutput("dashboard_kpis"), fluidRow(class = "bb-equal-row",
             column(6, bb_card("Live Model Snapshot", "Test scores. The winner is picked by cross-validation.", uiOutput("dashboard_chart_or_guide"))),
             column(6, bb_card("Data Health & Advice", "Missing values, duplicates, and suggested fixes.", uiOutput("dashboard_health_summary")))
    )
  )
}

bb_page_analysis <- function() {
  tagList( p(class = "bb-stage-desc", "Distributions, correlations, missing diagnostics, and statistics."),
    uiOutput("analysis_guard"), conditionalPanel("output.has_data", fluidRow(class = "bb-equal-row",
                              column(6, bb_card("Feature Distribution", "Shows how values of a column are spread.",
                                                fluidRow(column(7, selectInput("eda_col", "Feature:", choices = NULL)),
                                                         column(5, sliderInput("eda_bins", "Bins:", min = 5, max = 50, value = 25))),
                                                plotly::plotlyOutput("eda_var_plot", height = "340px"))),
                              column(6, bb_card("Correlation Heatmap", "Relationships between numeric features (-1 to +1).",
                                                plotly::plotlyOutput("eda_corr_plot", height = "415px")))
                     ), fluidRow(class = "bb-equal-row", column(6, bb_card("Missing Values & Duplicates", "Exact empty cells and duplicates per column.",
                                                uiOutput("analysis_dup_badge"), div(class = "bb-dt-scroll", DT::DTOutput("analysis_missing_tbl")))),
                              column(6, bb_card("Diagnostics & Advice", "Smart recommendations based on your dataset.", uiOutput("analysis_advice_ui")))
                     ), fluidRow( column(12, bb_card("Statistical Summary", "Mean, Median, SD, Min & Max across numeric features.",
                                          div(class = "bb-dt-scroll", DT::DTOutput("analysis_stats_tbl"))))
                     )
    )
  )
}

bb_page_prep <- function() {
  tagList( p(class = "bb-stage-desc", "Choose your target column to clean and split data safely."), uiOutput("prep_guard"), conditionalPanel("output.has_data", fluidRow(
                       column(4, bb_card("Prepare Data", "Select what to predict and clean automatically.",
                                         selectInput("prep_target", "1. Target Column", choices = NULL), uiOutput("prep_task_suggestion"),
                                         selectizeInput("prep_drop_cols", "2. Ignore Columns", choices = NULL, multiple = TRUE),
                                         selectInput("prep_scaling", "3. Scaling", choices = c("standard", "minmax", "none")),
                                         tags$details(class = "bb-advanced", tags$summary("Advanced Settings"),
                                                      sliderInput("prep_test_size", "Test Ratio", min = 0.1, max = 0.4, value = 0.2, step = 0.05),
                                                      selectInput("prep_num_method", "Numeric NAs", choices = c("median", "mean")),
                                                      selectInput("prep_cat_method", "Text NAs", choices = c("mode", "unknown")),
                                                      checkboxInput("prep_remove_dups", "Remove duplicates", value = TRUE),
                                                      numericInput("prep_seed", "Seed", value = 123, min = 1)),
                                         actionButton("run_prep_btn", "Prepare Data", class = "btn-bb-primary w-100"),
                                         extra_class = "bb-overflow-visible")), column(8, uiOutput("prep_result_ui"))
                     )
    )
  )
}

bb_page_training <- function() {
  tagList( p(class = "bb-stage-desc", "Pick at least 2 algorithms to train, compare visually, and check overfitting."),
    uiOutput("train_guard"), conditionalPanel("output.has_prep", fluidRow(class = "bb-equal-row", column(4, bb_card("Model Lab", "Select 2 or more models to compare.",
                                                selectInput("train_task", "Task Type", choices = c("auto", "classification", "regression")),
                                                div(style = "display:flex;justify-content:space-between;align-items:center;margin-bottom:6px;",
                                                    span(style = "font-size:12px;font-weight:700;", "Models (min 2):"),
                                                    actionButton("select_all_models_btn", "Select All", class = "btn-bb-secondary btn-sm")),
                                                checkboxGroupInput("train_models_chk", NULL, choices = NULL), uiOutput("train_speed_tip"),
                                                tags$details(class = "bb-advanced", tags$summary("Advanced Settings"),
                                                             sliderInput("train_cv", "CV Folds", min = 2, max = 10, value = 5),
                                                             checkboxInput("train_tune", "Auto-Tune (slower)", value = FALSE),
                                                             numericInput("train_seed", "Seed", value = 123, min = 1)),
                                                actionButton("run_train_btn", "Train & Compare", class = "btn-bb-primary w-100"),
                                                br(), br(), uiOutput("train_warnings_ui"))), column(8, uiOutput("train_top_ui"))
                     ), uiOutput("train_bottom_ui")
    )
  )
}

bb_page_explain <- function() {
  tagList( p(class = "bb-stage-desc", "Pick any trained model to inspect top features and individual predictions."),
    uiOutput("xai_guard"), conditionalPanel("output.has_result", div(class = "bb-card bb-overflow-visible", fluidRow(
                       column(8, radioButtons("xai_model", "Choose Trained Model:", choices = c("Pending..." = ""), inline = TRUE)),
                       column(4, selectInput("xai_dataset", "Split:", choices = c("test", "train")))
                     )), fluidRow(class = "bb-equal-row", column(6, bb_card("Global Feature Detective", "Most influential features overall.",
                                                plotly::plotlyOutput("xai_imp_plot", height = "340px"), br(), div(class = "bb-dt-scroll", DT::DTOutput("xai_imp_tbl")))),
                              column(6, bb_card("Why This Prediction?", "Explains a single row or custom input.",
                                                radioButtons("xai_obs_mode", NULL, choices = c("Pick Row" = "row", "Custom Input" = "custom"), inline = TRUE),
                                                conditionalPanel("input.xai_obs_mode == 'row'",
                                                                 fluidRow(column(7, numericInput("xai_row_id", "Row #:", value = 1, min = 1)),
                                                                          column(5, br(), actionButton("run_xai_local_btn", "Explain", class = "btn-bb-primary w-100")))),
                                                conditionalPanel("input.xai_obs_mode == 'custom'", uiOutput("xai_custom_inputs_ui"),
                                                                 actionButton("run_xai_custom_btn", "Predict & Explain", class = "btn-bb-primary w-100")),
                                                br(), uiOutput("xai_local_pred_banner"), plotOutput("xai_local_plot", height = "420px")))
                     )
    )
  )
}

bb_page_errors <- function() {
  tagList( p(class = "bb-stage-desc", "Inspect mistakes for any trained model."), uiOutput("err_guard"),
    conditionalPanel("output.has_result", div(class = "bb-card bb-overflow-visible", fluidRow(
                       column(8, radioButtons("err_model", "Choose Trained Model:", choices = c("Pending..." = ""), inline = TRUE)),
                       column(4, selectInput("err_dataset", "Split:", choices = c("test", "train")))
                     )), uiOutput("err_visuals_ui")
    )
  )
}

bb_page_reports <- function() {
  tagList( p(class = "bb-stage-desc", "Download your report, take your clean data and code with you, and view experiment history."),
    fluidRow(class = "bb-equal-row", column(6, bb_card("Full Project Report", "Printable HTML summary with charts & recommendations.",
                               div(class = "bb-report-list", div(class = "bb-insight-box", "Dataset Overview & Health Diagnostics"),
                                   div(class = "bb-insight-box", "Preprocessing & Model Comparison"),
                                   div(class = "bb-insight-box", "Feature Importance, Error Analysis & Advice")),
                               div(class = "bb-card-actions", uiOutput("report_ready_ui")))),
             column(6, bb_card("Export Kit", "Clean data, settings, models & ready-to-run R code in one ZIP.", uiOutput("export_kit_ui")))
    ), fluidRow(class = "bb-equal-row", column(12, bb_card("Experiment History", "All training runs in this session.",
                                div(class = "bb-dt-scroll", DT::DTOutput("exp_history_tbl"))))
    )
  )
}


         # تجميع كل الصفحات في واجهة واحده 
bb_ui <- function() {
  fluidPage( title = "DATAVIA — ML & XAI Platform", theme = bslib::bs_theme(version = 5), tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "style.css?v=20"), tags$script(src = "scripts.js?v=21")
    ), tags$script(HTML("document.body.setAttribute('data-page', 'welcome');")), div(

    #الحاويه اللتي تضم القائمه الجانبيه 
        class = "bb-shell sidebar-collapsed", id = "bb-shell-root", tags$aside( class = "bb-sidebar", div(class = "bb-brand",
            div(div(class = "bb-brand-title", "DATAVIA"), div(class = "bb-brand-sub", "Smart ML Studio"))),
        bb_nav_item("welcome", "Welcome", active = TRUE), bb_nav_item("upload", "Upload Data"),
        bb_nav_item("dashboard", "Dashboard"), bb_nav_item("analysis", "Data Analysis"), bb_nav_item("prep", "Preprocessing"), bb_nav_item("training", "Train & Compare"),
        bb_nav_item("explain", "Explain AI"), bb_nav_item("errors", "Error Analysis"),
        bb_nav_item("reports", "Reports"), div(class = "bb-sidebar-footer", uiOutput("sidebar_pipeline_status"))
      ), div(class = "bb-sidebar-backdrop", onclick = "toggleBBSidebar()"), div( class = "bb-main", tags$header(
          class = "bb-topbar", div(class = "bb-topbar-left", tags$button(type = "button", class = "bb-icon-btn", onclick = "toggleBBSidebar()",
                          title = "Menu", `aria-label` = "Toggle sidebar", "☰"), div(class = "bb-topbar-title", uiOutput("topbar_page_title", inline = TRUE))),
          div(class = "bb-topbar-actions", uiOutput("topbar_dataset_badge", inline = TRUE),
              actionButton("prev_step_btn", "←", class = "bb-icon-btn", title = "Previous step", `aria-label` = "Previous step"),
              actionButton("next_step_btn", "→", class = "bb-icon-btn", title = "Next step", `aria-label` = "Next step"),
              tags$button(type = "button", class = "bb-theme-toggle", onclick = "toggleBBTheme()", span(id = "bb-theme-label", "Light Mode")))

          # انشاء منطقه الصفحات 
        ), div( class = "bb-content", div( id = "bb-page-wrapper", tabsetPanel( id = "main_tabs", type = "hidden",
              tabPanel("welcome", bb_page_welcome()), tabPanel("upload", bb_page_upload()),
              tabPanel("dashboard", bb_page_dashboard()), tabPanel("analysis", bb_page_analysis()),
              tabPanel("prep", bb_page_prep()), tabPanel("training", bb_page_training()),
              tabPanel("explain", bb_page_explain()), tabPanel("errors", bb_page_errors()), tabPanel("reports", bb_page_reports())
            )
          )
        ), div(class = "bb-foot", "Copyright © 2026 ", tags$b("DATAVIA"), ". All rights reserved.")
      )
    )
  )
}



         # تشغيل السيرفر  وده في شايني بيحدد ايه يحصل لما المستخدم يتفاعل مع الواجهة  اولا بيتاكد من المكتبات او لو حاجه ناقصه يحملها 
bb_server_core <- function(input, output, session, st) {

  observe({
    miss <- bb_missing_packages()
    if (length(miss) > 0) {
      showNotification( sprintf("Missing packages: %s — run install.packages(c(%s)) to unlock every algorithm.",
                paste(miss, collapse = ", "), paste(sQuote(miss), collapse = ", ")), type = "warning", duration = NULL, closeButton = TRUE, id = "bb_missing_pkgs")
    }
  })


  # تعريف حالات جاهزيه الصفحات و بيرجع ترو لو داتا مرفوعه 
  output$has_data <- reactive({ !is.null(st$raw_df) })
  output$has_prep <- reactive({ !is.null(st$prep) })
  output$has_result <- reactive({ !is.null(st$result) })

  outputOptions(output, "has_data", suspendWhenHidden = FALSE)
  outputOptions(output, "has_prep", suspendWhenHidden = FALSE)
  outputOptions(output, "has_result", suspendWhenHidden = FALSE)


  # داله التنقل بين الصفحات 
  go_page <- function(pg) {
    st$active_page <- pg
    updateTabsetPanel(session, "main_tabs", selected = pg)
    session$sendCustomMessage("bb_navigate", pg)
  }

  observeEvent(input$nav_page, { go_page(input$nav_page) })
  observeEvent(input$start_journey_btn, { go_page("upload") })
  observeEvent(input$prev_step_btn, {
    i <- match(st$active_page, bb_pages)
    if (!is.na(i) && i > 1) go_page(bb_pages[i - 1])
  })
  observeEvent(input$next_step_btn, {
    i <- match(st$active_page, bb_pages)
    if (!is.na(i) && i < length(bb_pages)) go_page(bb_pages[i + 1])
  })

  # تحديث عنوان الصفحه 
  output$topbar_page_title <- renderUI({ bb_page_titles[[st$active_page]] %||% "DATAVIA" })
# عرض الداتا و حجمها 
  output$topbar_dataset_badge <- renderUI({
    if (is.null(st$raw_df)) {
      span(class = "bb-badge-pill", "No dataset")
    } else { span(class = "bb-badge-pill", sprintf("%s (%s×%s)", st$dataset_name, format(nrow(st$raw_df), big.mark = ","), ncol(st$raw_df))) }
  })

  # عرض في القائمه الجانبيه حاله المشروع 
  output$sidebar_pipeline_status <- renderUI({
    row <- function(ok, txt) { div(style = "margin-bottom:4px;", span(class = paste("bb-status-dot", if (ok) "ready" else "")), span(txt)) }
    ready <- bb_state_ready(st)
    div(class = "bb-pipeline-status", row(ready$data, "Data Loaded"), row(ready$prep, "Preprocessed"), row(ready$result, "Models Trained"))
  })
# بعد رفع الملف  تتاكد انه موجود فعلا  و بتعمل مسار مؤقت  بتنسخ فيه الملف و بتحذفه بعد الانتهاء
  observeEvent(input$dataset_file, {
    req(input$dataset_file)
    ext <- tolower(tools::file_ext(input$dataset_file$name))
    tmp <- tempfile(fileext = paste0(".", ext))
    file.copy(input$dataset_file$datapath, tmp, overwrite = TRUE)
    on.exit(unlink(tmp), add = TRUE)
    tryCatch({
      bb_state_load(st, session, read_dataset(tmp), input$dataset_file$name)
      updateCheckboxInput(session, "prep_remove_dups", value = TRUE)
      # بيفعل ازاله التكرارات التلقائيه 
      showNotification("Dataset loaded", type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })


    # داتا تجريبيه 
  observeEvent(input$demo_titanic, {
    tit <- as.data.frame(datasets::Titanic, stringsAsFactors = FALSE)
    tit <- tit[rep(seq_len(nrow(tit)), tit$Freq), c("Class", "Sex", "Age", "Survived")]
    rownames(tit) <- NULL
    bb_state_load(st, session, tit, "Titanic_Demo.csv")
    updateCheckboxInput(session, "prep_remove_dups", value = FALSE)
  })

  observeEvent(input$demo_iris, {
    df <- datasets::iris
    df$Species <- as.character(df$Species)
    bb_state_load(st, session, df, "Iris_Demo.csv")
  })

  observeEvent(input$demo_air, {
    bb_state_load(st, session, datasets::airquality, "Airquality_Demo.csv")
    updateSelectInput(session, "prep_target", selected = "Ozone")
  })


    # تشغيل كروت داش بورد و ابلود  بيحسب الصفوف و الاعمده و التكرارات  
  output$dashboard_kpis <- renderUI({
    r <- if (is.null(st$raw_df)) 0 else nrow(st$raw_df)
    c <- if (is.null(st$raw_df)) 0 else ncol(st$raw_df)
    h <- if (is.null(st$health)) 0 else st$health$score
    if (is.null(st$result)) {

      #لو في نتائج بيعرض النتيجه لافضل موديل 
      kpi_row(kpi("Rows", r), kpi("Columns", c), kpi("Health Score", paste0(h, "/100")), kpi("Best Model Score", "—", "Train models to see the winner"))
    } else {
      spec <- bb_resolve_task(st$result)
      top <- bb_rank(st$result$summary, st$result$task)
      kpi_row(kpi("Rows", r), kpi("Columns", c), kpi("Health Score", paste0(h, "/100")),
              kpi("Best Model Score", if (spec$is_class) paste0(round(top[[spec$headline]][1] * 100, 1), "%")
                   else round(top[[spec$headline]][1], 3), paste(spec$headline_label, top$Model[1])))
    }
  })
 # لو في داتا بيعرض مشاكل الجوده و نصائح
  output$dashboard_chart_or_guide <- renderUI({
    if (is.null(st$result)) {
      p(style = "color:var(--bb-text-muted);", "Upload data and train 2+ models to see live rankings.")
    } else { plotly::plotlyOutput("dash_perf_plot", height = "300px") }
  })

  output$dash_perf_plot <- plotly::renderPlotly({
    req(st$result)
    plotly_model_comparison(st$result, bb_theme_mode(input))
  })

  output$dashboard_health_summary <- renderUI({
    if (is.null(st$health)) p(style = "color:var(--bb-text-muted);", "No dataset loaded yet.")
    else bb_health_cards(st$health)
  })
# بياكد ان في داتا و بيعرض الجداول 
  output$upload_overview_kpis <- renderUI({
    if (is.null(st$raw_df)) return(bb_empty("Upload a CSV/Excel file or start with a demo dataset."))
    ov <- data_overview(st$raw_df)
    md <- missing_duplicates(st$raw_df)
    kpi_row(kpi("Rows", format(ov$rows, big.mark = ",")), kpi("Columns", ov$columns), kpi("Missing", md$total_missing), kpi("Duplicates", md$duplicate_count))
  })

  output$upload_dtypes_tbl <- DT::renderDT({
    req(st$raw_df)
    bb_dt(data_overview(st$raw_df)$data_types, page_len = 7, dom_str = "tp")
  })
# معاينه الداتا و عرضها في جدول تفاعلي 
  output$upload_preview_tbl <- DT::renderDT({
    req(st$raw_df)
    bb_dt(utils::head(st$raw_df, 50), page_len = 7, dom_str = "ftip")
  })
}
# تشغيل صفحجه داتا اناليزيز فيها رساله الحمايه لو مرفعش داتا  و حساب القيم الناقصه و التكرارات 
bb_server_analysis <- function(input, output, session, st) {
  output$analysis_guard <- renderUI({ if (is.null(st$raw_df)) bb_guard("Upload a dataset first.") })

  output$analysis_dup_badge <- renderUI({
    req(st$raw_df)
    md <- missing_duplicates(st$raw_df)
    bb_insight(sprintf("Total Missing: %d | Duplicate Rows: %d (%.1f%%)", md$total_missing, md$duplicate_count, md$duplicate_percentage),
               if (md$total_missing > 0 || md$duplicate_count > 0) "warning" else NULL)
  })

  output$analysis_missing_tbl <- DT::renderDT({
    req(st$raw_df)
    bb_dt(missing_duplicates(st$raw_df)$missing, page_len = 6, dom_str = "tp")
  })

  output$analysis_advice_ui <- renderUI({
    req(st$health)
    bb_health_cards(st$health)
  })

  output$analysis_stats_tbl <- DT::renderDT({
    req(st$raw_df)
    st_tbl <- statistical_summary(st$raw_df)
    if (is.null(st_tbl)) return(bb_dt(data.frame(Message = "No numeric columns."), page_len = 5, dom_str = "t"))
    bb_dt(st_tbl, page_len = 7, dom_str = "ftip")
  })

  output$eda_var_plot <- plotly::renderPlotly({
    req(st$raw_df, input$eda_col)
    plotly_distribution(st$raw_df, input$eda_col, input$eda_bins, bb_theme_mode(input))
  })

  output$eda_corr_plot <- plotly::renderPlotly({
    req(st$raw_df)
    p <- plotly_correlation(st$raw_df, bb_theme_mode(input))
    if (is.null(p)) plotly_bb_layout(plotly::plot_ly(), bb_theme_mode(input)) else p
  })
}
# تشغيل صفحه بروسيسينج  منع معالجه قبل رفع الداتا  و يتاكد ان داتا و تارجيت موجودين 
bb_server_prep <- function(input, output, session, st) {
  output$prep_guard <- renderUI({ if (is.null(st$raw_df)) bb_guard("Upload a dataset first.") })
# تشغيل المعالجه عند الضغط علي الزر 
  observeEvent(list(st$raw_df, input$prep_target), {
    req(st$raw_df, input$prep_target)
    preds <- setdiff(names(st$raw_df), input$prep_target)
    hi_card <- if (is.null(st$health)) character(0) else st$health$high_card_cols
    updateSelectizeInput(session, "prep_drop_cols", choices = preds, selected = intersect(preds, hi_card))
  })

  output$prep_task_suggestion <- renderUI({
    req(st$raw_df, input$prep_target)
    sug <- tryCatch(suggest_task_type(st$raw_df[[input$prep_target]]), error = function(e) NULL)
    if (is.null(sug)) return(bb_insight("Invalid target", "warning"))
    bb_insight(HTML(sprintf("Detected: <strong>%s</strong> (%s)", toupper(sug$task), sug$reason)))
  })

  observeEvent(input$run_prep_btn, {
    req(st$raw_df, input$prep_target)
    df_sub <- st$raw_df[, setdiff(names(st$raw_df), input$prep_drop_cols), drop = FALSE]
    tryCatch({
      prep <- prepare_ml_data(df_sub, target = input$prep_target, test_size = input$prep_test_size, seed = input$prep_seed, numeric_method = input$prep_num_method,
                              categorical_method = input$prep_cat_method, scaling = input$prep_scaling, remove_duplicate_rows = input$prep_remove_dups)
      bb_state_set_prep(st, session, prep, list( target = input$prep_target,
        drop_cols = as.character(input$prep_drop_cols), test_size = input$prep_test_size, seed = input$prep_seed,
        numeric_method = input$prep_num_method, categorical_method = input$prep_cat_method,
        scaling = input$prep_scaling, remove_duplicates = isTRUE(input$prep_remove_dups)
      ))
      showNotification("Preprocessing done!", type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  output$prep_result_ui <- renderUI({
    if (is.null(st$prep)) { return(div(class = "bb-card", style = "text-align:center;padding:35px;", h4("Click 'Prepare Data' to split & clean."))) }
    s <- st$prep$summary
    tagList( kpi_row(kpi("Train", s$train_rows), kpi("Test", s$test_rows), kpi("Features", s$final_predictor_count), kpi("NAs Left", s$missing_values_remaining)),
      fluidRow(class = "bb-equal-row", column(5, bb_card("What Happened?", "Exact log of every cleaning step.",
                                 bb_insight(sprintf("Removed %d duplicate row(s)", s$duplicates_removed)),
                                 bb_insight(sprintf("Removed %d row(s) missing target", s$rows_without_target_removed)),
                                 bb_insight(sprintf("Encoded %d text column(s) into numeric features", length(s$encoded_columns))),
                                 bb_insight(sprintf("Scaling: %s | NAs Left: %d", s$scaling, s$missing_values_remaining)))), 
               column(7, bb_card("Processed Data Preview", "Cleaned, encoded and scaled training rows.", div(class = "bb-dt-scroll", DT::DTOutput("prep_preview_tbl"))))
             )
    )
  })

  output$prep_preview_tbl <- DT::renderDT({
    req(st$prep)
    bb_dt(utils::head(st$prep$train_data, 25), page_len = 6, dom_str = "tp")
  })
}
# تشغيل صفحه ترين و مقارنه  ولو عدد الصفو،ف فوق ٥٠٠٠ ال كي ان ان تظهر ليها رساله تحذير
bb_server_training <- function(input, output, session, st) {
  output$train_guard <- renderUI({ if (is.null(st$prep)) bb_guard("Complete Preprocessing first.") })

  resolve_task <- function() {
    task <- input$train_task
    if (is.null(task) || identical(task, "auto")) suggest_task_type(st$prep$y_train)$task else task
  }

  set_models <- function(all = FALSE) {
    req(st$prep)
    models <- available_models(resolve_task())$Model
    selected <- if (all) models else bb_default_models(st$prep)
    updateCheckboxGroupInput(session, "train_models_chk", choices = models, selected = selected)
  }

  observeEvent(input$train_task, set_models())
  observeEvent(input$select_all_models_btn, set_models(all = TRUE))

  output$train_speed_tip <- renderUI({
    req(st$prep)
    if (nrow(st$prep$x_train) > 5000) { bb_insight("Large dataset: KNN is unchecked by default for speed (other models finish fast).", "warning") }
  })

  observeEvent(input$run_train_btn, {
    req(st$prep)
    if (length(input$train_models_chk) < 2) {
      showNotification("Please select at least 2 models to compare!", type = "warning")
      return()
    }
    tryCatch({
      res <- withProgress(message = "Training models...", value = 0, {
        train_models(st$prep, task = input$train_task, models = input$train_models_chk, cv_folds = input$train_cv,
                     tune = isTRUE(input$train_tune), seed = input$train_seed, progress = function(name, i, total) incProgress(1 / total, detail = name))
      })
      bb_state_set_result(st, session, res)
      bb_state_log_run(st, res)
      showNotification(paste("Done! Winner:", bb_best_model(res)), type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  output$train_warnings_ui <- renderUI({
    req(st$result)
    lapply(names(st$result$failed), function(nm) bb_insight(paste(nm, "skipped:", st$result$failed[[nm]]), "warning"))
  })

  output$train_top_ui <- renderUI({
    if (is.null(st$result)) { return(div(class = "bb-card", style = "text-align:center;padding:40px;height:100%;", h4("Select 2+ models on the left and click Train."))) }
    spec <- bb_resolve_task(st$result)
    best <- bb_best_model(st$result)
    tagList( bb_insight(HTML(sprintf("<strong>Best model: %s</strong> &nbsp;|&nbsp; Trained: <strong>%d</strong> &nbsp;|&nbsp; Task: <strong>%s</strong>",
                              best, length(st$result$models), toupper(st$result$task)))), fluidRow(class = "bb-equal-row", style = "flex:1;",
               column(6, bb_card("Test Ranking", "Test scores. The winner is picked by cross-validation.", plotly::plotlyOutput("comp_bar_plot", height = "290px"))),
               column(6, bb_card("Train vs CV vs Test", "Visual comparison across all three splits.", plotly::plotlyOutput("comp_split_plot", height = "290px")))
      )
    )
  })

  output$train_bottom_ui <- renderUI({
    req(st$result)
    fluidRow(class = "bb-equal-row", column(5, bb_card("Overfitting Check", "Compares train vs test scores.",
                               div(class = "bb-dt-scroll", DT::DTOutput("comp_overfit_tbl")))),
             column(7, bb_card("Full Metrics Table", "CV, train, test metrics and timing.", div(class = "bb-dt-scroll", DT::DTOutput("train_summary_tbl"))))
    )
  })

  output$comp_bar_plot <- plotly::renderPlotly({
    req(st$result)
    plotly_model_comparison(st$result, bb_theme_mode(input))
  })

  output$comp_split_plot <- plotly::renderPlotly({
    req(st$result)
    plotly_train_vs_test(st$result, bb_theme_mode(input))
  })

  output$comp_overfit_tbl <- DT::renderDT({
    req(st$result)
    d <- detect_overfitting(st$result)
    if (!bb_resolve_task(st$result)$is_class) names(d)[2] <- bb_resolve_task(st$result)$overfit_ratio_label
    bb_dt(d, page_len = 8, dom_str = "t")
  })

  output$train_summary_tbl <- DT::renderDT({
    req(st$result)
    bb_dt(bb_rank(st$result$summary, st$result$task), page_len = 8, dom_str = "tip")
  })
}
# تشغيل صفحه ال ai مسح التفسير القديم عند تحديد الاختيارات و التاكد من وجود موديلات مدربه  و تحديث رقم الصف 
bb_server_explain <- function(input, output, session, st) {
  output$xai_guard <- renderUI({ if (is.null(st$result)) bb_guard("Train models first.") })

  observeEvent(list(input$xai_model, input$xai_dataset), { bb_state_drop_local(st) })

  observeEvent(input$xai_dataset, {
    req(st$result)
    updateNumericInput(session, "xai_row_id", value = 1, max = nrow(st$result$data[[paste0("x_", input$xai_dataset)]]))
  })

  importance <- reactive({
    req(st$result, input$xai_model, nzchar(input$xai_model), input$xai_model %in% names(st$result$models))
    get_feature_importance(st$result, input$xai_model, dataset = input$xai_dataset, repeats = 5)
  })

  output$xai_imp_plot <- plotly::renderPlotly({
    req(importance())
    plotly_feature_importance(importance(), input$xai_model, bb_theme_mode(input))
  })

  output$xai_imp_tbl <- DT::renderDT({
    req(importance())
    bb_dt(importance(), page_len = 5, dom_str = "tp")
  })

  output$xai_custom_inputs_ui <- renderUI({
    req(st$prep)
    preds <- st$prep$summary$original_predictors
    cats <- st$prep$preprocessing_parameters$encoding_levels
    imps <- st$prep$preprocessing_parameters$imputation
    ctrls <- lapply(preds, function(col) {
      id <- paste0("custom_obs_", make.names(col))
      if (col %in% names(cats)) {
        lv <- setdiff(cats[[col]], "__OTHER__")
        selectInput(id, col, choices = lv, selected = imps[[col]] %||% lv[1])
      } else {
        v <- suppressWarnings(as.numeric(imps[[col]]))
        if (is.na(v)) v <- 0
        numericInput(id, col, value = round(v, 2))
      }
    })
    div(style = "max-height:200px;overflow-y:auto;margin-bottom:8px;", ctrls)
  })

  observeEvent(input$run_xai_local_btn, {
    req(st$result, input$xai_model, nzchar(input$xai_model), input$xai_row_id)
    tryCatch({
      x_df <- st$result$data[[paste0("x_", input$xai_dataset)]]
      r <- max(1, min(as.integer(input$xai_row_id), nrow(x_df)))
      ex <- withProgress(message = "Explaining...", value = 0.5, { safe_explain_prediction(st$result, input$xai_model, row = r, dataset = input$xai_dataset) })
      pt <- st$result$predictions[[input$xai_dataset]][[input$xai_model]]
      spec <- bb_resolve_task(st$result)
      bb_state_set_prediction(st, spec$row_banner(input$xai_model, r, pt$actual[r], pt$predicted[r]))
      bb_state_set_local(st, ex)
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  observeEvent(input$run_xai_custom_btn, {
    req(st$result, st$prep, input$xai_model, nzchar(input$xai_model))
    tryCatch({
      preds <- st$prep$summary$original_predictors
      raw_v <- lapply(preds, function(col) input[[paste0("custom_obs_", make.names(col))]])
      names(raw_v) <- preds
      obs <- transform_new_observation(raw_v, st$prep)
      mod <- st$result$models[[input$xai_model]]
      spec <- bb_resolve_task(st$result)
      predicted <- if (spec$is_class) {
        predict_ml_model(mod, obs, type = "class")
      } else { predict_ml_model(mod, obs, type = "response") }
      bb_state_set_prediction(st, spec$prediction_banner(input$xai_model, predicted))
      ex <- withProgress(message = "Explaining...", value = 0.5, { safe_explain_prediction(st$result, input$xai_model, dataset = input$xai_dataset, new_obs = obs) })
      bb_state_set_local(st, ex)
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  output$xai_local_pred_banner <- renderUI({
    req(st$local_pred_summary)
    spec <- bb_resolve_task(st$result)
    note <- if (spec$is_class && length(st$result$class_levels) == 2) {
      div(paste("The chart explains the probability of class:", st$result$class_levels[2]))
    } else if (spec$is_class && length(st$result$class_levels) > 2) { div("The chart explains the probability of the predicted class.") }
    tagList(bb_insight(HTML(st$local_pred_summary)), note)
  })

  output$xai_local_plot <- renderPlot({
    req(st$local_xai, st$prep, st$result)
    spec <- bb_resolve_task(st$result)
    ex <- st$local_xai$explanation
    if (spec$is_class && length(st$result$class_levels) > 2) {
      last <- ex[as.character(ex$variable) == "prediction" | as.character(ex$variable_name) == "prediction", , drop = FALSE]
      if (nrow(last) > 0) {
        best <- as.character(last$label[which.max(last$cumulative)])
        ex <- ex[as.character(ex$label) == best, , drop = FALSE]
      }
    }
    v <- as.character(ex$variable)
    for (col in names(st$prep$preprocessing_parameters$scaling)) {
      i <- which(as.character(ex$variable_name) == col)
      if (!length(i)) next
      z <- st$local_xai$observation[[col]]
      k <- st$prep$preprocessing_parameters$scaling[[col]]
      orig <- if (!is.null(k$center)) z * k$scale + k$center else z * k$range + k$min
      v[i] <- paste(col, "=", round(orig, 2))
    }
    ex$variable <- v
    p <- plot(ex)
    if (inherits(p, "ggplot")) { p <- p + bb_plot_theme(bb_theme_mode(input)) + ggplot2::theme(plot.margin = ggplot2::margin(12, 42, 12, 12)) }
    p
  })
}
# تشغيل صفحه الايرور 
bb_server_errors <- function(input, output, session, st) {
  output$err_guard <- renderUI({ if (is.null(st$result)) bb_guard("Train models first.") })

  picked <- function() req(st$result, input$err_model, nzchar(input$err_model), input$err_model %in% names(st$result$models))

  output$err_visuals_ui <- renderUI({
    picked()
    spec <- bb_resolve_task(st$result)
    if (spec$is_class) {
      tagList( fluidRow(class = "bb-equal-row", column(6, bb_card("Confusion Matrix", "Actual against predicted.",
                                   plotly::plotlyOutput("err_cm_plot", height = "340px"))),
                 column(6, bb_card("ROC Curve", "Separation quality per class.", plotly::plotlyOutput("err_roc_plot", height = "340px")))
        ), fluidRow(class = "bb-equal-row", column(5, bb_card("Per-Class Metrics", "Precision, recall and F1 for every class.",
                                   div(class = "bb-dt-scroll", DT::DTOutput("err_per_class_tbl")))),
                 column(7, bb_card("Misclassified Cases", "The most confident mistakes.", div(class = "bb-dt-scroll", DT::DTOutput("err_worst_tbl"))))
        )
      )
    } else {
      tagList( fluidRow(class = "bb-equal-row", column(6, bb_card("Actual vs Predicted", "Points on the dashed line are exact.",
                                   plotly::plotlyOutput("err_avp_plot", height = "340px"))),
                 column(6, bb_card("Residuals", "Errors should scatter around zero.", plotly::plotlyOutput("err_resid_plot", height = "340px")))
        ), bb_card("Largest Errors", "Rows furthest from their true value.", div(class = "bb-dt-scroll", DT::DTOutput("err_worst_tbl")))
      )
    }
  })

  output$err_cm_plot <- plotly::renderPlotly({
    picked()
    plotly_confusion_matrix(st$result, input$err_model, input$err_dataset, bb_theme_mode(input))
  })

  output$err_roc_plot <- plotly::renderPlotly({
    picked()
    r <- plotly_roc_curve(st$result, input$err_model, input$err_dataset, bb_theme_mode(input))
    if (is.null(r)) plotly_bb_layout(plotly::plot_ly(), bb_theme_mode(input)) else r
  })

  output$err_per_class_tbl <- DT::renderDT({
    picked()
    bb_dt(get_per_class_metrics(st$result, input$err_model, input$err_dataset), page_len = 8, dom_str = "t")
  })

  output$err_avp_plot <- plotly::renderPlotly({
    picked()
    plotly_avp(st$result, input$err_model, input$err_dataset, bb_theme_mode(input))
  })

  output$err_resid_plot <- plotly::renderPlotly({
    picked()
    plotly_residuals(st$result, input$err_model, input$err_dataset, bb_theme_mode(input))
  })

  output$err_worst_tbl <- DT::renderDT({
    picked()
    w <- get_worst_errors(st$result, input$err_model, input$err_dataset)
    if (nrow(w) == 0) return(bb_dt(data.frame(Message = "No errors!"), page_len = 5, dom_str = "t"))
    bb_dt(w, page_len = 6, dom_str = "tp")
  })
}
# صفحه ريبورت  انشاء اسم موحد للملفات  و  تحديد هل التقرير جاهز للتنزيل  و انشاءه و تنزيله 
bb_server_reports <- function(input, output, session, st) {
  kit_name <- function() { paste0("DATAVIA_", tools::file_path_sans_ext(gsub("[^A-Za-z0-9_.-]+", "_", st$dataset_name %||% "Data"))) }

  output$report_ready_ui <- renderUI({
    if (is.null(st$result)) {
      return(tagList( bb_insight("Train at least two models to generate the report."), p(class = "bb-card-brief", style = "margin-top:8px;",
          "The report is one printable HTML file: dataset health, the cleaning log, model comparison ",
          "with overfitting checks, feature importance, error analysis and advice."), tags$ul(class = "bb-card-brief", style = "margin:6px 0 0 18px;",
                tags$li("Health score and findings for the uploaded data"), tags$li("Every cleaning step, with counts"),
                tags$li("Ranking of all trained models plus train-versus-test gaps"), tags$li("Feature importance and the worst-error rows for the chosen model"))
      ))
    }
    tagList( div(class = "bb-card-actions", downloadButton("download_report_btn", "Download report (HTML)", class = "btn-bb-primary")),
      p(class = "bb-card-brief", style = "margin-top:8px;", "One self-contained HTML file — open it in any browser and print it to PDF. No external files.")
    )
  })

  output$download_report_btn <- downloadHandler( filename = function() paste0("DATAVIA_Report_", format(Sys.time(), "%Y%m%d_%H%M"), ".html"), content = function(file) {
      tryCatch( generate_bb_report(file, st$dataset_name %||% "Data", st$raw_df, st$health, st$prep, st$result, input$xai_model), error = function(e) {
          writeLines(paste0("<!DOCTYPE html><html><body style='font-family:sans-serif;padding:40px'>", "<h2>DATAVIA report could not be generated</h2><p>",
                            htmltools::htmlEscape(conditionMessage(e)), "</p></body></html>"), file)
        })
    }, contentType = "text/html"
  )

  output$export_kit_ui <- renderUI({
    if (is.null(st$prep)) {
      return(tagList( bb_insight("Run Preprocessing first — the kit needs the cleaned data."), p(class = "bb-card-brief", style = "margin-top:8px;",
          "The kit is one ZIP that lets you continue the work outside DATAVIA.")
      ))
    }
    tagList( div(class = "bb-card-actions", downloadButton("download_kit_btn", "Download export kit (ZIP)", class = "btn-bb-primary")),
      p(class = "bb-card-brief", style = "margin:10px 0 6px 0;", "Inside the ZIP:"), tags$ul(class = "bb-card-brief", style = "margin:0 0 10px 18px;",
              tags$li("data/ — the original upload plus the cleaned data as CSV"),
              tags$li("preprocessing/ — the exact settings and numbers as JSON, plus a cleaning log"),
              tags$li("analysis/ — data types, missing values, statistics, correlation"),
              tags$li("models/ — comparison tables, predictions, and the trained models as .rds"),
              tags$li("code/ — R scripts that rebuild the cleaning and retrain or reuse the models")), p(class = "bb-card-brief", style = "margin:0 0 10px 0;",
        "README.md sits at the top of the ZIP and explains every folder."), div(class = "bb-card-actions",
          downloadButton("download_clean_all_btn", "Clean data — all rows (CSV)", class = "btn-bb-secondary btn-sm"),
          downloadButton("download_clean_train_btn", "Train split", class = "btn-bb-secondary btn-sm"),
          downloadButton("download_clean_test_btn", "Test split", class = "btn-bb-secondary btn-sm")), p(class = "bb-card-brief", style = "margin-top:8px;",
        "Preprocessing splits every dataset into a train split and a test split, so the clean data ",
        "arrives as two files. \u201cAll rows\u201d joins them back into one CSV with a split column; ", "the target stays the last column.")
    )
  })

  clean_all <- function() { rbind(cbind(st$prep$train_data, split = "train"), cbind(st$prep$test_data, split = "test")) }

  output$download_clean_all_btn <- downloadHandler( filename = function() paste0(kit_name(), "_clean_data.csv"), content = function(file) {
      req(st$prep)
      utils::write.csv(clean_all(), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  output$download_kit_btn <- downloadHandler( filename = function() paste0(kit_name(), "_Export_Kit_", format(Sys.time(), "%Y%m%d_%H%M"), ".zip"),
    content = function(file) {
      req(st$prep)
      withProgress(message = "Building export kit...", value = 0.5, {
        build_export_kit(file, st$dataset_name %||% "Data", st$raw_df, st$health, st$prep, st$prep_settings, st$result)
      })
    }, contentType = "application/zip"
  )

  output$download_clean_train_btn <- downloadHandler( filename = function() paste0(kit_name(), "_clean_train.csv"), content = function(file) {
      req(st$prep)
      utils::write.csv(st$prep$train_data, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  output$download_clean_test_btn <- downloadHandler( filename = function() paste0(kit_name(), "_clean_test.csv"), content = function(file) {
      req(st$prep)
      utils::write.csv(st$prep$test_data, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  output$exp_history_tbl <- DT::renderDT({ bb_dt(st$history, page_len = 7, dom_str = "tp") })
}
# تجميع و ظائف السيرفر و تشغيل التطبيق  ودي الداله اللي شايني هيستخدمها ك سيرفر 
bb_server <- function(input, output, session) {
  # بينشئ حاله مستقله للجلسه الحاليه و يحفظ البيانات و النتائج و الاختيارات  و يشغل الصفحات 
  st <- bb_state()
  bb_server_core(input, output, session, st)
  bb_server_analysis(input, output, session, st)
  bb_server_prep(input, output, session, st)
  bb_server_training(input, output, session, st)
  bb_server_explain(input, output, session, st)
  bb_server_errors(input, output, session, st)
  bb_server_reports(input, output, session, st)
}
# تشغيل التطبيق بالكامل
shiny::shinyApp(ui = bb_ui(), server = bb_server)
