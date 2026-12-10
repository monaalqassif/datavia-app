

# ==============================================================================
# DATAVIA — Interactive ML & XAI Platform (Main App)
# ==============================================================================

library(shiny)
library(bslib)
library(DT)
library(plotly)
library(ggplot2)
library(DALEX)
library(htmltools)

# دالة مساعدة للقيم الافتراضية
`%||%` <- function(a, b) if (is.null(a)) b else a
options(shiny.maxRequestSize = 50 * 1024^2)

# استدعاء ملفات الدوال والتحليل والتدريب والتفسير
source("functions/analysis.R", local = FALSE)
source("functions/preprocessing.R", local = FALSE)
source("functions/training.R", local = FALSE)
source("functions/explainability.R", local = FALSE)
source("modules/error_analysis.R", local = FALSE)
source("modules/reports.R", local = FALSE)
source("modules/export_kit.R", local = FALSE)

# اختيار أفضل موديل بناءً على الـ Cross-Validation
assign("compare_models", function(result) {
  s <- result$summary
  cls <- result$task == "classification"
  m <- if (cls) "CV_Accuracy" else "CV_RMSE"
  if (all(is.na(s[[m]]))) m <- if (cls) "Test_Accuracy" else "Test_RMSE"
  s <- s[order(s[[m]], decreasing = cls), , drop = FALSE]
  rownames(s) <- NULL
  s
}, envir = globalenv())

# قائمة صفحات المنصة
bb_pages <- c("welcome", "upload", "dashboard", "analysis", "prep", "training", "explain", "errors", "reports")

# دالة لتوليد إيموشن متحرك
emo <- function(e, anim = "float") span(class = paste0("bb-emo bb-emo-", anim), e)

# زر التنقل الجانبي في الـ Sidebar
bb_nav_item <- function(id, step, icon_txt, label, active = FALSE) {
  tags$button(
    type = "button",
    class = paste("bb-nav-btn", if (active) "active" else ""),
    `data-page` = id,
    onclick = sprintf("Shiny.setInputValue('nav_page', '%s', {priority: 'event'})", id),
    div(style = "display:flex;align-items:center;gap:10px;", emo(icon_txt), span(label)),
    span(class = "bb-nav-step", step)
  )
}

# دالة لإنشاء كرت تفاعلي متناسق
bb_card <- function(icon_txt, title, brief, ..., extra_class = "") {
  div(
    class = paste("bb-card", extra_class),
    div(class = "bb-card-head",
        h4(class = "bb-card-title", emo(icon_txt, "bounce"), " ", title),
        div(class = "bb-card-brief", brief)),
    div(class = "bb-card-body", ...)
  )
}

# دالة لتنسيق الجداول التفاعلية
bb_dt <- function(df, page_len = 7, dom_str = "ftip") {
  num_cols <- vapply(df, is.numeric, logical(1))
  if (any(num_cols)) df[num_cols] <- lapply(df[num_cols], round, 3)
  DT::datatable(
    df, rownames = FALSE, class = "compact stripe hover",
    options = list(
      pageLength = page_len,
      dom = dom_str,
      autoWidth = FALSE,
      columnDefs = list(list(className = "dt-left", targets = "_all"))
    )
  )
}

# كرت رقم واحد + صف كروت الأرقام (Grid بيتظبط لوحده مع حجم الشاشة)
kpi <- function(label, value, hint = NULL) {
  div(class = "bb-kpi-card", div(class = "bb-kpi-label", label),
      div(class = "bb-kpi-value", value), div(class = "bb-kpi-hint", hint %||% HTML("&nbsp;")))
}
kpi_row <- function(...) div(class = "bb-kpi-grid bb-stagger", ...)

# هيكل واجهة المستخدم (UI)
ui <- fluidPage(
  title = "DATAVIA — ML & XAI Platform",
  theme = bslib::bs_theme(version = 5),
  
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "stylesheet", type = "text/css", href = "style.css?v=8"),
    tags$script(src = "scripts.js?v=8")
  ),
  
  tags$script(HTML("document.body.setAttribute('data-page', 'welcome');")),
  
  div(class = "bb-bg-fx",
      div(class = "bb-perspective-grid"),
      div(class = "bb-sphere bb-sphere-1"),
      div(class = "bb-sphere bb-sphere-2")),
  
  div(
    id = "bb-shell-root", class = "bb-shell sidebar-collapsed",
    
    # القائمة الجانبية (Sidebar)
    tags$aside(
      class = "bb-sidebar",
      div(
        class = "bb-brand",
        div(class = "bb-cube-3d",
            div(class = "bb-cube-face f1", "DV"), div(class = "bb-cube-face f2", "AI"),
            div(class = "bb-cube-face f3", "ML"), div(class = "bb-cube-face f4", "XAI")),
        div(div(class = "bb-brand-title", "DATAVIA"), div(class = "bb-brand-sub", "Smart ML Studio"))
      ),
      
      bb_nav_item("welcome",   "00", "🤖", "Welcome", active = TRUE),
      bb_nav_item("upload",    "01", "📁", "Upload Data"),
      bb_nav_item("dashboard", "02", "⚡", "Dashboard"),
      bb_nav_item("analysis",  "03", "📊", "Data Analysis"),
      bb_nav_item("prep",      "04", "🧹", "Preprocessing"),
      bb_nav_item("training",  "05", "🏆", "Train & Compare"),
      bb_nav_item("explain",   "06", "🔍", "Explain AI"),
      bb_nav_item("errors",    "07", "🎯", "Error Analysis"),
      bb_nav_item("reports",   "08", "📄", "Reports"),
      
      div(class = "bb-sidebar-footer", uiOutput("sidebar_pipeline_status"))
    ),
    
    # خلفية شفافة بتقفل القائمة على الموبايل
    div(class = "bb-sidebar-backdrop", onclick = "toggleBBSidebar()"),
    
    # الشاشة الرئيسية والنافذة العليا
    div(
      class = "bb-main",
      
      tags$header(
        class = "bb-topbar",
        div(class = "bb-topbar-left",
            tags$button(type = "button", class = "bb-icon-btn", onclick = "toggleBBSidebar()", title = "Menu", "☰"),
            div(class = "bb-topbar-title", uiOutput("topbar_page_title", inline = TRUE))),
        div(class = "bb-topbar-actions",
            uiOutput("topbar_dataset_badge", inline = TRUE),
            actionButton("prev_step_btn", "←", class = "bb-icon-btn"),
            actionButton("next_step_btn", "→", class = "bb-icon-btn"),
            tags$button(type = "button", class = "bb-theme-toggle", onclick = "toggleBBTheme()",
                        span(id = "bb-theme-icon", "☀️"), span(id = "bb-theme-label", "Light Mode")))
      ),
      
      div(
        class = "bb-content",
        div(
          id = "bb-page-wrapper", class = "bb-page-enter",
          tabsetPanel(
            id = "main_tabs", type = "hidden",
            
            # 00. صفحة الترحيب (Welcome)
            tabPanel("welcome",
                     div(
                       class = "bb-landing",
                       div(
                         class = "bb-landing-hero",
                         div(
                           class = "bb-landing-copy",
                           tags$h1(
                             class = "bb-hero-display",
                             "Clean it, train it, explain it", tags$br(),
                             span(class = "bb-hl-shine", "Understand your model")
                           ),
                           p(class = "bb-landing-about",
                             "Upload a dataset, compare machine learning models, and see why each prediction was made."),
                           tags$ol(class = "bb-flow",
                                   tags$li("Upload"), tags$li("Analyze"), tags$li("Train"), tags$li("Explain")),
                           div(class = "bb-hero-actions",
                               actionButton("start_journey_btn", "Get Started", class = "btn-bb-primary bb-start-btn"))
                         ),
                         div(
                           class = "bb-landing-visual",
                           tags$canvas(id = "bb-cloud", `aria-hidden` = "true"),
                           div(
                             id = "bb-robot-scene", class = "bb-robot-scene",
                             div(
                               class = "bb-robot-3d",
                               div(class = "bb-robot-antenna", div(class = "bb-antenna-tip")),
                               div(
                                 class = "bb-robot-head",
                                 div(class = "bb-head-face front",
                                     div(class = "bb-visor", div(class = "bb-eye left"), div(class = "bb-eye right")),
                                     div(class = "bb-mouth", span(), span(), span(), span())),
                                 div(class = "bb-head-face back"),
                                 div(class = "bb-head-face right"),
                                 div(class = "bb-head-face left"),
                                 div(class = "bb-head-face top")
                               ),
                               div(
                                 class = "bb-robot-body-wrap",
                                 div(class = "bb-arm left"),
                                 div(
                                   class = "bb-robot-torso",
                                   div(class = "bb-torso-face front", div(class = "bb-chest-core", "DV")),
                                   div(class = "bb-torso-face back"),
                                   div(class = "bb-torso-face right"),
                                   div(class = "bb-torso-face left"),
                                   div(class = "bb-torso-face top")
                                 ),
                                 div(class = "bb-arm right")
                               )
                             ),
                             div(class = "bb-robot-shadow")
                           )
                         )
                       )
                     )
            ),
            
            # 01. رفع البيانات (Upload)
            tabPanel("upload",
                     p(class = "bb-stage-desc", emo("📁"), " Upload CSV/Excel (up to 50 MB) or load a demo dataset."),
                     fluidRow(class = "bb-stagger bb-equal-row",
                              column(5,
                                     bb_card("📤", "Upload Dataset", "Choose a file or try a quick demo.",
                                             fileInput("dataset_file", "Choose CSV or Excel", accept = c(".csv", ".xlsx", ".xls")),
                                             div(style = "display:flex;gap:10px;flex-wrap:wrap;margin-top:8px;",
                                                 actionButton("demo_titanic", "🚢 Titanic", class = "btn-bb-secondary btn-sm"),
                                                 actionButton("demo_iris", "🌸 Iris", class = "btn-bb-secondary btn-sm"),
                                                 actionButton("demo_air", "🌤️ Airquality", class = "btn-bb-secondary btn-sm")))
                              ),
                              column(7,
                                     bb_card("📌", "Dataset Summary", "Snapshot of rows, missing cells, and duplicates.",
                                             uiOutput("upload_overview_kpis"))
                              )
                     ),
                     fluidRow(class = "bb-stagger bb-equal-row",
                              column(4, bb_card("🧬", "Column Types", "Detected numeric and text types.",
                                                div(class = "bb-dt-scroll", DTOutput("upload_dtypes_tbl")))),
                              column(8, bb_card("👀", "Data Preview", "First 50 rows (rounded for clean alignment).",
                                                div(class = "bb-dt-scroll", DTOutput("upload_preview_tbl"))))
                     )
            ),
            
            # 02. اللوحة الرئيسية (Dashboard)
            tabPanel("dashboard",
                     p(class = "bb-stage-desc", emo("⚡"), " Live summary of your dataset health and model performance."),
                     uiOutput("dashboard_kpis"),
                     fluidRow(class = "bb-stagger bb-equal-row",
                              column(6, bb_card("🏆", "Live Model Snapshot", "Test scores. The winner is picked by cross-validation.",
                                                uiOutput("dashboard_chart_or_guide"))),
                              column(6, bb_card("🩺", "Data Health & Advice", "Missing values, duplicates, and suggested fixes.",
                                                uiOutput("dashboard_health_summary")))
                     )
            ),
            
            # 03. تحليل البيانات (Analysis)
            tabPanel("analysis",
                     p(class = "bb-stage-desc", emo("📊"), " Distributions, correlations, missing diagnostics, and statistics."),
                     uiOutput("analysis_guard"),
                     conditionalPanel("output.has_data",
                                      fluidRow(class = "bb-stagger bb-equal-row",
                                               column(6, bb_card("📊", "Feature Distribution", "Shows how values of a column are spread.",
                                                                 fluidRow(column(7, selectInput("eda_col", "Feature:", choices = NULL)),
                                                                          column(5, sliderInput("eda_bins", "Bins:", min = 5, max = 50, value = 25))),
                                                                 plotlyOutput("eda_var_plot", height = "340px"))),
                                               column(6, bb_card("🔥", "Correlation Heatmap", "Relationships between numeric features (-1 to +1).",
                                                                 plotlyOutput("eda_corr_plot", height = "415px")))
                                      ),
                                      fluidRow(class = "bb-stagger bb-equal-row",
                                               column(6, bb_card("🧩", "Missing Values & Duplicates", "Exact empty cells and duplicates per column.",
                                                                 uiOutput("analysis_dup_badge"), div(class = "bb-dt-scroll", DTOutput("analysis_missing_tbl")))),
                                               column(6, bb_card("💡", "Diagnostics & Advice", "Smart recommendations based on your dataset.",
                                                                 uiOutput("analysis_advice_ui")))
                                      ),
                                      fluidRow(class = "bb-stagger",
                                               column(12, bb_card("📐", "Statistical Summary", "Mean, Median, SD, Min & Max across numeric features.",
                                                                  div(class = "bb-dt-scroll", DTOutput("analysis_stats_tbl"))))
                                      )
                     )
            ),
            
            # 04. تجهيز البيانات (Preprocessing)
            tabPanel("prep",
                     p(class = "bb-stage-desc", emo("🧹"), " Choose your target column to clean and split data safely."),
                     uiOutput("prep_guard"),
                     conditionalPanel("output.has_data",
                                      fluidRow(class = "bb-stagger",
                                               column(4, bb_card("⚙️", "Prepare Data", "Select what to predict and clean automatically.",
                                                                 selectInput("prep_target", "1. Target Column", choices = NULL),
                                                                 uiOutput("prep_task_suggestion"),
                                                                 selectizeInput("prep_drop_cols", "2. Ignore Columns", choices = NULL, multiple = TRUE),
                                                                 selectInput("prep_scaling", "3. Scaling", choices = c("standard", "minmax", "none")),
                                                                 tags$details(class = "bb-advanced", tags$summary("⚙️ Advanced Settings"),
                                                                              sliderInput("prep_test_size", "Test Ratio", min = 0.1, max = 0.4, value = 0.2, step = 0.05),
                                                                              selectInput("prep_num_method", "Numeric NAs", choices = c("median", "mean")),
                                                                              selectInput("prep_cat_method", "Text NAs", choices = c("mode", "unknown")),
                                                                              checkboxInput("prep_remove_dups", "Remove duplicates", value = TRUE),
                                                                              numericInput("prep_seed", "Seed", value = 123, min = 1)
                                                                 ),
                                                                 actionButton("run_prep_btn", "⚡ Prepare Data", class = "btn-bb-primary w-100"),
                                                                 extra_class = "bb-overflow-visible")),
                                               column(8, uiOutput("prep_result_ui"))
                                      )
                     )
            ),
            
            # 05. تدريب ومقارنة الموديلات (Training & Comparison)
            tabPanel("training",
                     p(class = "bb-stage-desc", emo("🏆"), " Pick at least 2 algorithms to train, compare visually, and check overfitting."),
                     uiOutput("train_guard"),
                     conditionalPanel("output.has_prep",
                                      fluidRow(class = "bb-stagger bb-equal-row",
                                               column(4, bb_card("🤖", "Model Lab", "Select 2 or more models to compare.",
                                                                 selectInput("train_task", "Task Type", choices = c("auto", "classification", "regression")),
                                                                 div(style = "display:flex;justify-content:space-between;align-items:center;margin-bottom:6px;",
                                                                     span(style = "font-size:12px;font-weight:700;", "Models (min 2):"),
                                                                     actionButton("select_all_models_btn", "Select All", class = "btn-bb-secondary btn-sm")),
                                                                 checkboxGroupInput("train_models_chk", NULL, choices = NULL),
                                                                 uiOutput("train_speed_tip"),
                                                                 tags$details(class = "bb-advanced", tags$summary("⚙️ Advanced Settings"),
                                                                              sliderInput("train_cv", "CV Folds", min = 2, max = 10, value = 5),
                                                                              checkboxInput("train_tune", "Auto-Tune (slower)", value = FALSE),
                                                                              numericInput("train_seed", "Seed", value = 123, min = 1)
                                                                 ),
                                                                 actionButton("run_train_btn", "🚀 Train & Compare", class = "btn-bb-primary w-100"),
                                                                 br(), br(), uiOutput("train_warnings_ui"))),
                                               column(8, uiOutput("train_top_ui"))
                                      ),
                                      uiOutput("train_bottom_ui")
                     )
            ),
            
            # 06. تفسير الذكاء الاصطناعي (Explain AI)
            tabPanel("explain",
                     p(class = "bb-stage-desc", emo("🔍"), " Pick any trained model to inspect top features and individual predictions."),
                     uiOutput("xai_guard"),
                     conditionalPanel("output.has_result",
                                      div(class = "bb-card bb-overflow-visible", fluidRow(
                                        column(8, radioButtons("xai_model", "Choose Trained Model:", choices = c("Pending..." = ""), inline = TRUE)),
                                        column(4, selectInput("xai_dataset", "Split:", choices = c("test", "train")))
                                      )),
                                      fluidRow(class = "bb-stagger bb-equal-row",
                                               column(6, bb_card("🕵️", "Global Feature Detective", "Most influential features overall.",
                                                                 plotlyOutput("xai_imp_plot", height = "340px"), br(), div(class = "bb-dt-scroll", DTOutput("xai_imp_tbl")))),
                                               column(6, bb_card("💡", "Why This Prediction?", "Explains a single row or custom input.",
                                                                 radioButtons("xai_obs_mode", NULL, choices = c("Pick Row" = "row", "Custom Input" = "custom"), inline = TRUE),
                                                                 conditionalPanel("input.xai_obs_mode == 'row'",
                                                                                  fluidRow(column(7, numericInput("xai_row_id", "Row #:", value = 1, min = 1)),
                                                                                           column(5, br(), actionButton("run_xai_local_btn", "🔍 Explain", class = "btn-bb-primary w-100")))),
                                                                 conditionalPanel("input.xai_obs_mode == 'custom'",
                                                                                  uiOutput("xai_custom_inputs_ui"),
                                                                                  actionButton("run_xai_custom_btn", "✨ Predict & Explain", class = "btn-bb-primary w-100")),
                                                                 br(), uiOutput("xai_local_pred_banner"), plotOutput("xai_local_plot", height = "420px")))
                                      )
                     )
            ),
            
            # 07. تحليل الأخطاء (Error Analysis)
            tabPanel("errors",
                     p(class = "bb-stage-desc", emo("🎯"), " Inspect mistakes for any trained model."),
                     uiOutput("err_guard"),
                     conditionalPanel("output.has_result",
                                      div(class = "bb-card bb-overflow-visible", fluidRow(
                                        column(8, radioButtons("err_model", "Choose Trained Model:", choices = c("Pending..." = ""), inline = TRUE)),
                                        column(4, selectInput("err_dataset", "Split:", choices = c("test", "train")))
                                      )),
                                      uiOutput("err_visuals_ui")
                     )
            ),
            
            # 08. التقارير وسجل التجارب (Reports)
            tabPanel("reports",
                     p(class = "bb-stage-desc", emo("📄"), " Download your report, take your clean data and code with you, and view experiment history."),
                     fluidRow(class = "bb-stagger bb-equal-row",
                              column(6, bb_card("📥", "Full Project Report", "Printable HTML summary with charts & recommendations.",
                                                div(class = "bb-report-list",
                                                    div(class = "bb-insight-box", "Dataset Overview & Health Diagnostics"),
                                                    div(class = "bb-insight-box", "Preprocessing & Model Comparison"),
                                                    div(class = "bb-insight-box", "Feature Importance, Error Analysis & Advice")),
                                                div(class = "bb-card-actions", uiOutput("report_ready_ui")))),
                              column(6, bb_card("🧰", "Export Kit", "Clean data, settings, models & ready-to-run R code in one ZIP.",
                                                uiOutput("export_kit_ui")))
                     ),
                     fluidRow(class = "bb-stagger bb-equal-row",
                              column(12, bb_card("📜", "Experiment History", "All training runs in this session.",
                                                 div(class = "bb-dt-scroll", DTOutput("exp_history_tbl")))))
            )
          )
        )
      )
    )
  )
)

# ==============================================================================
# الخادم (Server Logic)
# ==============================================================================
server <- function(input, output, session) {
  
  rv <- reactiveValues(
    raw_df = NULL, dataset_name = NULL, health = NULL, prep = NULL, result = NULL,
    active_page = "welcome",
    history = data.frame(Run = integer(), Dataset = character(), Target = character(), Task = character(),
                         Best_Model = character(), Score = character(), Time = character(), stringsAsFactors = FALSE),
    local_xai = NULL, local_pred_summary = NULL, prep_settings = NULL
  )
  
  current_theme <- reactive({ if (is.null(input$app_theme)) "dark" else input$app_theme })
  
  output$has_data   <- reactive({ !is.null(rv$raw_df) })
  output$has_prep   <- reactive({ !is.null(rv$prep) })
  output$has_result <- reactive({ !is.null(rv$result) })
  
  outputOptions(output, "has_data", suspendWhenHidden = FALSE)
  outputOptions(output, "has_prep", suspendWhenHidden = FALSE)
  outputOptions(output, "has_result", suspendWhenHidden = FALSE)
  
  # التحكم في التنقل بين صفحات المنصة
  go_page <- function(pg) {
    rv$active_page <- pg
    updateTabsetPanel(session, "main_tabs", selected = pg)
    session$sendCustomMessage("bb_navigate", pg)
  }
  
  observeEvent(input$nav_page, { go_page(input$nav_page) })
  observeEvent(input$start_journey_btn, { go_page("upload") })
  observeEvent(input$prev_step_btn, { i <- match(rv$active_page, bb_pages); if (!is.na(i) && i > 1) go_page(bb_pages[i - 1]) })
  observeEvent(input$next_step_btn, { i <- match(rv$active_page, bb_pages); if (!is.na(i) && i < length(bb_pages)) go_page(bb_pages[i + 1]) })
  
  page_titles <- list(
    welcome = "🤖 Welcome", upload = "📁 Upload Data", dashboard = "⚡ Dashboard",
    analysis = "📊 Data Analysis", prep = "🧹 Preprocessing", training = "🏆 Train & Compare",
    explain = "🔍 Explain AI", errors = "🎯 Error Analysis", reports = "📄 Reports"
  )
  
  output$topbar_page_title <- renderUI({ page_titles[[rv$active_page]] %||% "DATAVIA" })
  
  output$topbar_dataset_badge <- renderUI({
    if (is.null(rv$raw_df)) span(class = "bb-badge-pill", "No dataset")
    else span(class = "bb-badge-pill", sprintf("%s (%s×%s)", rv$dataset_name, format(nrow(rv$raw_df), big.mark = ","), ncol(rv$raw_df)))
  })
  
  output$sidebar_pipeline_status <- renderUI({
    row_st <- function(ok, txt) div(style = "margin-bottom:4px;", span(class = paste("bb-status-dot", if (ok) "ready" else "")), span(txt))
    div(class = "bb-pipeline-status", row_st(!is.null(rv$raw_df), "Data Loaded"), row_st(!is.null(rv$prep), "Preprocessed"), row_st(!is.null(rv$result), "Models Trained"))
  })
  
  # قراءة ملفات الداتا أو الديمو
  load_dataframe <- function(df, name) {
    updateCheckboxInput(session, "prep_remove_dups", value = TRUE)
    rv$raw_df <- df; rv$dataset_name <- name; rv$health <- compute_data_health(df)
    rv$prep <- NULL; rv$prep_settings <- NULL; rv$result <- NULL; rv$local_xai <- NULL; rv$local_pred_summary <- NULL
    cols <- names(df); nums <- cols[vapply(df, is.numeric, logical(1))]
    updateSelectInput(session, "eda_col", choices = cols, selected = if (length(nums) > 0) nums[1] else cols[1])
    updateSelectInput(session, "prep_target", choices = cols, selected = cols[length(cols)])
  }
  
  observeEvent(input$dataset_file, {
    req(input$dataset_file)
    ext <- tolower(tools::file_ext(input$dataset_file$name))
    tmp <- tempfile(fileext = paste0(".", ext)); file.copy(input$dataset_file$datapath, tmp, overwrite = TRUE)
    on.exit(unlink(tmp), add = TRUE)
    tryCatch({ load_dataframe(read_dataset(tmp), input$dataset_file$name); showNotification("Dataset loaded!", type = "message") },
             error = function(e) showNotification(conditionMessage(e), type = "error"))
  })
  
  observeEvent(input$demo_titanic, {
    tit <- as.data.frame(datasets::Titanic, stringsAsFactors = FALSE)
    tit <- tit[rep(seq_len(nrow(tit)), tit$Freq), c("Class", "Sex", "Age", "Survived")]; rownames(tit) <- NULL
    load_dataframe(tit, "Titanic_Demo.csv"); updateCheckboxInput(session, "prep_remove_dups", value = FALSE)
  })
  
  observeEvent(input$demo_iris, {
    df <- datasets::iris; df$Species <- as.character(df$Species); load_dataframe(df, "Iris_Demo.csv")
  })
  
  observeEvent(input$demo_air, {
    load_dataframe(datasets::airquality, "Airquality_Demo.csv"); updateSelectInput(session, "prep_target", selected = "Ozone")
  })
  
  # مؤشرات اللوحة الرئيسية (Dashboard KPIs)
  output$dashboard_kpis <- renderUI({
    r_v <- if (is.null(rv$raw_df)) 0 else nrow(rv$raw_df)
    c_v <- if (is.null(rv$raw_df)) 0 else ncol(rv$raw_df)
    h_v <- if (is.null(rv$health)) 0 else rv$health$score
    top_v <- "—"
    if (!is.null(rv$result)) {
      comp <- compare_models(rv$result)
      top_v <- if (rv$result$task == "classification") paste0(round(comp$Test_Accuracy[1] * 100, 1), "%") else round(comp$Test_RMSE[1], 3)
    }
    hint <- if (is.null(rv$result)) "Pending" else paste(
      if (rv$result$task == "classification") "Test accuracy:" else "Test RMSE (lower is better):", comp$Model[1])
    kpi_row(kpi("Rows", r_v), kpi("Columns", c_v),
            kpi("Health Score", paste0(h_v, "/100")), kpi("Best Model Score", top_v, hint))
  })
  
  output$dashboard_chart_or_guide <- renderUI({
    if (is.null(rv$result)) p(style = "color:var(--bb-text-muted);padding:25px 0;", "Upload data and train 2+ models to see live rankings.")
    else plotlyOutput("dash_perf_plot", height = "300px")
  })
  output$dash_perf_plot <- renderPlotly({ req(rv$result); plotly_model_comparison(rv$result, current_theme()) })
  
  render_health_cards <- function(health_obj) {
    lapply(health_obj$findings, function(f) {
      cls <- if (f$level == "warning") "bb-insight-box warning" else if (f$level == "info") "bb-insight-box info" else "bb-insight-box"
      div(class = cls,
          div(style = "font-weight:700;font-size:13.5px;", f$title),
          div(style = "font-size:12.5px;color:var(--bb-text-muted);margin-top:2px;", f$explanation),
          div(style = "font-size:12px;color:var(--bb-accent);margin-top:4px;font-weight:600;", paste("Advice:", f$advice)))
    })
  }
  
  output$dashboard_health_summary <- renderUI({
    if (is.null(rv$health)) return(p(style = "color:var(--bb-text-muted);", "No dataset loaded yet."))
    render_health_cards(rv$health)
  })
  
  output$upload_overview_kpis <- renderUI({
    if (is.null(rv$raw_df)) {
      return(p(style = "color:var(--bb-text-muted);padding:18px 0;", "Upload a CSV/Excel file or click Titanic, Iris, or Airquality to inspect dataset metrics."))
    }
    ov <- data_overview(rv$raw_df); md <- missing_duplicates(rv$raw_df)
    kpi_row(kpi("Rows", format(ov$rows, big.mark = ",")), kpi("Columns", ov$columns),
            kpi("Missing", md$total_missing), kpi("Duplicates", md$duplicate_count))
  })
  output$upload_dtypes_tbl <- renderDT({ req(rv$raw_df); bb_dt(data_overview(rv$raw_df)$data_types, page_len = 7, dom_str = "tp") })
  output$upload_preview_tbl <- renderDT({ req(rv$raw_df); bb_dt(utils::head(rv$raw_df, 50), page_len = 7, dom_str = "ftip") })
  
  make_guard <- function(msg) div(class = "bb-card", style = "text-align:center;padding:30px;", h4(msg))
  output$analysis_guard <- renderUI({ if (is.null(rv$raw_df)) make_guard("📁 Upload a dataset first.") })
  output$prep_guard     <- renderUI({ if (is.null(rv$raw_df)) make_guard("📁 Upload a dataset first.") })
  output$train_guard    <- renderUI({ if (is.null(rv$prep)) make_guard("🧹 Complete Preprocessing first.") })
  output$xai_guard      <- renderUI({ if (is.null(rv$result)) make_guard("🏆 Train models first.") })
  output$err_guard      <- renderUI({ if (is.null(rv$result)) make_guard("🏆 Train models first.") })
  
  output$analysis_dup_badge <- renderUI({
    req(rv$raw_df); md <- missing_duplicates(rv$raw_df)
    div(class = if (md$total_missing > 0 || md$duplicate_count > 0) "bb-insight-box warning" else "bb-insight-box",
        sprintf("Total Missing: %d | Duplicate Rows: %d (%.1f%%)", md$total_missing, md$duplicate_count, md$duplicate_percentage))
  })
  output$analysis_missing_tbl <- renderDT({ req(rv$raw_df); bb_dt(missing_duplicates(rv$raw_df)$missing, page_len = 6, dom_str = "tp") })
  output$analysis_advice_ui <- renderUI({ req(rv$health); render_health_cards(rv$health) })
  output$analysis_stats_tbl <- renderDT({
    req(rv$raw_df); st <- statistical_summary(rv$raw_df)
    if (is.null(st)) return(bb_dt(data.frame(Message = "No numeric columns."), page_len = 5, dom_str = "t"))
    bb_dt(st, page_len = 7, dom_str = "ftip")
  })
  output$eda_var_plot <- renderPlotly({ req(rv$raw_df, input$eda_col); plotly_distribution(rv$raw_df, input$eda_col, input$eda_bins, current_theme()) })
  output$eda_corr_plot <- renderPlotly({
    req(rv$raw_df); p <- plotly_correlation(rv$raw_df, current_theme())
    if (is.null(p)) plotly_bb_layout(plotly::plot_ly(), current_theme()) else p
  })
  
  observeEvent(list(rv$raw_df, input$prep_target), {
    req(rv$raw_df, input$prep_target)
    preds <- setdiff(names(rv$raw_df), input$prep_target)
    updateSelectizeInput(session, "prep_drop_cols", choices = preds, selected = intersect(preds, rv$health$high_card_cols))
  })
  output$prep_task_suggestion <- renderUI({
    req(rv$raw_df, input$prep_target)
    sug <- tryCatch(suggest_task_type(rv$raw_df[[input$prep_target]]), error = function(e) NULL)
    if (is.null(sug)) return(div(class = "bb-insight-box warning", "Invalid target"))
    div(class = "bb-insight-box", HTML(sprintf("Detected: <strong>%s</strong> (%s)", toupper(sug$task), sug$reason)))
  })
  
  default_model_selection <- function(avail_models, n_train) {
    if (n_train > 5000) setdiff(avail_models, "KNN") else avail_models
  }
  
  observeEvent(input$run_prep_btn, {
    req(rv$raw_df, input$prep_target)
    df_sub <- rv$raw_df[, setdiff(names(rv$raw_df), input$prep_drop_cols), drop = FALSE]
    tryCatch({
      prep <- prepare_ml_data(df_sub, target = input$prep_target, test_size = input$prep_test_size,
                              seed = input$prep_seed, numeric_method = input$prep_num_method,
                              categorical_method = input$prep_cat_method, scaling = input$prep_scaling,
                              remove_duplicate_rows = input$prep_remove_dups)
      rv$prep <- prep; rv$result <- NULL
      rv$prep_settings <- list(target = input$prep_target, drop_cols = as.character(input$prep_drop_cols),
                               test_size = input$prep_test_size, seed = input$prep_seed,
                               numeric_method = input$prep_num_method, categorical_method = input$prep_cat_method,
                               scaling = input$prep_scaling, remove_duplicates = isTRUE(input$prep_remove_dups))
      rv$local_xai <- NULL; rv$local_pred_summary <- NULL
      updateSelectInput(session, "train_task", selected = "auto")
      models <- available_models(suggest_task_type(prep$y_train)$task)$Model
      updateCheckboxGroupInput(session, "train_models_chk", choices = models,
                               selected = default_model_selection(models, nrow(prep$x_train)))
      showNotification("Preprocessing done!", type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })
  
  output$prep_result_ui <- renderUI({
    if (is.null(rv$prep)) return(div(class = "bb-card", style = "text-align:center;padding:35px;", h4("Click 'Prepare Data' to split & clean.")))
    s <- rv$prep$summary
    tagList(
      kpi_row(kpi("Train", s$train_rows), kpi("Test", s$test_rows),
              kpi("Features", s$final_predictor_count), kpi("NAs Left", s$missing_values_remaining)),
      fluidRow(class = "bb-equal-row",
               column(5, bb_card("📋", "What Happened?", "Exact log of every cleaning action applied.",
                                 div(class = "bb-insight-box", sprintf("Removed %d duplicate row(s)", s$duplicates_removed)),
                                 div(class = "bb-insight-box", sprintf("Removed %d row(s) missing target", s$rows_without_target_removed)),
                                 div(class = "bb-insight-box", sprintf("Encoded %d text column(s) into numeric features", length(s$encoded_columns))),
                                 div(class = "bb-insight-box", sprintf("Scaling: %s | NAs Left: %d", s$scaling, s$missing_values_remaining)))),
               column(7, bb_card("🧹", "Processed Data Preview", "Cleaned, encoded, and scaled training rows.",
                                 div(class = "bb-dt-scroll", DTOutput("prep_preview_tbl"))))
      )
    )
  })
  output$prep_preview_tbl <- renderDT({ req(rv$prep); bb_dt(utils::head(rv$prep$train_data, 25), page_len = 6, dom_str = "tp") })
  
  # الموديلات المناسبة لنوع المشكلة
  set_models <- function(all = FALSE) {
    req(rv$prep)
    task <- input$train_task
    if (task == "auto") task <- suggest_task_type(rv$prep$y_train)$task
    models <- available_models(task)$Model
    selected <- if (all) models else default_model_selection(models, nrow(rv$prep$x_train))
    updateCheckboxGroupInput(session, "train_models_chk", choices = models, selected = selected)
  }
  observeEvent(input$train_task, set_models())
  observeEvent(input$select_all_models_btn, set_models(all = TRUE))
  
  output$train_speed_tip <- renderUI({
    req(rv$prep)
    if (nrow(rv$prep$x_train) > 5000) {
      div(class = "bb-insight-box warning", style = "font-size:12px;",
          "⚡ Large dataset: KNN is unchecked by default for speed (other models finish fast).")
    }
  })
  
  observeEvent(input$run_train_btn, {
    req(rv$prep)
    if (length(input$train_models_chk) < 2) {
      showNotification("Please select at least 2 models to compare!", type = "warning", duration = 5)
      return()
    }
    tryCatch({
      res <- withProgress(message = "Training Models...", value = 0, {
        train_models(rv$prep, task = input$train_task, models = input$train_models_chk,
                     cv_folds = input$train_cv, tune = isTRUE(input$train_tune), seed = input$train_seed,
                     progress = function(name, i, total) incProgress(1 / total, detail = name))
      })
      rv$result <- res; rv$local_xai <- NULL; rv$local_pred_summary <- NULL
      m_names <- names(res$models); best_m <- compare_models(res)$Model[1]
      updateRadioButtons(session, "xai_model", choices = m_names, selected = best_m, inline = TRUE)
      updateRadioButtons(session, "err_model", choices = m_names, selected = best_m, inline = TRUE)
      updateNumericInput(session, "xai_row_id", max = nrow(res$data$x_test), value = 1)
      comp <- compare_models(res)
      sc <- if (res$task == "classification") sprintf("Acc: %.1f%%", comp$Test_Accuracy[1] * 100) else sprintf("RMSE: %.3f", comp$Test_RMSE[1])
      rv$history <- rbind(rv$history, data.frame(Run = nrow(rv$history) + 1L, Dataset = rv$dataset_name %||% "Data",
                                                 Target = res$target, Task = res$task, Best_Model = best_m,
                                                 Score = sc, Time = format(Sys.time(), "%H:%M:%S"), stringsAsFactors = FALSE))
      showNotification(paste("Done! Winner:", best_m), type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })
  
  output$train_warnings_ui <- renderUI({
    req(rv$result)
    lapply(names(rv$result$failed), function(nm) div(class = "bb-insight-box warning", paste(nm, "skipped:", rv$result$failed[[nm]])))
  })
  
  output$train_top_ui <- renderUI({
    if (is.null(rv$result)) return(div(class = "bb-card", style = "text-align:center;padding:40px;height:100%;", h4("Select 2+ models on the left and click Train.")))
    best_m <- compare_models(rv$result)$Model[1]
    div(
      style = "display:flex;flex-direction:column;height:100%;",
      div(class = "bb-insight-box", HTML(sprintf("🏆 <strong>Best Model: %s</strong> &nbsp;|&nbsp; Trained: <strong>%d models</strong> &nbsp;|&nbsp; Task: <strong>%s</strong>",
                                                 best_m, length(rv$result$models), toupper(rv$result$task)))),
      fluidRow(class = "bb-equal-row", style = "flex:1;",
               column(6, bb_card("🏆", "Test Ranking", "Test scores. The winner is picked by cross-validation.", plotlyOutput("comp_bar_plot", height = "290px"))),
               column(6, bb_card("📊", "Train vs CV vs Test", "Visual comparison across all 3 splits.", plotlyOutput("comp_split_plot", height = "290px")))
      )
    )
  })
  
  output$train_bottom_ui <- renderUI({
    req(rv$result)
    fluidRow(class = "bb-stagger bb-equal-row",
             column(5, bb_card("⚖️", "Overfitting Check", "Compares Train vs Test scores.", div(class = "bb-dt-scroll", DTOutput("comp_overfit_tbl")))),
             column(7, bb_card("📋", "Full Metrics Table", "CV, Train, Test metrics and speed.", div(class = "bb-dt-scroll", DTOutput("train_summary_tbl"))))
    )
  })
  
  output$comp_bar_plot <- renderPlotly({ req(rv$result); plotly_model_comparison(rv$result, current_theme()) })
  output$comp_split_plot <- renderPlotly({ req(rv$result); plotly_train_vs_test(rv$result, current_theme()) })
  output$comp_overfit_tbl <- renderDT({ req(rv$result); d <- detect_overfitting(rv$result)
  if (rv$result$task == "regression") names(d)[2] <- "Test_Train_RMSE_Ratio"
  bb_dt(d, page_len = 8, dom_str = "t") })
  output$train_summary_tbl <- renderDT({ req(rv$result); bb_dt(compare_models(rv$result), page_len = 8, dom_str = "tip") })
  
  observeEvent(list(input$xai_model, input$xai_dataset), { rv$local_xai <- NULL; rv$local_pred_summary <- NULL })
  
  observeEvent(input$xai_dataset, {
    req(rv$result)
    updateNumericInput(session, "xai_row_id", value = 1, max = nrow(rv$result$data[[paste0("x_", input$xai_dataset)]]))
  })
  
  xai_imp <- reactive({
    req(rv$result, input$xai_model, nzchar(input$xai_model), input$xai_model %in% names(rv$result$models))
    get_feature_importance(rv$result, input$xai_model, dataset = input$xai_dataset, repeats = 5)
  })
  output$xai_imp_plot <- renderPlotly({ req(xai_imp()); plotly_feature_importance(xai_imp(), input$xai_model, current_theme()) })
  output$xai_imp_tbl <- renderDT({ req(xai_imp()); bb_dt(xai_imp(), page_len = 5, dom_str = "tp") })
  
  output$xai_custom_inputs_ui <- renderUI({
    req(rv$prep)
    preds <- rv$prep$summary$original_predictors
    cats <- rv$prep$preprocessing_parameters$encoding_levels
    imps <- rv$prep$preprocessing_parameters$imputation
    ctrls <- lapply(preds, function(col) {
      id <- paste0("custom_obs_", make.names(col))
      if (col %in% names(cats)) {
        lv <- setdiff(cats[[col]], "__OTHER__")
        selectInput(id, col, choices = lv, selected = imps[[col]] %||% lv[1])
      } else {
        v <- suppressWarnings(as.numeric(imps[[col]])); if (is.na(v)) v <- 0
        numericInput(id, col, value = round(v, 2))
      }
    })
    div(style = "max-height:200px;overflow-y:auto;margin-bottom:8px;", ctrls)
  })
  
  observeEvent(input$run_xai_local_btn, {
    req(rv$result, input$xai_model, nzchar(input$xai_model), input$xai_row_id)
    tryCatch({
      x_df <- rv$result$data[[paste0("x_", input$xai_dataset)]]
      r <- max(1, min(as.integer(input$xai_row_id), nrow(x_df)))
      rv$local_xai <- withProgress(message = "Explaining...", value = 0.5, { safe_explain_prediction(rv$result, input$xai_model, row = r, dataset = input$xai_dataset) })
      pt <- rv$result$predictions[[input$xai_dataset]][[input$xai_model]]
      rv$local_pred_summary <- if (rv$result$task == "classification") {
        sprintf("Model: <strong>%s</strong> | Row #%d | Actual: <strong>%s</strong> | Predicted: <strong>%s</strong>", input$xai_model, r, pt$actual[r], pt$predicted[r])
      } else sprintf("Model: <strong>%s</strong> | Row #%d | Actual: <strong>%.2f</strong> | Predicted: <strong>%.2f</strong>", input$xai_model, r, pt$actual[r], pt$predicted[r])
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })
  
  observeEvent(input$run_xai_custom_btn, {
    req(rv$result, rv$prep, input$xai_model, nzchar(input$xai_model))
    tryCatch({
      preds <- rv$prep$summary$original_predictors
      raw_v <- lapply(preds, function(col) input[[paste0("custom_obs_", make.names(col))]])
      names(raw_v) <- preds
      obs <- transform_new_observation(raw_v, rv$prep)
      mod <- rv$result$models[[input$xai_model]]
      rv$local_pred_summary <- if (rv$result$task == "classification") {
        sprintf("Model: <strong>%s</strong> | Predicted: <strong>%s</strong>", input$xai_model, as.character(predict_ml_model(mod, obs, type = "class")))
      } else sprintf("Model: <strong>%s</strong> | Predicted: <strong>%.3f</strong>", input$xai_model, predict_ml_model(mod, obs, type = "response"))
      rv$local_xai <- withProgress(message = "Explaining...", value = 0.5, { safe_explain_prediction(rv$result, input$xai_model, dataset = input$xai_dataset, new_obs = obs) })
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })
  
  output$xai_local_pred_banner <- renderUI({ req(rv$local_pred_summary); div(class = "bb-insight-box", HTML(rv$local_pred_summary),
                                                                             if (isTRUE(rv$result$task == "classification" && length(rv$result$class_levels) == 2))
                                                                               div(paste("The chart explains the probability of class:", rv$result$class_levels[2]))
                                                                             else if (isTRUE(rv$result$task == "classification" && length(rv$result$class_levels) > 2))
                                                                               div("The chart explains the probability of the predicted class.")) })
  output$xai_local_plot <- renderPlot({
    req(rv$local_xai, rv$prep, rv$result)
    ex <- rv$local_xai$explanation
    if (rv$result$task == "classification" && length(rv$result$class_levels) > 2) {
      # صف الـ prediction في DALEX اسمه في عمود variable مش variable_name
      last <- ex[as.character(ex$variable) == "prediction" | as.character(ex$variable_name) == "prediction", , drop = FALSE]
      if (nrow(last) > 0) {
        best <- as.character(last$label[which.max(last$cumulative)])
        ex <- ex[as.character(ex$label) == best, , drop = FALSE]
      }
    }
    sc <- rv$prep$preprocessing_parameters$scaling
    v <- as.character(ex$variable)
    for (col in names(sc)) {
      i <- which(as.character(ex$variable_name) == col)
      if (!length(i)) next
      z <- rv$local_xai$observation[[col]]
      k <- sc[[col]]
      orig <- if (!is.null(k$center)) z * k$scale + k$center else z * k$range + k$min
      v[i] <- paste(col, "=", round(orig, 2))
    }
    ex$variable <- v
    p <- plot(ex)
    if (inherits(p, "ggplot")) {
      p <- p + ggplot2::theme(
        plot.margin = ggplot2::margin(12, 42, 12, 12),
        plot.background = ggplot2::element_rect(fill = "#F5F3FF", color = NA),
        panel.background = ggplot2::element_rect(fill = "#F5F3FF", color = NA)
      )
    }
    p
  }, res = 110, bg = "transparent")
  
  output$err_visuals_ui <- renderUI({
    req(rv$result, input$err_model, nzchar(input$err_model), input$err_model %in% names(rv$result$models))
    if (rv$result$task == "classification") {
      tagList(
        fluidRow(class = "bb-stagger bb-equal-row",
                 column(6, bb_card("🟦", "Confusion Matrix", "Compares actual vs predicted classes.", plotlyOutput("err_cm_plot", height = "340px"))),
                 column(6, bb_card("📈", "ROC Curve & AUC", "Measures class separation (closer to 1.0 = better).", plotlyOutput("err_roc_plot", height = "340px")))
        ),
        fluidRow(class = "bb-stagger bb-equal-row",
                 column(5, bb_card("🎯", "Per-Class Metrics", "Precision, Recall & F1 for each class.", div(class = "bb-dt-scroll", DTOutput("err_per_class_tbl")))),
                 column(7, bb_card("⚠️", "Misclassified Cases", "Hardest mistakes with highest confidence.", div(class = "bb-dt-scroll", DTOutput("err_worst_tbl"))))
        )
      )
    } else {
      tagList(
        fluidRow(class = "bb-stagger bb-equal-row",
                 column(6, bb_card("📉", "Actual vs Predicted", "Points close to the dashed line are accurate.", plotlyOutput("err_avp_plot", height = "340px"))),
                 column(6, bb_card("〰️", "Residual Plot", "Errors should scatter around zero.", plotlyOutput("err_resid_plot", height = "340px")))
        ),
        bb_card("⚠️", "Largest Prediction Errors", "Rows with the biggest gap from true values.", div(class = "bb-dt-scroll", DTOutput("err_worst_tbl")))
      )
    }
  })
  
  picked <- function() req(rv$result, input$err_model %in% names(rv$result$models))
  output$err_cm_plot <- renderPlotly({ picked(); plotly_confusion_matrix(rv$result, input$err_model, input$err_dataset, current_theme()) })
  output$err_roc_plot <- renderPlotly({
    picked()
    r <- plotly_roc_curve(rv$result, input$err_model, input$err_dataset, current_theme())
    if (is.null(r)) plotly_bb_layout(plotly::plot_ly(), current_theme()) else r
  })
  output$err_per_class_tbl <- renderDT({ picked(); bb_dt(get_per_class_metrics(rv$result, input$err_model, input$err_dataset), page_len = 8, dom_str = "t") })
  output$err_avp_plot <- renderPlotly({ picked(); plotly_avp(rv$result, input$err_model, input$err_dataset, current_theme()) })
  output$err_resid_plot <- renderPlotly({ picked(); plotly_residuals(rv$result, input$err_model, input$err_dataset, current_theme()) })
  output$err_worst_tbl <- renderDT({
    picked(); w <- get_worst_errors(rv$result, input$err_model, input$err_dataset)
    if (nrow(w) == 0) return(bb_dt(data.frame(Message = "No errors!"), page_len = 5, dom_str = "t"))
    bb_dt(w, page_len = 6, dom_str = "tp")
  })
  
  output$report_ready_ui <- renderUI({
    if (is.null(rv$result)) return(div(class = "bb-insight-box", "Train models first to generate report."))
    downloadButton("download_report_btn", "Download Full Report (HTML)", class = "btn-bb-primary")
  })
  output$download_report_btn <- downloadHandler(
    filename = function() paste0("DATAVIA_Report_", format(Sys.time(), "%Y%m%d_%H%M"), ".html"),
    content = function(file) {
      tryCatch(
        generate_bb_report(file, rv$dataset_name %||% "Data", rv$raw_df, rv$health, rv$prep, rv$result, input$xai_model),
        error = function(e) {
          # لو حصل أي خطأ، نحمّل صفحة فيها الرسالة بدل صفحة الخطأ
          writeLines(paste0("<!DOCTYPE html><html><body style='font-family:sans-serif;padding:40px'>",
                            "<h2>DATAVIA report could not be generated</h2><p>",
                            htmltools::htmlEscape(conditionMessage(e)), "</p></body></html>"), file)
        })
    },
    contentType = "text/html"
  )
  
  # Export Kit: الداتا النظيفة + الإعدادات + الموديلات + أكواد R جاهزة
  output$export_kit_ui <- renderUI({
    if (is.null(rv$prep)) return(div(class = "bb-insight-box", "Run Preprocessing first to unlock the export kit."))
    item <- function(ok, txt) div(class = paste("bb-export-item", if (ok) "ready" else ""), span(class = "bb-export-mark", if (ok) "✓" else "…"), span(txt))
    tagList(
      div(class = "bb-export-list",
          item(TRUE, "Cleaned train / test data (CSV)"),
          item(TRUE, "Preprocessing settings, parameters & cleaning log"),
          item(TRUE, "Analysis tables: missing values, stats, correlations"),
          item(!is.null(rv$result), "Trained models, comparison & predictions"),
          item(TRUE, if (is.null(rv$result)) "R script to reproduce preprocessing" else "R scripts: preprocess, retrain, predict")),
      div(class = "bb-card-actions",
          downloadButton("download_kit_btn", "Download Export Kit (ZIP)", class = "btn-bb-primary"),
          downloadButton("download_clean_train_btn", "Train CSV", class = "btn-bb-secondary btn-sm"),
          downloadButton("download_clean_test_btn", "Test CSV", class = "btn-bb-secondary btn-sm"))
    )
  })
  kit_base_name <- function() paste0("DATAVIA_", tools::file_path_sans_ext(gsub("[^A-Za-z0-9_.-]+", "_", rv$dataset_name %||% "Data")))
  output$download_kit_btn <- downloadHandler(
    filename = function() paste0(kit_base_name(), "_Export_Kit_", format(Sys.time(), "%Y%m%d_%H%M"), ".zip"),
    content = function(file) {
      req(rv$prep)
      withProgress(message = "Building export kit...", value = 0.5, {
        build_export_kit(file, rv$dataset_name %||% "Data", rv$raw_df, rv$health, rv$prep, rv$prep_settings, rv$result)
      })
    },
    contentType = "application/zip"
  )
  output$download_clean_train_btn <- downloadHandler(
    filename = function() paste0(kit_base_name(), "_clean_train.csv"),
    content = function(file) { req(rv$prep); utils::write.csv(rv$prep$train_data, file, row.names = FALSE, fileEncoding = "UTF-8") }
  )
  output$download_clean_test_btn <- downloadHandler(
    filename = function() paste0(kit_base_name(), "_clean_test.csv"),
    content = function(file) { req(rv$prep); utils::write.csv(rv$prep$test_data, file, row.names = FALSE, fileEncoding = "UTF-8") }
  )
  output$exp_history_tbl <- renderDT({ bb_dt(rv$history, page_len = 7, dom_str = "tp") })
}

shinyApp(ui = ui, server = server)