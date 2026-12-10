# DATAVIA

**An interactive R Shiny workbench for training, comparing and explaining machine learning models — no code required.**

Upload a CSV or Excel file, pick the column you want to predict, and DATAVIA takes it from there: it profiles the data, cleans it without leaking test information into training, trains several models side by side with cross-validation, and then shows *why* each model makes the predictions it does. When you're done, you can download a printable report and a ZIP with the cleaned data, the trained models and R scripts that reproduce every step outside the app.

![Welcome screen](docs/screenshots/welcome.png)

---

## Contents

- [Motivation](#motivation)
- [What it does](#what-it-does)
- [Screenshots](#screenshots)
- [Getting started](#getting-started)
- [Project structure](#project-structure)
- [How the pipeline works](#how-the-pipeline-works)
- [Design decisions](#design-decisions)
- [Supported models and metrics](#supported-models-and-metrics)
- [Export kit](#export-kit)
- [Known limitations](#known-limitations)
- [License](#license)

---

## Motivation

Most ML tutorials stop at "the accuracy is 87%". That number on its own doesn't tell you whether the model is overfitting, which features it actually relies on, or where it fails. DATAVIA walks through the whole workflow and keeps the reasoning visible at every step, so the result is something you can defend, not just a score.

## What it does

The app is organised as a nine-step workflow. Each page unlocks once the previous step is done, and a status panel in the sidebar shows where you are.

| Page | What happens there |
|---|---|
| **Upload Data** | Load a CSV/XLSX file (up to 50 MB) or one of three demo datasets: Titanic, Iris, Airquality. |
| **Dashboard** | Row/column counts, a data health score out of 100, and a live ranking of trained models. |
| **Data Analysis** | Distributions, correlation heatmap, missing values per column, duplicates and summary statistics. |
| **Preprocessing** | Choose the target, drop columns, pick imputation and scaling, set the test ratio and seed. |
| **Train & Compare** | Train two or more models with k-fold CV and optional grid-search tuning. |
| **Explain AI** | Permutation feature importance, plus a break-down explanation for any single row or a custom input. |
| **Error Analysis** | Confusion matrix, ROC/AUC and per-class metrics for classification; actual-vs-predicted and residual plots for regression. |
| **Reports** | A self-contained HTML report, the export kit (ZIP) and a history of every training run in the session. |

The data health check flags missing values, duplicate rows, constant columns, ID-like text columns and columns where more than 5% of values fall outside 1.5 × IQR. Each finding comes with a concrete suggestion, and ID-like columns are pre-selected for removal in the Preprocessing step.

## Screenshots

| Train & Compare | Explain AI |
|---|---|
| ![Training](docs/screenshots/training.png) | ![Explain](docs/screenshots/explain.png) |

| Error Analysis | Dark mode |
|---|---|
| ![Errors](docs/screenshots/errors.png) | ![Dark mode](docs/screenshots/dark.png) |

## Getting started

### Requirements

- R 4.1 or newer (the code uses the native `|>` pipe)
- RStudio is optional but convenient

### Install the packages

```r
install.packages(c(
  "shiny", "bslib", "DT", "plotly", "ggplot2", "DALEX", "htmltools",
  "readr", "readxl", "jsonlite",
  "nnet", "rpart", "ranger", "e1071", "pROC", "zip"
))
```

The first row is required for the app to start. The second row unlocks individual algorithms and features; if one of them is missing, the app still runs and shows a notification telling you exactly what to install.

### Run the app

```r
shiny::runApp("path/to/DATAVIA")
```

or open `app.R` in RStudio and click **Run App**.

## Project structure

```
DATAVIA/
├── app.R                     # UI, server logic and shared helpers
├── functions/
│   ├── analysis.R            # reading files, overview, missing values, statistics, correlation
│   ├── preprocessing.R       # leakage-safe cleaning, encoding, scaling and train/test split
│   ├── training.R            # model catalogue, CV, tuning, prediction and metrics
│   └── explainability.R      # model comparison, permutation importance, DALEX, overfitting check
├── modules/
│   ├── error_analysis.R      # interactive plotly charts + preparing a single new observation
│   ├── reports.R             # self-contained HTML report generator
│   └── export_kit.R          # ZIP export with data, models and generated R scripts
└── www/
    ├── style.css             # theme (light/dark), layout and the animated mascot
    └── scripts.js            # theme switching, navigation, sidebar and mascot behaviour
```

The `functions/` files contain no Shiny code at all. They can be sourced in a plain R session and used on their own:

```r
source("functions/analysis.R")
source("functions/preprocessing.R")
source("functions/training.R")
source("functions/explainability.R")

df     <- read_dataset("data.csv")
prep   <- prepare_ml_data(df, target = "Survived")
result <- train_models(prep, models = c("Random Forest", "Logistic Regression"))

result$summary
get_feature_importance(result, "Random Forest")
```

## How the pipeline works

```
read_dataset()            raw data.frame
      │
prepare_ml_data()         x_train / y_train / x_test / y_test + fitted parameters
      │
train_models()            fitted models, CV results, predictions, summary table
      │
      ├── get_feature_importance() / explain_prediction()
      ├── plotly_*()                  charts in the UI
      ├── generate_bb_report()        HTML report
      └── build_export_kit()          ZIP
```

The server keeps a single `reactiveValues` object as the source of truth. Whenever an upstream step changes, everything downstream is cleared: uploading a new file drops the old preprocessing and models, and re-running preprocessing drops the old models. This prevents the UI from ever showing results that no longer match the data.

## Design decisions

A few choices that are easy to miss but matter for the results:

**Split first, then clean.** `prepare_ml_data()` splits the data before learning anything from it. Imputation values, category levels and scaling parameters are all computed on the training set only and then applied to the test set. Fitting them on the full dataset would leak information from the test set and inflate the scores.

**Unseen categories don't crash the model.** Every categorical column gets an extra `__OTHER__` level. Any value that appears in the test set (or in a custom input) but not in training is mapped to it, so the encoded columns always line up.

**The winner is chosen by cross-validation, not by the test set.** Models are ranked on CV accuracy (classification) or CV RMSE (regression). The test set stays a final, independent check. Picking the best model on test scores would quietly turn the test set into a validation set.

**Stratified folds.** For classification, each class is distributed across folds separately, so a rare class can't end up missing from a fold. The number of folds is also capped at the size of the smallest class.

**KNN is implemented from scratch.** Distances are computed in vectorised form, using the identity ‖a − b‖² = ‖a‖² + ‖b‖² − 2a·b, in chunks of 500 rows to keep memory in check. When evaluating on the training set, each row is excluded from its own neighbourhood; otherwise KNN would always report a near-perfect training score.

**One prediction interface for six algorithms.** Each trained model is wrapped in a `bb_model` object that records the features it used, sanitised column names and class levels. `predict_ml_model()` hides the differences between `lm`, `glm`, `nnet`, `rpart`, `ranger`, `e1071` and the custom KNN, so the rest of the code never needs to know which algorithm it's dealing with.

**Explanations in the original units.** The break-down plot converts scaled values back to their original units before drawing, so the chart reads `Age = 29` instead of `Age = -0.53`.

**Failures stay local.** If one model or one CV fold fails, it is recorded and reported in the UI while the remaining models continue. Each section of the HTML report is built independently, so a single failing chart doesn't prevent the report from being generated.

## Supported models and metrics

| Model | Classification | Regression | Tunable | Backend |
|---|:---:|:---:|:---:|---|
| Linear Regression | | ✓ | | `stats::lm` |
| Logistic Regression | ✓ | | | `stats::glm` / `nnet::multinom` |
| Decision Tree | ✓ | ✓ | ✓ | `rpart` |
| Random Forest | ✓ | ✓ | ✓ | `ranger` |
| KNN | ✓ | ✓ | ✓ | custom |
| Naive Bayes | ✓ | | | `e1071` |

**Classification:** accuracy, macro precision, macro recall, macro F1, ROC/AUC (one-vs-rest for multiclass), confusion matrix.
**Regression:** RMSE, MAE, R².
**Overfitting check:** train-minus-test accuracy gap (> 0.10 flagged), or test/train RMSE ratio (> 1.5 flagged).

The task type is detected automatically. A text or logical target is treated as classification; a numeric target with at most 10 distinct whole-number values is also treated as classification. Everything else is treated as regression. You can override this on the training page.

## Export kit

The export kit is a single ZIP that lets you continue working without the app:

```
DATAVIA_Export_Kit/
├── README.md
├── data/            raw_data.csv, clean_train.csv, clean_test.csv, clean_full.csv
├── preprocessing/   settings.json, parameters.json, cleaning_log.txt
├── analysis/        data types, missing values, statistics, correlation matrix, health findings
├── models/          comparison, overfitting, feature importance, test predictions, *.rds models
└── code/
    ├── 01_preprocess.R        rebuilds the cleaning in base R with the same seed and settings
    ├── 02_train_model.R       retrains the best model with its tuned parameters
    ├── 03_use_saved_models.R  loads the exact models trained in the app
    └── datavia_functions/
```

The cleaned CSVs are already encoded and scaled, with the target as the last column, so they can be used directly in Python or any other tool.

## Known limitations

- The train/test split is random, not stratified, so very rare classes can end up entirely in one split. The app warns about this and drops test rows from unseen classes if they make up less than 20% of the test set.
- KNN prediction is O(n × m) in time and memory. It is unchecked by default for datasets with more than 5,000 training rows.
- Break-down explanations depend on the order in which features are added, so they should be read as one plausible decomposition rather than an exact attribution.
- Everything lives in the Shiny session. Closing the browser tab discards the data, the models and the experiment history unless you download the report or export kit first.

## License

Released under the MIT License. See [LICENSE](LICENSE) for details.
