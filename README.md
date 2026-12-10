<div align="center">

# 🚀 DATAVIA — Smart ML & Explainable AI Platform

<img src="https://img.shields.io/badge/R-4.2%2B-blue?style=for-the-badge&logo=R&logoColor=white" />
<img src="https://img.shields.io/badge/Shiny-Web%20App-orange?style=for-the-badge&logo=tableau&logoColor=white" />
<img src="https://img.shields.io/badge/XAI-DALEX-purple?style=for-the-badge&logo=artificial-intelligence&logoColor=white" />
<img src="https://img.shields.io/badge/License-MIT-green?style=for-the-badge" />

*Clean it, train it, explain it — Understand your model.*

</div>

---

## 🌟 About The Project
**DATAVIA** is an interactive, end-to-end machine learning platform built entirely in **R and Shiny**. It helps users bridge the gap between raw datasets and explainable AI insights without writing complex code from scratch. 

Whether you are performing Exploratory Data Analysis (EDA), training classification or regression models, inspecting model performance, or interpreting black-box predictions using **XAI (DALEX)**, DATAVIA handles it all in a sleek, responsive GUI.

---

## 🛠️ Built With
* **Language:** R
* **GUI Framework:** Shiny & bslib
* **Machine Learning:** base R, rpart, ranger, e1071, nnet, nnet::multinom
* **Explainable AI:** DALEX
* **Visualization:** ggplot2 & Plotly
* **Frontend:** HTML5, CSS3, JavaScript

---

## 🚀 Core Features
1. **📁 Smart Dataset Upload & Health Check:** Instant detection of missing values, duplicates, and dataset health score with smart recommendations.
2. **📊 Advanced EDA:** Interactive distribution plots, correlation heatmaps, and statistical summaries.
3. **🧹 Safe Data Preprocessing:** Leakage-free pipeline for imputation, one-hot encoding, feature scaling, and train/test splitting.
4. **🏆 Model Lab & Comparison:** Train multiple algorithms simultaneously, evaluate via Cross-Validation, and check for overfitting.
5. **🔍 Explainable AI (XAI):** Global feature importance and local instance explanations ("Why this prediction?").
6. **🎯 Error Analysis:** Confusion matrices, ROC-AUC curves, residual plots, and misclassified case inspections.
7. **🧰 Export Kit:** Download cleaned datasets, model objects (`.rds`), and fully reproducible R scripts (`.R`) to run outside the app.

---

## 📂 Project Architecture
```text
DATAVIA/
├── app.R                  # Main Shiny Application (GUI & Server)
├── functions/             # Core backend engines
│   ├── analysis.R         # EDA & Data inspection
│   ├── preprocessing.R    # Safe ML pipeline & splitting
│   ├── training.R         # ML algorithms & Cross-Validation
│   └── explainability.R   # DALEX XAI & metrics
├── modules/               # UI modules & diagnostics
│   ├── error_analysis.R   # Diagnostics & health checks
│   └── reports.R          # HTML report generation
└── www/                   # Assets
    ├── style.css          # Custom modern dark/light UI styling
    └── scripts.js         # 3D interactive robot & canvas animations
