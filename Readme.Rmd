---
title: "Readme"
output: html_document
---

# 🌍 UNICEF Global Child Welfare 

A complete, end-to-end data science project powered by the `unicefData` R package,
which interfaces directly with UNICEF's official SDMX API.

---

## 📁 Project Structure

```
unicef_project/
├── README.md
├── run_all.R                  ← Master script — runs everything in order
├── R/
│   ├── 00_setup.R             ← Install packages, set global config
│   ├── 01_data_pull.R         ← Pull data via unicefData API
│   ├── 02_data_cleaning.R     ← Clean, reshape, validate data
│   ├── 03_eda.R               ← Exploratory Data Analysis + plots
│   ├── 04_modelling.R         ← Regression, clustering, feature importance
│   └── 05_report.Rmd          ← Full R Markdown report
├── data/
│   ├── raw/                   ← Raw pulls from API (auto-saved)
│   └── clean/                 ← Cleaned datasets (auto-saved)
└── output/
    ├── plots/                 ← All EDA + modelling plots (PNG)
    ├── tables/                ← Summary tables (CSV)
    └── report/                ← Final HTML + PDF report
```

---

## 📊 Indicators Covered

| Domain | Code Prefix | Key Indicators |
|--------|-------------|----------------|
| **MNCH** | Maternal & Child Health | Under-5 mortality, neonatal mortality, skilled birth attendance, ANC coverage |
| **NUTR** | Nutrition | Stunting, wasting, overweight, exclusive breastfeeding |
| **EDU**  | Education | Primary completion rate, out-of-school rate, gender parity |
| **WASH** | Water & Sanitation | Safe drinking water, basic sanitation, open defecation |

---

## 🚀 How to Run

```r
# One-line execution (runs the entire pipeline)
source("run_all.R")

# Or step by step:
source("R/00_setup.R")
source("R/01_data_pull.R")
source("R/02_data_cleaning.R")
source("R/03_eda.R")
source("R/04_modelling.R")
rmarkdown::render("R/05_report.Rmd", output_dir = "output/report")
```

---

## 📦 Requirements

- R >= 4.1.0
- Internet connection (for `unicefData` API calls)
- All packages installed automatically by `00_setup.R`

---

## 🔑 Key Outputs

| Output | Path | Description |
|--------|------|-------------|
| Cleaned dataset | `data/clean/unicef_clean.csv` | All indicators merged, wide format |
| EDA plots | `output/plots/*.png` | 12+ visualisations |
| Model results | `output/tables/model_results.csv` | Regression coefficients + p-values |
| Cluster assignments | `output/tables/country_clusters.csv` | K-means country groupings |
| Full report | `output/report/unicef_report.html` | Interactive HTML report |