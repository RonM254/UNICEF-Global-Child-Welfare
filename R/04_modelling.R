# =============================================================================
# 04_modelling.R
# UNICEF Data Science Project — Statistical Modelling
# =============================================================================
# Purpose : Three modelling tracks:
#   A. OLS regression — predictors of under-5 mortality
#   B. Mixed-effects model — U5MR trends accounting for country-level nesting
#   C. K-means clustering — country profiles across all domains
#   D. Random Forest — variable importance for U5MR prediction
# Depends : 00_setup.R, data/clean/*.csv
# =============================================================================

source("R/00_setup.R")

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════╗\n")
cat("║      Step 4: Statistical Modelling                              ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n\n")

tic("Modelling")

suppressPackageStartupMessages({
  library(broom)
  library(cluster)
  library(factoextra)
  library(randomForest)
  library(lme4)
  library(caret)
  library(patchwork)
})

# ─────────────────────────────────────────────────────────────────────────────
# Load data
# ─────────────────────────────────────────────────────────────────────────────

cat("📂 Loading model-ready data...\n\n")
df_model  <- read_csv("data/clean/unicef_model_ready.csv",  show_col_types = FALSE)
df_long   <- read_csv("data/clean/unicef_long.csv",         show_col_types = FALSE)
df_trends <- read_csv("data/clean/unicef_trends.csv",       show_col_types = FALSE)

cat(glue("  Model matrix: {nrow(df_model)} countries × {ncol(df_model)} columns\n\n"))


# ─────────────────────────────────────────────────────────────────────────────
# MODEL A ── OLS Regression: Predictors of Under-5 Mortality
# =============================================================================
# Outcome:  Under-5 mortality rate (CME_MRY0T4)
# Features: WASH, NUTR, MNCH, EDU indicators + income group dummy
# ─────────────────────────────────────────────────────────────────────────────

cat("══════════════════════════════════════════════════════════════════\n")
cat("  MODEL A: OLS Regression — Predictors of Under-5 Mortality\n")
cat("══════════════════════════════════════════════════════════════════\n\n")

# Prepare regression data
outcome_col <- names(df_model)[str_detect(names(df_model), "cme_mry0t4$")][1]

if (!is.na(outcome_col)) {
  
  # Feature selection: select numeric predictors, exclude other mortality cols
  exclude_cols <- c("ref_area", "country_name", "continent", "region_wb",
                    "income_group", outcome_col,
                    names(df_model)[str_detect(names(df_model), "cme_mry")])
  
  feature_cols <- df_model %>%
    select(-all_of(exclude_cols[exclude_cols %in% names(df_model)])) %>%
    select(where(is.numeric)) %>%
    names()
  
  cat(glue("  Outcome:  {outcome_col}\n"))
  cat(glue("  Features: {length(feature_cols)} predictors\n\n"))
  
  # Regression dataset
  reg_data <- df_model %>%
    select(all_of(c(outcome_col, feature_cols, "income_group"))) %>%
    mutate(
      income_group = relevel(factor(income_group), ref = "High income"),
      log_u5mr     = log1p(.data[[outcome_col]])
    ) %>%
    drop_na(log_u5mr)
  
  # Model A1: Bivariate models — identify top univariate predictors
  cat("  A1. Running bivariate regressions...\n")
  bivar_results <- map_dfr(feature_cols, function(feat) {
    if (feat %in% names(reg_data) && sum(!is.na(reg_data[[feat]])) > 30) {
      tryCatch({
        formula_str <- paste("log_u5mr ~", feat)
        m <- lm(as.formula(formula_str), data = reg_data)
        tidy(m) %>%
          filter(term != "(Intercept)") %>%
          mutate(
            predictor = feat,
            r_squared = summary(m)$r.squared
          )
      }, error = function(e) NULL)
    }
  })
  
  bivar_top <- bivar_results %>%
    arrange(p.value) %>%
    head(15)
  
  cat("\n  Top 15 univariate predictors of log(U5MR):\n")
  print(bivar_top %>% select(predictor, estimate, std.error, statistic, p.value, r_squared))
  write_csv(bivar_top, "output/tables/bivariate_predictors.csv")
  cat("  💾 Saved: output/tables/bivariate_predictors.csv\n\n")
  
  # Model A2: Multivariable OLS with top predictors
  cat("  A2. Multivariable OLS with top predictors...\n")
  
  top_predictors <- bivar_top %>%
    filter(p.value < 0.05, r_squared > 0.10) %>%
    pull(predictor) %>%
    head(8)
  
  if (length(top_predictors) >= 3) {
    mv_formula <- paste("log_u5mr ~ income_group +",
                        paste(top_predictors, collapse = " + "))
    
    mv_model <- lm(as.formula(mv_formula), data = reg_data)
    mv_summary <- summary(mv_model)
    
    cat(glue("  R² = {round(mv_summary$r.squared, 3)}, ",
             "Adj R² = {round(mv_summary$adj.r.squared, 3)}, ",
             "F-stat p < {formatC(pf(mv_summary$fstatistic[1], mv_summary$fstatistic[2], mv_summary$fstatistic[3], lower.tail=FALSE), format='e', digits=2)}\n\n"))
    
    mv_tidy <- tidy(mv_model, conf.int = TRUE) %>%
      mutate(significance = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01  ~ "**",
        p.value < 0.05  ~ "*",
        p.value < 0.1   ~ ".",
        TRUE            ~ ""
      ))
    
    cat("  Coefficient table:\n")
    print(mv_tidy %>% select(term, estimate, std.error, p.value, significance))
    write_csv(mv_tidy, "output/tables/model_ols_results.csv")
    cat("  💾 Saved: output/tables/model_ols_results.csv\n\n")
    
    # Coefficient plot
    p_coef <- mv_tidy %>%
      filter(term != "(Intercept)") %>%
      mutate(
        term = str_replace_all(term, "_", " ") %>% str_to_title(),
        color = ifelse(estimate > 0, "Positive", "Negative")
      ) %>%
      ggplot(aes(x = estimate, y = reorder(term, estimate),
                 colour = color, xmin = conf.low, xmax = conf.high)) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "#AAAAAA") +
      geom_errorbarh(height = 0.25, linewidth = 0.7, alpha = 0.7) +
      geom_point(size = 3.5) +
      scale_colour_manual(values = c("Positive" = "#E2231A",
                                     "Negative" = "#00833D"),
                          guide = "none") +
      labs(
        title    = "OLS Regression: Predictors of Under-5 Mortality (log scale)",
        subtitle = glue("Adj. R² = {round(mv_summary$adj.r.squared, 3)} | Bars = 95% CI"),
        x        = "Coefficient estimate (log U5MR scale)",
        y        = NULL,
        caption  = "Negative coefficient = higher value → lower mortality (protective)"
      )
    
    save_plot(p_coef, "15_ols_coefficients.png", width = 12, height = 7)
    
    # Actual vs predicted plot
    reg_augmented <- augment(mv_model)
    p_resid <- reg_augmented %>%
      ggplot(aes(x = .fitted, y = .resid)) +
      geom_hline(yintercept = 0, linetype = "dashed", colour = "#AAAAAA") +
      geom_point(alpha = 0.6, colour = "#1CABE2", size = 2) +
      geom_smooth(se = FALSE, colour = "#E2231A", linewidth = 0.8) +
      labs(
        title = "OLS Model: Residuals vs Fitted",
        x     = "Fitted values (log U5MR)",
        y     = "Residuals",
        caption = "Ideal: random scatter around y = 0"
      )
    
    p_qq <- reg_augmented %>%
      ggplot(aes(sample = .resid)) +
      stat_qq(colour = "#374EA2", alpha = 0.6, size = 2) +
      stat_qq_line(colour = "#E2231A") +
      labs(title = "Q-Q Plot of Residuals",
           x = "Theoretical quantiles", y = "Sample quantiles")
    
    save_plot(p_resid + p_qq, "16_ols_diagnostics.png", width = 14, height = 6)
    
  } else {
    cat("  ⚠️  Not enough significant predictors for multivariable OLS.\n\n")
  }
  
} else {
  cat("  ⚠️  Under-5 mortality column not found — skipping Model A.\n\n")
}


# ─────────────────────────────────────────────────────────────────────────────
# MODEL B ── Mixed-Effects Model: U5MR Trend with Country Random Effects
# ─────────────────────────────────────────────────────────────────────────────

cat("══════════════════════════════════════════════════════════════════\n")
cat("  MODEL B: Mixed-Effects Model — U5MR Trend Analysis\n")
cat("══════════════════════════════════════════════════════════════════\n\n")

u5mr_long <- df_trends %>%
  filter(indicator_code == "CME_MRY0T4", !is.na(obs_value)) %>%
  mutate(
    log_u5mr   = log1p(obs_value),
    year_c     = time_period - 2000,  # centre at year 2000
    income_group = factor(income_group,
                          levels = c("High income", "Upper middle income",
                                     "Lower middle income", "Low income"))
  ) %>%
  filter(!is.na(income_group))

if (nrow(u5mr_long) > 200 && n_distinct(u5mr_long$ref_area) >= 30) {
  
  cat("  Fitting mixed-effects model (country random intercept + slope)...\n")
  
  # Model: log(U5MR) ~ Year * IncomeGroup + (1 + Year | Country)
  me_model <- tryCatch(
    lmer(log_u5mr ~ year_c * income_group + (1 + year_c | ref_area),
         data = u5mr_long, REML = FALSE),
    error = function(e) {
      cat(glue("  Convergence issue: {conditionMessage(e)}\nFalling back to simpler model...\n"))
      lmer(log_u5mr ~ year_c * income_group + (1 | ref_area),
           data = u5mr_long, REML = FALSE)
    }
  )
  
  me_tidy <- tidy(me_model, effects = "fixed", conf.int = TRUE)
  cat("\n  Fixed effects:\n")
  print(me_tidy %>% select(term, estimate, std.error, p.value))
  write_csv(me_tidy, "output/tables/model_mixed_effects.csv")
  cat("  💾 Saved: output/tables/model_mixed_effects.csv\n\n")
  
  # Predicted trend lines by income group
  pred_grid <- crossing(
    year_c       = seq(min(u5mr_long$year_c), max(u5mr_long$year_c), by = 1),
    income_group = levels(u5mr_long$income_group)
  )
  
  pred_grid$log_pred <- predict(me_model, newdata = pred_grid,
                                re.form = NA)  # population-level
  pred_grid <- pred_grid %>%
    mutate(pred_u5mr = expm1(log_pred),
           year      = year_c + 2000)
  
  # Observed data ribbon
  obs_ribbon <- u5mr_long %>%
    group_by(income_group, time_period) %>%
    summarise(
      median_obs = median(obs_value, na.rm = TRUE),
      p25        = quantile(obs_value, 0.25, na.rm = TRUE),
      p75        = quantile(obs_value, 0.75, na.rm = TRUE),
      .groups    = "drop"
    )
  
  p_me <- ggplot() +
    geom_ribbon(data = obs_ribbon,
                aes(x = time_period, ymin = p25, ymax = p75,
                    fill = income_group), alpha = 0.2) +
    geom_line(data = obs_ribbon,
              aes(x = time_period, y = median_obs, colour = income_group),
              linewidth = 0.8, linetype = "dotted") +
    geom_line(data = pred_grid,
              aes(x = year, y = pred_u5mr, colour = income_group),
              linewidth = 1.3) +
    scale_colour_manual(values = c("#00833D","#1CABE2","#F26A21","#E2231A")) +
    scale_fill_manual(values   = c("#00833D","#1CABE2","#F26A21","#E2231A")) +
    labs(
      title    = "Mixed-Effects Model: Under-5 Mortality Trends by Income Group",
      subtitle = "Solid = model-predicted (population-level); Ribbon = observed IQR",
      x        = "Year",
      y        = "Under-5 mortality rate (per 1,000 live births)",
      colour   = "Income Group",
      fill     = "Income Group",
      caption  = "Model: log(U5MR) ~ Year × IncomeGroup + (1+Year|Country)"
    ) +
    theme(legend.position = "right")
  
  save_plot(p_me, "17_mixed_effects_u5mr.png", width = 13, height = 7)
  
} else {
  cat("  ⚠️  Not enough longitudinal data for mixed-effects model — skipped.\n\n")
}


# ─────────────────────────────────────────────────────────────────────────────
# MODEL C ── K-Means Clustering: Country Profiles
# ─────────────────────────────────────────────────────────────────────────────

cat("══════════════════════════════════════════════════════════════════\n")
cat("  MODEL C: K-Means Clustering — Country Welfare Profiles\n")
cat("══════════════════════════════════════════════════════════════════\n\n")

# Prepare: use numeric indicators only, scale to 0-1 range
cluster_data <- df_model %>%
  select(ref_area, country_name, continent, region_wb, income_group,
         where(is.numeric)) %>%
  drop_na()

if (nrow(cluster_data) >= 20) {
  
  # Scale the numeric features
  num_features <- cluster_data %>%
    select(where(is.numeric)) %>%
    as.matrix()
  
  features_scaled <- scale(num_features)
  
  # Determine optimal k using elbow + silhouette methods
  cat("  Finding optimal number of clusters...\n")
  
  set.seed(42)
  wss_vals <- map_dbl(2:10, function(k) {
    km <- kmeans(features_scaled, centers = k, nstart = 25, iter.max = 100)
    km$tot.withinss
  })
  
  sil_vals <- map_dbl(2:10, function(k) {
    km <- kmeans(features_scaled, centers = k, nstart = 25, iter.max = 100)
    sil <- silhouette(km$cluster, dist(features_scaled))
    mean(sil[, 3])
  })
  
  optimal_k <- which.max(sil_vals) + 1
  cat(glue("  Optimal k by silhouette = {optimal_k}\n\n"))
  
  # Elbow + silhouette diagnostic plot
  elbow_sil_data <- tibble(
    k         = 2:10,
    wss       = wss_vals,
    silhouette = sil_vals
  )
  
  p_elbow <- elbow_sil_data %>%
    ggplot(aes(x = k, y = wss)) +
    geom_line(colour = "#1CABE2", linewidth = 1.2) +
    geom_point(colour = "#1CABE2", size = 3) +
    geom_vline(xintercept = optimal_k, linetype = "dashed",
               colour = "#E2231A", linewidth = 0.8) +
    scale_x_continuous(breaks = 2:10) +
    labs(title = "Elbow Method", x = "Number of Clusters (k)",
         y = "Total Within-Cluster SS")
  
  p_sil <- elbow_sil_data %>%
    ggplot(aes(x = k, y = silhouette)) +
    geom_line(colour = "#00833D", linewidth = 1.2) +
    geom_point(colour = "#00833D", size = 3) +
    geom_point(data = . %>% filter(k == optimal_k),
               colour = "#E2231A", size = 5) +
    scale_x_continuous(breaks = 2:10) +
    labs(title = "Silhouette Method", x = "Number of Clusters (k)",
         y = "Average Silhouette Width")
  
  save_plot(p_elbow + p_sil, "18_cluster_optimal_k.png", width = 13, height = 5)
  
  # Fit final K-means
  set.seed(42)
  km_final <- kmeans(features_scaled, centers = optimal_k,
                     nstart = 50, iter.max = 200)
  
  cluster_data$cluster <- factor(paste0("C", km_final$cluster))
  
  cat(glue("  Cluster sizes: {paste(table(cluster_data$cluster), collapse=' | ')}\n\n"))
  
  # Cluster profiles: mean of each indicator per cluster
  cluster_profiles <- cluster_data %>%
    group_by(cluster) %>%
    summarise(
      n_countries      = n(),
      across(where(is.numeric), ~ round(mean(., na.rm = TRUE), 2)),
      .groups = "drop"
    )
  
  write_csv(cluster_profiles, "output/tables/cluster_profiles.csv")
  cat("  💾 Saved: output/tables/cluster_profiles.csv\n\n")
  
  # Country-cluster assignments
  country_clusters <- cluster_data %>%
    select(ref_area, country_name, continent, region_wb, income_group, cluster)
  
  write_csv(country_clusters, "output/tables/country_clusters.csv")
  cat("  💾 Saved: output/tables/country_clusters.csv\n\n")
  
  # PCA visualisation of clusters
  pca_res <- prcomp(features_scaled, center = FALSE, scale. = FALSE)
  pca_scores <- as_tibble(pca_res$x[, 1:2]) %>%
    bind_cols(cluster_data %>% select(country_name, continent,
                                      income_group, cluster))
  
  # Variance explained
  var_exp <- round(summary(pca_res)$importance[2, 1:2] * 100, 1)
  
  p_pca <- pca_scores %>%
    ggplot(aes(x = PC1, y = PC2, colour = cluster, label = country_name)) +
    stat_ellipse(aes(fill = cluster), alpha = 0.12, geom = "polygon",
                 level = 0.75) +
    geom_point(size = 2.8, alpha = 0.85) +
    geom_text_repel(
      data = pca_scores %>%
        group_by(cluster) %>%
        slice_sample(n = 4),
      size = 2.5, max.overlaps = 20, alpha = 0.8
    ) +
    scale_colour_brewer(palette = "Set1") +
    scale_fill_brewer(palette   = "Set1") +
    labs(
      title    = "Country Clusters — PCA Projection",
      subtitle = glue("PC1 = {var_exp[1]}% variance | PC2 = {var_exp[2]}% variance"),
      x        = glue("PC1 ({var_exp[1]}%)"),
      y        = glue("PC2 ({var_exp[2]}%)"),
      colour   = "Cluster",
      fill     = "Cluster",
      caption  = "K-means clustering on all UNICEF indicators | Ellipses = 75% confidence regions"
    )
  
  save_plot(p_pca, "19_cluster_pca.png", width = 12, height = 8)
  
  # Cluster income distribution bar chart
  p_cluster_income <- country_clusters %>%
    filter(!is.na(income_group)) %>%
    count(cluster, income_group) %>%
    mutate(income_group = factor(income_group,
                                 levels = c("Low income","Lower middle income",
                                            "Upper middle income","High income"))) %>%
    ggplot(aes(x = cluster, y = n, fill = income_group)) +
    geom_col(position = "fill", alpha = 0.9) +
    scale_fill_manual(values = c("#E2231A","#F26A21","#FFC20E","#00833D")) +
    scale_y_continuous(labels = percent) +
    labs(
      title  = "Cluster Composition by Income Group",
      x      = "Cluster",
      y      = "Share of countries (%)",
      fill   = "Income Group",
      caption = "Source: K-means clustering on UNICEF indicators"
    )
  
  save_plot(p_cluster_income, "20_cluster_income_composition.png",
            width = 10, height = 6)
  
} else {
  cat("  ⚠️  Not enough countries for clustering — skipped.\n\n")
}


# ─────────────────────────────────────────────────────────────────────────────
# MODEL D ── Random Forest: Variable Importance for U5MR
# ─────────────────────────────────────────────────────────────────────────────

cat("══════════════════════════════════════════════════════════════════\n")
cat("  MODEL D: Random Forest — Variable Importance for U5MR\n")
cat("══════════════════════════════════════════════════════════════════\n\n")

rf_data <- df_model %>%
  select(where(is.numeric)) %>%
  rename_with(~ str_replace_all(., "[^a-zA-Z0-9_]", "_")) %>%
  drop_na()

outcome_rf <- names(rf_data)[str_detect(names(rf_data), "cme_mry0t4")][1]

if (!is.na(outcome_rf) && nrow(rf_data) >= 30) {
  
  feature_rf <- setdiff(names(rf_data), outcome_rf)
  
  # Remove near-zero variance predictors
  nzv <- nearZeroVar(rf_data[, feature_rf], saveMetrics = TRUE)
  feature_rf <- feature_rf[!nzv$nzv]
  
  cat(glue("  RF outcome:  {outcome_rf}\n"))
  cat(glue("  RF features: {length(feature_rf)}\n\n"))
  
  set.seed(42)
  rf_model <- randomForest(
    x          = rf_data[, feature_rf],
    y          = rf_data[[outcome_rf]],
    ntree      = 500,
    mtry       = max(3, floor(sqrt(length(feature_rf)))),
    importance = TRUE
  )
  
  cat(glue("  RF %Var explained: {round(rf_model$rsq[500] * 100, 1)}%\n\n"))
  
  # Variable importance
  var_imp <- as_tibble(importance(rf_model), rownames = "variable") %>%
    arrange(desc(`%IncMSE`)) %>%
    head(20) %>%
    mutate(variable = str_replace_all(variable, "_", " ") %>%
             str_to_title() %>%
             str_wrap(30))
  
  write_csv(var_imp, "output/tables/random_forest_importance.csv")
  cat("  💾 Saved: output/tables/random_forest_importance.csv\n\n")
  
  p_rf <- var_imp %>%
    ggplot(aes(x = `%IncMSE`, y = reorder(variable, `%IncMSE`))) +
    geom_col(aes(fill = `%IncMSE`), alpha = 0.85) +
    scale_fill_gradientn(
      colours = c("#FFC20E", "#F26A21", "#E2231A"),
      guide   = "none"
    ) +
    scale_x_continuous(labels = comma) +
    labs(
      title    = "Random Forest: Variable Importance for Under-5 Mortality",
      subtitle = glue("Top 20 predictors | % increase in MSE when variable is permuted | ",
                      "{round(rf_model$rsq[500]*100,1)}% variance explained"),
      x        = "% Increase in MSE (importance)",
      y        = NULL,
      caption  = "Source: RF with 500 trees on UNICEF indicator dataset"
    )
  
  save_plot(p_rf, "21_random_forest_importance.png", width = 12, height = 8)
  
} else {
  cat("  ⚠️  Not enough data for Random Forest — skipped.\n\n")
}


# ─────────────────────────────────────────────────────────────────────────────
# MODEL SUMMARY TABLE
# ─────────────────────────────────────────────────────────────────────────────

cat("\n📊 Saving model summary...\n")

model_summary <- tribble(
  ~model,            ~type,                    ~outcome,                    ~approach,
  "Model A",         "OLS Regression",         "log(U5MR)",                 "Multivariable + bivariate screening",
  "Model B",         "Mixed-Effects (lme4)",   "log(U5MR) over time",       "Random intercept + slope by country",
  "Model C",         "K-Means Clustering",     "Country welfare profile",   "PCA + K-means on all indicators",
  "Model D",         "Random Forest",          "U5MR (continuous)",         "500 trees, permutation importance"
)

write_csv(model_summary, "output/tables/model_summary.csv")
cat("  💾 Saved: output/tables/model_summary.csv\n\n")

toc()
cat("✅ Modelling complete. 7 model plots saved to output/plots/\n")
cat("   Run rmarkdown::render(\"R/05_report.Rmd\") to generate the final report.\n\n")