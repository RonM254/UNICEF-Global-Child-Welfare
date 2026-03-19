# =============================================================================
# 03_eda.R
# UNICEF Data Science Project — Exploratory Data Analysis
# =============================================================================
# Purpose : Comprehensive visual and statistical EDA.
#           Generates 14 publication-quality plots saved to output/plots/
# Depends : 00_setup.R, data/clean/*.csv
# =============================================================================

source("R/00_setup.R")

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════╗\n")
cat("║      Step 3: Exploratory Data Analysis                          ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n\n")

tic("EDA")

# ─────────────────────────────────────────────────────────────────────────────
# Load clean datasets
# ─────────────────────────────────────────────────────────────────────────────

cat("📂 Loading clean datasets...\n\n")
df_long    <- read_csv("data/clean/unicef_long.csv",            show_col_types = FALSE)
df_latest  <- read_csv("data/clean/unicef_latest_snapshot.csv", show_col_types = FALSE)
df_wide    <- read_csv("data/clean/unicef_wide.csv",            show_col_types = FALSE)
df_trends  <- read_csv("data/clean/unicef_trends.csv",          show_col_types = FALSE)
manifest   <- read_csv("data/raw/indicator_manifest.csv",       show_col_types = FALSE)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 1 ── Missing data heatmap
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 1: Missing data heatmap...\n")

missing_heat <- df_latest %>%
  select(region_wb, indicator_code) %>%
  left_join(manifest %>% select(code, domain),
            by = c("indicator_code" = "code")) %>%
  group_by(region_wb, indicator_code, domain) %>%
  summarise(has_data = 1, .groups = "drop") %>%
  right_join(
    crossing(
      region_wb = unique(df_latest$region_wb),
      indicator_code = unique(df_latest$indicator_code)
    ),
    by = c("region_wb", "indicator_code")
  ) %>%
  mutate(has_data = replace_na(has_data, 0))

p1 <- missing_heat %>%
  left_join(manifest %>% select(code, domain, label),
            by = c("indicator_code" = "code")) %>%
  mutate(
    label = str_wrap(label, 30)
  ) %>%
  ggplot(aes(x = region_wb, y = reorder(label, has_data),
             fill = factor(has_data))) +
  geom_tile(colour = "white", linewidth = 0.4) +
  # facet_grid(domain ~ ., scales = "free_y", space = "free_y") +
  scale_fill_manual(values = c("0" = "#FFCCCC", "1" = "#1CABE2"),
                    labels = c("Missing", "Available")) +
  scale_x_discrete(guide = guide_axis(angle = 40)) +
  labs(
    title    = "Data Availability by Region and Indicator",
    subtitle = "Blue = data available; Red = no data for that region–indicator combination",
    x = NULL, y = NULL, fill = NULL,
    caption = "Source: UNICEF SDMX API via unicefData R package"
  ) +
  theme(legend.position = "top",
        axis.text.y = element_text(size = 7))

save_plot(p1, "01_missing_data_heatmap.png", width = 14, height = 12)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 2 ── Under-5 mortality: global distribution by income group
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 2: Under-5 mortality by income group...\n")

u5mr <- df_latest %>%
  filter(indicator_code == "CME_MRY0T4", !is.na(obs_value), !is.na(income_group))

income_order <- c("Low income", "Lower middle income",
                  "Upper middle income", "High income")

p2 <- u5mr %>%
  mutate(income_group = factor(income_group, levels = income_order)) %>%
  ggplot(aes(x = income_group, y = obs_value, fill = income_group)) +
  geom_violin(alpha = 0.6, colour = "white", trim = FALSE) +
  geom_boxplot(width = 0.15, alpha = 0.9, colour = "#333344",
               outlier.shape = 21, outlier.size = 1.5) +
  geom_jitter(aes(colour = continent), width = 0.08, size = 1.8, alpha = 0.7) +
  scale_fill_manual(values = c("#E2231A", "#F26A21", "#FFC20E", "#00833D"),
                    guide = "none") +
  scale_colour_brewer(palette = "Set2") +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Under-5 Mortality Rate by Income Group",
    subtitle = "Violin + boxplot with individual country dots coloured by continent",
    x        = "World Bank Income Group",
    y        = "Deaths per 1,000 live births",
    colour   = "Continent",
    caption  = "Source: UNICEF SDMX API | Most recent year per country"
  )

save_plot(p2, "02_u5mr_by_income.png", width = 12, height = 7)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 3 ── Under-5 mortality time trend by region
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 3: Under-5 mortality time trend by region...\n")

u5mr_trend <- df_trends %>%
  filter(indicator_code == "CME_MRY0T4", !is.na(region_wb)) %>%
  group_by(region_wb, time_period) %>%
  summarise(median_val = median(obs_value, na.rm = TRUE),
            n = n(), .groups = "drop")

p3 <- u5mr_trend %>%
  ggplot(aes(x = time_period, y = median_val,
             colour = region_wb, group = region_wb)) +
  geom_line(linewidth = 1.1, alpha = 0.9) +
  geom_point(size = 1.5, alpha = 0.7) +
  scale_colour_brewer(palette = "Dark2") +
  scale_y_continuous(labels = comma) +
  scale_x_continuous(breaks = seq(1990, 2024, by = 5)) +
  labs(
    title    = "Decline in Under-5 Mortality Rate by Region (1990–Present)",
    subtitle = "Median value across countries in each World Bank region",
    x        = "Year",
    y        = "Deaths per 1,000 live births (median)",
    colour   = "Region",
    caption  = "Source: UNICEF SDMX API"
  ) +
  theme(legend.position = "right")

save_plot(p3, "03_u5mr_trend_by_region.png", width = 13, height = 7)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 4 ── Stunting prevalence world map
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 4: Stunting prevalence world map...\n")

library(rnaturalearth)
library(sf)

world <- ne_countries(scale = "medium", returnclass = "sf")

stunt <- df_latest %>%
  filter(indicator_code == "NT_ANT_HAZ_NE2", !is.na(obs_value)) %>%
  select(ref_area, obs_value)

map_data <- world %>%
  left_join(stunt, by = c("iso_a3" = "ref_area"))

p4 <- ggplot(map_data) +
  geom_sf(aes(fill = obs_value), colour = "white", linewidth = 0.15) +
  scale_fill_gradientn(
    colours  = c("#FFFFFF", "#FFC20E", "#F26A21", "#E2231A", "#8B0000"),
    na.value = "#EEEEEE",
    name     = "Stunting\nPrevalence (%)",
    labels   = comma,
    limits   = c(0, 60)
  ) +
  coord_sf(ylim = c(-55, 80)) +
  labs(
    title    = "Global Stunting Prevalence in Children Under 5",
    subtitle = "% of children aged 0–59 months with height-for-age < -2 SD",
    caption  = "Source: UNICEF SDMX API | Most recent year per country"
  ) +
  theme(
    legend.position  = "right",
    panel.background = element_rect(fill = "#C8DFEA", colour = NA),
    axis.text        = element_blank(),
    axis.ticks       = element_blank()
  )

save_plot(p4, "04_stunting_world_map.png", width = 14, height = 8)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 5 ── Nutrition triple burden: stunting vs wasting vs overweight
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 5: Nutrition triple burden scatter...\n")

nutrition <- df_wide %>%
  select(country_name, ref_area, continent, income_group,
         stunting  = matches("nt_ant_haz_ne2"),
         wasting   = matches("nt_ant_whz_ne2"),
         overweight= matches("nt_ant_whz_po2")) %>%
  filter(!is.na(stunting), !is.na(wasting))

p5 <- nutrition %>%
  mutate(income_group = factor(income_group, levels = c(
    "Low income", "Lower middle income", "Upper middle income", "High income"))) %>%
  ggplot(aes(x = stunting, y = wasting, size = overweight,
             colour = income_group)) +
  geom_point(alpha = 0.75) +
  geom_text_repel(
    data = . %>% filter(stunting > 40 | wasting > 15),
    aes(label = country_name), size = 2.8, max.overlaps = 15
  ) +
  scale_colour_manual(values = c("#E2231A","#F26A21","#FFC20E","#00833D")) +
  scale_size_continuous(range = c(1.5, 10), name = "Overweight (%)") +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "The Nutrition Triple Burden",
    subtitle = "Stunting vs. Wasting — bubble size = Overweight prevalence",
    x        = "Stunting prevalence (% children under 5)",
    y        = "Wasting prevalence (% children under 5)",
    colour   = "Income Group",
    caption  = "Source: UNICEF SDMX API"
  )

save_plot(p5, "05_nutrition_triple_burden.png", width = 12, height = 8)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 6 ── WASH services: stacked bar by income group
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 6: WASH services by income group...\n")

wash_cols <- manifest %>%
  filter(domain == "WASH") %>%
  pull(code)

wash_data <- df_latest %>%
  filter(indicator_code %in% wash_cols, !is.na(income_group), !is.na(obs_value)) %>%
  group_by(income_group, indicator_label) %>%
  summarise(mean_val = mean(obs_value, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    income_group  = factor(income_group, levels = c(
      "Low income", "Lower middle income", "Upper middle income", "High income")),
    indicator_label = str_wrap(indicator_label, 30)
  )

p6 <- wash_data %>%
  ggplot(aes(x = income_group, y = mean_val, fill = indicator_label)) +
  geom_col(position = "dodge", alpha = 0.9) +
  scale_fill_brewer(palette = "Set2") +
  scale_y_continuous(labels = comma, limits = c(0, 100)) +
  labs(
    title    = "WASH Service Access by Income Group",
    subtitle = "Average coverage across countries in each income group",
    x        = "Income Group",
    y        = "Population coverage (%)",
    fill     = "WASH Indicator",
    caption  = "Source: UNICEF SDMX API"
  ) +
  theme(legend.position = "right",
        axis.text.x = element_text(angle = 30, hjust = 1))

save_plot(p6, "06_wash_by_income.png", width = 14, height = 7)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 7 ── Education gender parity: female vs male out-of-school rate
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 7: Education gender parity...\n")

edu_gender <- df_long %>%
  filter(
    indicator_code %in% c("ED_ANAR_L1"),
    sex %in% c("female", "male"),
    !is.na(obs_value)
  ) %>%
  group_by(ref_area, country_name, continent, income_group, sex) %>%
  slice_max(time_period, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  pivot_wider(names_from = sex, values_from = obs_value)

if (!all(c("female", "male") %in% names(edu_gender))) {
  cat("⚠️  Skipping Plot 7: no female/male disaggregation available for the selected education indicator.\n")
  p7 <- ggplot() +
    theme_void() +
    labs(title = "Plot 7 skipped: no female/male disaggregation available")
} else {
  edu_gender <- edu_gender %>%
    filter(!is.na(female), !is.na(male))

  p7 <- edu_gender %>%
    ggplot(aes(x = male, y = female, colour = continent)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                colour = "#888888", linewidth = 0.8) +
    geom_point(aes(size = income_group == "Low income"), alpha = 0.75) +
    geom_text_repel(
      data = . %>% filter(abs(female - male) > 8 | female > 25),
      aes(label = country_name), size = 2.8, max.overlaps = 15
    ) +
    scale_colour_brewer(palette = "Set1") +
    scale_size_manual(values = c(2, 4), guide = "none") +
    annotate("text", x = 5, y = 45, label = "Girls more excluded →",
             colour = "#E2231A", size = 3.5, fontface = "italic") +
    annotate("text", x = 45, y = 5, label = "← Boys more excluded",
             colour = "#374EA2", size = 3.5, fontface = "italic") +
    labs(
      title    = "Primary Out-of-School Rate: Girls vs Boys",
      subtitle = "Points above dashed line = girls more excluded than boys",
      x        = "Boys out-of-school rate (%)",
      y        = "Girls out-of-school rate (%)",
      colour   = "Continent",
      caption  = "Source: UNICEF SDMX API | Most recent year per country"
    )
}

save_plot(p7, "07_education_gender_parity.png", width = 12, height = 8)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 8 ── Correlation matrix of key indicators
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 8: Correlation matrix...\n")

cor_vars <- df_wide %>%
  select(
    matches("cme_mry0t4$"),       # Under-5 mortality
    matches("nt_ant_haz_ne2$"),   # Stunting
    matches("nt_ant_whz_ne2$"),   # Wasting
    matches("ws_ppl_w_sm$"),      # Safe water
    matches("ws_ppl_s_od$"),      # Open defecation
    matches("ed_cr_l1$"),         # Primary completion
    matches("mnch_sab$"),         # Skilled birth attendance
    matches("mnch_anc4$"),        # ANC 4+
    matches("mnch_penta3$"),      # DTP3
    matches("nt_bf_exbf$")        # Exclusive breastfeeding
  ) %>%
  rename_with(~ case_when(
    str_detect(., "cme_mry0t4")      ~ "U5 Mortality",
    str_detect(., "haz_ne2")         ~ "Stunting",
    str_detect(., "whz_ne2")         ~ "Wasting",
    str_detect(., "w_sm")            ~ "Safe Water",
    str_detect(., "s_od")            ~ "Open Defecation",
    str_detect(., "ed_cr_l1")        ~ "Prim. Completion",
    str_detect(., "mnch_sab")        ~ "Skilled Birth Att.",
    str_detect(., "mnch_anc4")       ~ "ANC 4+ Visits",
    str_detect(., "mnch_penta3")     ~ "DTP3 Coverage",
    str_detect(., "nt_bf_exbf")      ~ "Excl. Breastfeeding",
    TRUE ~ .
  )) %>%
  drop_na()

if (ncol(cor_vars) >= 4 && nrow(cor_vars) >= 20) {
  cor_matrix <- cor(cor_vars, use = "pairwise.complete.obs", method = "spearman")
  
  png("output/plots/08_correlation_matrix.png",
      width = 2400, height = 2000, res = 200, bg = "white")
  corrplot(cor_matrix,
           method      = "color",
           type        = "upper",
           order       = "hclust",
           addCoef.col = "#333344",
           number.cex  = 0.75,
           tl.col      = "#333344",
           tl.srt      = 40,
           col         = colorRampPalette(c("#E2231A","#FFFFFF","#1CABE2"))(200),
           title       = "\nSpearman Correlation Matrix — Key UNICEF Indicators",
           mar         = c(0, 0, 2, 0))
  dev.off()
  cat("  💾 Saved: output/plots/08_correlation_matrix.png\n")
} else {
  cat("  ⚠️  Not enough data for correlation matrix — skipped.\n")
}


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 9 ── Breastfeeding vs stunting: scatter with regression line
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 9: Breastfeeding vs stunting...\n")

bf_stunt <- df_wide %>%
  select(country_name, continent, income_group,
         breastfeed = matches("nt_bf_exbf"),
         stunting   = matches("nt_ant_haz_ne2")) %>%
  filter(!is.na(breastfeed), !is.na(stunting))

p9 <- bf_stunt %>%
  ggplot(aes(x = breastfeed, y = stunting)) +
  geom_point(aes(colour = continent), size = 3, alpha = 0.75) +
  geom_smooth(method = "lm", se = TRUE, colour = "#1CABE2",
              fill   = "#1CABE2", alpha = 0.15, linewidth = 1.1) +
  geom_text_repel(
    data = . %>% filter(stunting > 45 | breastfeed > 75),
    aes(label = country_name), size = 2.8, max.overlaps = 12
  ) +
  scale_colour_brewer(palette = "Set1") +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Exclusive Breastfeeding Rate vs Stunting Prevalence",
    subtitle = "Countries with high breastfeeding do not necessarily have low stunting — poverty confounds",
    x        = "Exclusive breastfeeding (%, 0–5 months)",
    y        = "Stunting prevalence (%, children under 5)",
    colour   = "Continent",
    caption  = "Source: UNICEF SDMX API | Regression line with 95% CI"
  )

save_plot(p9, "09_breastfeeding_vs_stunting.png", width = 12, height = 7)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 10 ── DTP3 immunisation coverage: dot chart ranked by coverage
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 10: DTP3 immunisation coverage...\n")

dtp3 <- df_latest %>%
  filter(indicator_code == "MNCH_PENTA3", !is.na(obs_value)) %>%
  arrange(obs_value) %>%
  mutate(rank_cat = case_when(
    obs_value >= 90  ~ "≥90% (WHO target)",
    obs_value >= 80  ~ "80–90%",
    obs_value >= 70  ~ "70–80%",
    TRUE             ~ "<70% (Critically low)"
  ))

p10 <- dtp3 %>%
  group_by(region_wb, rank_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  mutate(rank_cat = factor(rank_cat, levels = c(
    "≥90% (WHO target)", "80–90%", "70–80%", "<70% (Critically low)"))) %>%
  ggplot(aes(x = n, y = reorder(region_wb, n), fill = rank_cat)) +
  geom_col(position = "stack", alpha = 0.9) +
  scale_fill_manual(values = c("#00833D", "#1CABE2", "#FFC20E", "#E2231A")) +
  scale_x_continuous(labels = comma) +
  labs(
    title    = "DTP3 Immunisation Coverage Distribution by Region",
    subtitle = "Number of countries in each coverage category",
    x        = "Number of countries",
    y        = NULL,
    fill     = "Coverage Category",
    caption  = "Source: UNICEF SDMX API | WHO target = 90%"
  )

save_plot(p10, "10_dtp3_coverage_by_region.png", width = 13, height = 7)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 11 ── Under-5 mortality vs safe water access scatter (key relationship)
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 11: U5MR vs safe water access...\n")

water_mort <- df_wide %>%
  select(country_name, continent, income_group,
         u5mr        = matches("cme_mry0t4$"),
         safe_water  = matches("ws_ppl_w_sm$")) %>%
  filter(!is.na(u5mr), !is.na(safe_water))

p11 <- water_mort %>%
  ggplot(aes(x = safe_water, y = u5mr)) +
  geom_point(aes(colour = continent), size = 3, alpha = 0.8) +
  geom_smooth(method = "loess", se = TRUE, colour = "#374EA2",
              fill = "#374EA2", alpha = 0.15, linewidth = 1.2) +
  geom_text_repel(
    data = . %>% filter(u5mr > 80 | (safe_water > 90 & u5mr > 30)),
    aes(label = country_name), size = 2.8, max.overlaps = 15
  ) +
  scale_colour_brewer(palette = "Set1") +
  scale_x_continuous(labels = comma, limits = c(0, 100)) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Under-5 Mortality vs Safely Managed Drinking Water",
    subtitle = "Strong inverse relationship: better water access → lower child mortality",
    x        = "Safely managed drinking water (% of population)",
    y        = "Under-5 mortality rate (per 1,000 live births)",
    colour   = "Continent",
    caption  = "Source: UNICEF SDMX API | LOESS smoother with 95% CI"
  )

save_plot(p11, "11_u5mr_vs_safe_water.png", width = 12, height = 8)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 12 ── ANC + Skilled birth attendance joint distribution
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 12: ANC4 vs skilled birth attendance...\n")

mnch_joint <- df_wide %>%
  select(country_name, continent, income_group,
         anc4 = matches("mnch_anc4"),
         sba  = matches("mnch_sab")) %>%
  filter(!is.na(anc4), !is.na(sba))

p12 <- mnch_joint %>%
  ggplot(aes(x = anc4, y = sba, colour = continent)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              colour = "#AAAAAA", linewidth = 0.8) +
  geom_point(size = 3, alpha = 0.8) +
  geom_text_repel(
    data = . %>% filter(abs(sba - anc4) > 20 | sba < 50),
    aes(label = country_name), size = 2.8, max.overlaps = 12
  ) +
  scale_colour_brewer(palette = "Set2") +
  coord_equal() +
  labs(
    title    = "ANC 4+ Visits vs Skilled Birth Attendance",
    subtitle = "Above dashed line: more births attended than ANC visits (anomalous); below: women miss care at delivery",
    x        = "ANC 4+ visits coverage (%)",
    y        = "Skilled birth attendance (%)",
    colour   = "Continent",
    caption  = "Source: UNICEF SDMX API"
  )

save_plot(p12, "12_anc4_vs_sba.png", width = 12, height = 8)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 13 ── Trend comparison: stunting & wasting over time by income group
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 13: Nutrition trends by income group...\n")

nutr_trend <- df_trends %>%
  filter(indicator_code %in% c("NT_ANT_HAZ_NE2", "NT_ANT_WHZ_NE2"),
         !is.na(income_group), !is.na(obs_value)) %>%
  mutate(income_group = factor(income_group,
                               levels = c("Low income","Lower middle income",
                                          "Upper middle income","High income"))) %>%
  group_by(indicator_label, income_group, time_period) %>%
  summarise(median_val = median(obs_value, na.rm = TRUE), .groups = "drop")

p13 <- nutr_trend %>%
  ggplot(aes(x = time_period, y = median_val,
             colour = income_group, group = income_group)) +
  geom_line(linewidth = 1.0) +
  geom_point(size = 1.5, alpha = 0.8) +
  facet_wrap(~ indicator_label, scales = "free_y", ncol = 2) +
  scale_colour_manual(values = c("#E2231A","#F26A21","#FFC20E","#00833D")) +
  scale_x_continuous(breaks = seq(1990, 2024, 5)) +
  labs(
    title    = "Stunting & Wasting Trends by Income Group",
    subtitle = "Median prevalence across countries in each income group",
    x        = "Year",
    y        = "Prevalence (%)",
    colour   = "Income Group",
    caption  = "Source: UNICEF SDMX API"
  ) +
  theme(legend.position = "bottom")

save_plot(p13, "13_nutrition_trend_by_income.png", width = 13, height = 8)


# ─────────────────────────────────────────────────────────────────────────────
# PLOT 14 ── Open defecation vs maternal mortality ratio
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Plot 14: Open defecation vs maternal mortality...\n")

od_mmr <- df_wide %>%
  select(country_name, continent, income_group,
         open_def = matches("ws_ppl_s_od"),
         mmr      = matches("mnch_mmr")) %>%
  filter(!is.na(open_def), !is.na(mmr))

p14 <- od_mmr %>%
  ggplot(aes(x = open_def, y = mmr)) +
  geom_point(aes(colour = continent), size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE, colour = "#6E2585",
              fill = "#6E2585", alpha = 0.15, linewidth = 1.2) +
  geom_text_repel(
    data = . %>% filter(mmr > 400 | open_def > 50),
    aes(label = country_name), size = 2.8, max.overlaps = 14
  ) +
  scale_colour_brewer(palette = "Set1") +
  scale_y_log10(labels = comma) +
  labs(
    title    = "Open Defecation vs Maternal Mortality Ratio",
    subtitle = "Poor sanitation is strongly associated with higher maternal mortality (log scale)",
    x        = "Open defecation prevalence (% of population)",
    y        = "Maternal mortality ratio (per 100,000 live births, log scale)",
    colour   = "Continent",
    caption  = "Source: UNICEF SDMX API"
  )

save_plot(p14, "14_open_defecation_vs_mmr.png", width = 12, height = 8)


# ─────────────────────────────────────────────────────────────────────────────
# Summary statistics tables
# ─────────────────────────────────────────────────────────────────────────────

cat("\n📊 Computing summary statistics tables...\n")

# Table 1: Global summary by domain
global_summary <- df_latest %>%
  filter(!is.na(obs_value)) %>%
  group_by(domain, indicator_code, indicator_label, unit) %>%
  summarise(
    n_countries = n_distinct(ref_area),
    min_val     = round(min(obs_value, na.rm = TRUE), 1),
    q1_val      = round(quantile(obs_value, 0.25, na.rm = TRUE), 1),
    median_val  = round(median(obs_value, na.rm = TRUE), 1),
    mean_val    = round(mean(obs_value, na.rm = TRUE), 1),
    q3_val      = round(quantile(obs_value, 0.75, na.rm = TRUE), 1),
    max_val     = round(max(obs_value, na.rm = TRUE), 1),
    sd_val      = round(sd(obs_value, na.rm = TRUE), 1),
    .groups     = "drop"
  ) %>%
  arrange(domain, indicator_code)

write_csv(global_summary, "output/tables/global_summary_stats.csv")
cat("  💾 Saved: output/tables/global_summary_stats.csv\n")

# Table 2: Regional comparison for key indicators
regional_comparison <- df_latest %>%
  filter(
    indicator_code %in% c("CME_MRY0T4","NT_ANT_HAZ_NE2","WS_PPL_W-SM",
                          "ED_CR_L1","MNCH_PENTA3"),
    !is.na(obs_value), !is.na(region_wb)
  ) %>%
  group_by(region_wb, indicator_label) %>%
  summarise(
    median = round(median(obs_value, na.rm = TRUE), 1),
    mean   = round(mean(obs_value,   na.rm = TRUE), 1),
    n      = n(),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = indicator_label,
              values_from = c(median, mean, n))

write_csv(regional_comparison, "output/tables/regional_comparison.csv")
cat("  💾 Saved: output/tables/regional_comparison.csv\n\n")

toc()

cat("✅ EDA complete — 14 plots saved to output/plots/\n")
cat("   Run source(\"R/04_modelling.R\") next.\n\n")