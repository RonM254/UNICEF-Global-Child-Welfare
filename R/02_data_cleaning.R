# =============================================================================
# 02_data_cleaning.R
# UNICEF Data Science Project — Data Cleaning & Preparation
# =============================================================================
# Purpose : Take raw pulled data and produce clean, analysis-ready datasets.
#           - Standardize column names and types
#           - Resolve duplicates (keep most recent observation per country/year)
#           - Add geographic metadata (region, continent, income group)
#           - Reshape to wide format for modelling
#           - Flag & document all cleaning decisions
# Depends : 00_setup.R, data/raw/raw_all_indicators.csv
# =============================================================================

source("R/00_setup.R")

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════╗\n")
cat("║      Step 2: Data Cleaning & Preparation                        ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n\n")

tic("Data cleaning")

# ─────────────────────────────────────────────────────────────────────────────
# SECTION 1 ── Load raw data
# ─────────────────────────────────────────────────────────────────────────────

cat("📂 Loading raw data...\n")

raw <- read_csv("data/raw/raw_all_indicators.csv", show_col_types = FALSE)
manifest <- read_csv("data/raw/indicator_manifest.csv", show_col_types = FALSE)

cat(glue("  Loaded: {format(nrow(raw), big.mark = ',')} rows × {ncol(raw)} columns\n\n"))


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 2 ── Standardise column names & types
# ─────────────────────────────────────────────────────────────────────────────

cat("🔧 Standardising column names and types...\n")

# unicefData returns columns that may include:
#   ref_area, time_period, obs_value, obs_status, unit_measure,
#   sex, age, wealth_quintile, residence_type, etc.

df <- raw %>%
  clean_names() %>%
  rename_with(~ str_replace_all(., "__", "_")) %>%
  rename(
    ref_area = iso3,
    time_period = period,
    obs_value = value,
    residence_type = residence
  ) %>%

  # Cast core fields
  mutate(
    time_period  = as.integer(time_period),
    obs_value    = as.numeric(obs_value),
    ref_area     = as.character(ref_area),      # ISO3 country code
    
    # Normalise categorical disaggregation fields
    sex              = str_to_lower(str_trim(sex %||% "total")),
    sex              = ifelse(sex %in% c("_t", "_T"), "total", sex),
    sex              = ifelse(sex == "f", "female", sex),
    sex              = ifelse(sex == "m", "male", sex),
    residence_type   = str_to_lower(str_trim(residence_type %||% "total")),
    residence_type   = ifelse(residence_type %in% c("_t", "_T"), "total", residence_type),
    wealth_quintile  = str_to_lower(str_trim(wealth_quintile %||% "total")),
    wealth_quintile  = ifelse(wealth_quintile %in% c("_t", "_T"), "total", wealth_quintile),
    
    # Fix obs_status: "_E" = estimate, "_M" = missing, etc.
    obs_status = replace_na(obs_status, "unknown")
  ) %>%
  
  # Remove rows with no country code or no year
  filter(
    !is.na(ref_area),
    nchar(ref_area) == 3,          # keep ISO3 codes only
    !is.na(time_period),
    time_period >= 1990,
    time_period <= as.integer(format(Sys.Date(), "%Y"))
  )

cat(glue("  After type standardisation: {format(nrow(df), big.mark = ',')} rows\n\n"))


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 3 ── Add geographic metadata
# ─────────────────────────────────────────────────────────────────────────────

cat("🌍 Adding geographic metadata...\n")

df <- df %>%
  mutate(
    country_name = countrycode(ref_area, "iso3c", "country.name",   warn = FALSE),
    continent    = countrycode(ref_area, "iso3c", "continent",       warn = FALSE),
    region_wb    = countrycode(ref_area, "iso3c", "region",          warn = FALSE),
    income_group = countrycode(ref_area, "iso3c", "wb",          warn = FALSE)
  ) %>%
  # Drop rows that couldn't be matched to a real country
  filter(!is.na(country_name))

cat(glue("  Countries matched: {n_distinct(df$ref_area)}\n"))
cat(glue("  Regions:           {n_distinct(df$region_wb)}\n"))
cat(glue("  Income groups:     {n_distinct(df$income_group)}\n\n"))


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 4 ── Handle duplicate observations
# ─────────────────────────────────────────────────────────────────────────────

cat("🔍 Checking for and resolving duplicates...\n")

# How many duplicate (country × year × indicator × disaggregation) rows?
n_before <- nrow(df)

df <- df %>%
  group_by(ref_area, time_period, indicator_code, sex,
           residence_type, wealth_quintile) %>%
  arrange(desc(obs_status == "_E"), desc(!is.na(obs_value))) %>%  # prefer estimates
  slice(1) %>%
  ungroup()

n_removed <- n_before - nrow(df)
cat(glue("  Duplicate rows removed: {format(n_removed, big.mark = ',')}\n"))
cat(glue("  Rows remaining:         {format(nrow(df), big.mark = ',')}\n\n"))


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 5 ── Missing value audit & imputation strategy
# ─────────────────────────────────────────────────────────────────────────────

cat("📊 Missing value analysis...\n")

# Overall missingness
pct_missing_overall <- mean(is.na(df$obs_value)) * 100
cat(glue("  Overall obs_value missingness: {round(pct_missing_overall, 1)}%\n\n"))

# Missingness by indicator
missing_by_indicator <- df %>%
  group_by(indicator_code, indicator_label, domain) %>%
  summarise(
    n_total   = n(),
    n_missing = sum(is.na(obs_value)),
    pct_miss  = round(n_missing / n_total * 100, 1),
    .groups   = "drop"
  ) %>%
  arrange(desc(pct_miss))

cat("  Missingness by indicator (top 10):\n")
print(head(missing_by_indicator, 10))
write_csv(missing_by_indicator, "output/tables/missingness_by_indicator.csv")

# Flag indicators with > 60% missing as "sparse" — exclude from modelling wide
sparse_indicators <- missing_by_indicator %>%
  filter(pct_miss > 60) %>%
  pull(indicator_code)

cat(glue("\n  ⚠️  {length(sparse_indicators)} indicators are sparse (>60% missing) ",
         "and will be excluded from wide/modelling dataset.\n\n"))

# Missingness by region
missing_by_region <- df %>%
  group_by(region_wb) %>%
  summarise(
    n_total   = n(),
    n_missing = sum(is.na(obs_value)),
    pct_miss  = round(n_missing / n_total * 100, 1),
    .groups   = "drop"
  ) %>%
  arrange(desc(pct_miss))

cat("  Missingness by region:\n")
print(missing_by_region)
write_csv(missing_by_region, "output/tables/missingness_by_region.csv")


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 6 ── Save long-format clean dataset
# ─────────────────────────────────────────────────────────────────────────────

cat("\n📦 Saving long-format clean dataset (all disaggregations)...\n")

df_long <- df %>%
  select(
    ref_area, country_name, continent, region_wb, income_group,
    domain, indicator_code, indicator_label, unit,
    time_period, obs_value, obs_status,
    sex, residence_type, wealth_quintile
  ) %>%
  arrange(ref_area, indicator_code, time_period)

write_csv(df_long, "data/clean/unicef_long.csv")
cat(glue("  💾 Saved: data/clean/unicef_long.csv  ({format(nrow(df_long), big.mark = ',')} rows)\n\n"))


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 7 ── Create aggregate (national total) dataset — long
# ─────────────────────────────────────────────────────────────────────────────

cat("🔄 Creating aggregate (national / total) subset...\n")

# For modelling and most EDA, use only the "total" (no disaggregation) rows
df_national <- df_long %>%
  filter(
    sex             == "total",
    residence_type  == "total",
    wealth_quintile == "total"
  )

cat(glue("  National-total rows: {format(nrow(df_national), big.mark = ',')}\n\n"))


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 8 ── Most-recent-year snapshot (one row per country per indicator)
# ─────────────────────────────────────────────────────────────────────────────

cat("📅 Creating most-recent-year snapshot...\n")

df_latest <- df_national %>%
  group_by(ref_area, indicator_code) %>%
  filter(!is.na(obs_value)) %>%
  slice_max(order_by = time_period, n = 1, with_ties = FALSE) %>%
  ungroup()

cat(glue("  Snapshot rows: {format(nrow(df_latest), big.mark = ',')}\n"))
cat(glue("  Countries:     {n_distinct(df_latest$ref_area)}\n"))
write_csv(df_latest, "data/clean/unicef_latest_snapshot.csv")
cat("  💾 Saved: data/clean/unicef_latest_snapshot.csv\n\n")


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 9 ── Wide format for modelling
# ─────────────────────────────────────────────────────────────────────────────

cat("↔️  Pivoting to wide format for modelling...\n")

# Use only non-sparse indicators, national total, most recent year
dense_indicators <- setdiff(
  unique(df_latest$indicator_code),
  sparse_indicators
)

df_wide <- df_latest %>%
  filter(indicator_code %in% dense_indicators) %>%
  select(ref_area, country_name, continent, region_wb, income_group,
         indicator_code, obs_value) %>%
  pivot_wider(
    names_from  = indicator_code,
    values_from = obs_value
  ) %>%
  clean_names()

cat(glue("  Wide dataset: {nrow(df_wide)} countries × {ncol(df_wide)} columns\n"))

# Summary of missingness in wide format
wide_missing <- df_wide %>%
  summarise(across(where(is.numeric),
                   ~ round(mean(is.na(.)) * 100, 1))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "pct_missing") %>%
  arrange(desc(pct_missing))

cat("\n  Top 10 most-missing columns in wide format:\n")
print(head(wide_missing, 10))

write_csv(df_wide, "data/clean/unicef_wide.csv")
cat("  💾 Saved: data/clean/unicef_wide.csv\n\n")


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 10 ── Modelling-ready dataset (complete cases / median-imputed)
# ─────────────────────────────────────────────────────────────────────────────

cat("🛠️  Creating modelling-ready dataset (median imputation)...\n")

# Identify numeric columns (indicators)
num_cols <- df_wide %>% select(where(is.numeric)) %>% names()

# Median imputation (by income group to be contextually appropriate)
df_model <- df_wide %>%
  group_by(income_group) %>%
  mutate(across(all_of(num_cols),
                ~ ifelse(is.na(.), median(., na.rm = TRUE), .))) %>%
  ungroup() %>%
  # Final fallback: global median for any remaining NAs
  mutate(across(all_of(num_cols),
                ~ ifelse(is.na(.), median(., na.rm = TRUE), .))) %>%
  # Drop rows that still have ALL numeric columns missing
  filter(rowSums(!is.na(select(., all_of(num_cols)))) > 0)

cat(glue("  Model-ready rows: {nrow(df_model)} countries\n"))
cat(glue("  Remaining NAs: {sum(is.na(select(df_model, all_of(num_cols))))}\n"))

write_csv(df_model, "data/clean/unicef_model_ready.csv")
cat("  💾 Saved: data/clean/unicef_model_ready.csv\n\n")


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 11 ── Time-series panel (for trend analysis)
# ─────────────────────────────────────────────────────────────────────────────

cat("📈 Creating time-series panel...\n")

# Key indicators worth tracking over time
trend_indicators <- c(
  "CME_MRY0T4",    # Under-5 mortality
  "NT_ANT_HAZ_NE2", # Stunting
  "NT_ANT_WHZ_NE2", # Wasting
  "WS_PPL_W-SM",    # Safe water
  "WS_PPL_S-OD",    # Open defecation
  "ED_CR_L1",       # Primary completion
  "MNCH_ANC4",      # ANC 4+ visits
  "MNCH_PENTA3"     # DTP3 immunisation
)

df_trends <- df_national %>%
  filter(
    indicator_code %in% trend_indicators,
    !is.na(obs_value)
  ) %>%
  select(ref_area, country_name, continent, region_wb, income_group,
         indicator_code, indicator_label, unit,
         time_period, obs_value)

write_csv(df_trends, "data/clean/unicef_trends.csv")
cat(glue("  Trend panel: {format(nrow(df_trends), big.mark = ',')} rows\n"))
cat("  💾 Saved: data/clean/unicef_trends.csv\n\n")


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 12 ── Cleaning log / data dictionary
# ─────────────────────────────────────────────────────────────────────────────

cat("📝 Writing data dictionary...\n")

data_dict <- tribble(
  ~file,                         ~description,                               ~rows,         ~notes,
  "data/raw/raw_all_indicators.csv",    "All raw API pulls, concatenated",   nrow(raw),     "Unfiltered, all disaggregations",
  "data/clean/unicef_long.csv",         "Cleaned long-format data",          nrow(df_long), "All disaggregations, validated countries",
  "data/clean/unicef_latest_snapshot.csv", "Most recent obs per country per indicator", nrow(df_latest), "National totals only",
  "data/clean/unicef_wide.csv",         "Wide format: one row per country",  nrow(df_wide), "Most recent year, non-sparse indicators",
  "data/clean/unicef_model_ready.csv",  "Wide + median-imputed",             nrow(df_model),"Ready for regression & clustering",
  "data/clean/unicef_trends.csv",       "Time-series panel, key indicators", nrow(df_trends),"National totals, 8 key indicators"
)

write_csv(data_dict, "output/tables/data_dictionary.csv")
cat("  💾 Saved: output/tables/data_dictionary.csv\n")
print(data_dict)

toc()
cat("\n✅ Data cleaning complete. Run source(\"R/03_eda.R\") next.\n\n")
