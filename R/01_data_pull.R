# =============================================================================
# 01_data_pull.R
# UNICEF Data Science Project — Data Acquisition
# =============================================================================
# Purpose : Pull all indicator data from UNICEF's SDMX API via unicefData.
#           Saves raw data to data/raw/ as .csv files.
# Depends : 00_setup.R must be sourced first
# =============================================================================

source("R/00_setup.R")

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════╗\n")
cat("║      Step 1: Data Pull — UNICEF SDMX API                       ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n\n")

tic("Total data pull")

# ─────────────────────────────────────────────────────────────────────────────
# SECTION 1 ── Explore what indicators are available
# ─────────────────────────────────────────────────────────────────────────────

cat("📋 Fetching available indicator registry...\n")

# unicefData uses get_unicef() as its main function.
# You can browse indicators with:
#   indicators <- get_unicef_indicators()   # all available indicator codes
#   flows      <- get_unicef_flows()        # data flow catalogue

# The indicator registry maps codes to human-readable labels.
# Key domains and their representative indicator codes:

indicator_manifest <- tribble(
  ~domain,  ~code,                    ~label,                                   ~unit,
  # ── Maternal & Child Health (MNCH) ───────────────────────────────────────
  "MNCH",  "CME_MRY0T4",             "Under-5 mortality rate",                 "per 1,000 live births",
  "MNCH",  "CME_MRY0",               "Infant mortality rate (under-1)",         "per 1,000 live births",
  "MNCH",  "CME_MRY0T4_F",          "Under-5 mortality rate (female)",         "per 1,000 live births",
  "MNCH",  "CME_MRY0T4_M",          "Under-5 mortality rate (male)",           "per 1,000 live births",
  "MNCH",  "CME_MRY0Y4",            "Neonatal mortality rate",                 "per 1,000 live births",
  "MNCH",  "MNCH_SAB",              "Skilled birth attendance",                "% of births",
  "MNCH",  "MNCH_ANC1",             "Antenatal care coverage (1+ visits)",     "% of women",
  "MNCH",  "MNCH_ANC4",             "Antenatal care coverage (4+ visits)",     "% of women",
  "MNCH",  "MNCH_PENTA3",           "DTP3 immunisation coverage",              "% of children",
  "MNCH",  "MNCH_MMR",              "Maternal mortality ratio",                "per 100,000 live births",
  
  # ── Nutrition (NUTR) ─────────────────────────────────────────────────────
  "NUTR",  "NT_ANT_WHZ_NE2",        "Wasting (weight-for-height < -2 SD)",    "% of children < 5",
  "NUTR",  "NT_ANT_HAZ_NE2",        "Stunting (height-for-age < -2 SD)",      "% of children < 5",
  "NUTR",  "NT_ANT_WHZ_PO2",        "Overweight (weight-for-height > +2 SD)", "% of children < 5",
  "NUTR",  "NT_BF_EXBF",            "Exclusive breastfeeding (0–5 months)",   "% of infants",
  "NUTR",  "NT_BF_EIBF",            "Early initiation of breastfeeding",      "% of newborns",
  "NUTR",  "NT_CF_ISSSF_FL",        "Minimum acceptable diet (6–23 m)",       "% of children",
  "NUTR",  "HT_SH_STA_ANEM",        "Anaemia prevalence in women",             "% of women 15–49",
  "NUTR",  "NT_ANT_HAZ_NE3",        "Severe stunting (HAZ < -3 SD)",          "% of children < 5",
  
  # ── Education (EDU) ──────────────────────────────────────────────────────
  "EDU",   "ED_ANAR_L1",            "Out-of-school rate (primary)",            "%",
  "EDU",   "ED_ANAR_L2",            "Out-of-school rate (lower secondary)",    "%",
  "EDU",   "ED_CR_L1",              "Completion rate (primary)",               "%",
  "EDU",   "ED_CR_L2",              "Completion rate (lower secondary)",       "%",
  "EDU",   "ED_CR_L3",              "Completion rate (upper secondary)",       "%",
  "EDU",   "ED_SISNA_L1",           "Gender parity index (primary)",           "ratio F/M",
  "EDU",   "ED_ROFST_L1",           "Foundational reading skills (primary)",   "%",
  "EDU",   "EDUNF_NARA_L1T3",      "Net attendance rate (primary)",           "%",
  "EDU",   "EDUNF_NARA_L2",        "Net attendance rate (lower secondary)",   "%",
  
  # ── Water, Sanitation & Hygiene (WASH) ───────────────────────────────────
  "WASH",  "WS_PPL_W-SM",          "Safely managed drinking water",           "% of population",
  "WASH",  "WS_PPL_W-B",           "Basic drinking water services",           "% of population",
  "WASH",  "WS_PPL_S-SM",          "Safely managed sanitation",               "% of population",
  "WASH",  "WS_PPL_S-B",           "Basic sanitation services",               "% of population",
  "WASH",  "WS_PPL_S-OD",          "Open defecation prevalence",              "% of population",
  "WASH",  "WS_PPL_H-B",           "Basic hygiene services",                  "% of population",
  "WASH",  "WS_PPL_W-ALB",         "At least basic water access",             "% of population",
  "WASH",  "WS_PPL_S-ALB",         "At least basic sanitation access",        "% of population"
)

cat(glue("  → {nrow(indicator_manifest)} indicators defined across ",
         "{n_distinct(indicator_manifest$domain)} domains.\n\n"))

# Save the manifest
write_csv(indicator_manifest, "data/raw/indicator_manifest.csv")
cat("  💾 Saved: data/raw/indicator_manifest.csv\n\n")


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 2 ── Helper: pull one indicator with retry logic
# ─────────────────────────────────────────────────────────────────────────────

#' Pull a single indicator from the UNICEF API with retry and error handling
#'
#' @param code     UNICEF indicator code (e.g. "CME_MRY0T4")
#' @param label    Human-readable label (for messaging)
#' @param start_yr Start year for the pull (default: 2000)
#' @param end_yr   End year for the pull (default: current year)
#' @param retries  Number of retry attempts on network failure
#'
#' @return A tibble of the indicator data, or NULL on failure
pull_indicator <- function(code, label, start_yr = 2000,
                           end_yr = as.integer(format(Sys.Date(), "%Y")),
                           retries = 3) {
  for (attempt in seq_len(retries)) {
    tryCatch({
      cat(glue("  ⬇️  [{code}] {label}"))
      
      df <- unicefdata(
        indicator = code,
        year      = start_yr:end_yr
      )
      
      # Standardise column names
      df <- df %>%
        clean_names() %>%
        mutate(
          indicator_code  = code,
          indicator_label = label
        )
      
      cat(glue(" → {format(nrow(df), big.mark=',')} rows\n"))
      return(df)
      
    }, error = function(e) {
      if (attempt < retries) {
        cat(glue(" ⚠️  Attempt {attempt} failed — retrying...\n"))
        Sys.sleep(2 ^ attempt)  # exponential back-off
      } else {
        cat(glue(" ❌  Failed after {retries} attempts: {conditionMessage(e)}\n"))
        return(NULL)
      }
    })
  }
}


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 3 ── Pull all indicators, domain by domain
# ─────────────────────────────────────────────────────────────────────────────

raw_data_list <- list()

for (dom in unique(indicator_manifest$domain)) {
  
  cat(glue("\n🌐 Domain: {dom}\n"))
  cat(strrep("─", 60), "\n")
  
  domain_df <- indicator_manifest %>% filter(domain == dom)
  domain_list <- list()
  
  for (i in seq_len(nrow(domain_df))) {
    row  <- domain_df[i, ]
    df   <- pull_indicator(code  = row$code,
                           label = row$label)
    
    if (!is.null(df)) {
      df$domain <- dom
      df$unit   <- row$unit
      domain_list[[row$code]] <- df
    }
  }
  
  # Combine domain into one data frame
  if (length(domain_list) > 0) {
    raw_data_list[[dom]] <- bind_rows(domain_list)
    n_rows <- nrow(raw_data_list[[dom]])
    cat(glue("\n  ✅  {dom}: {format(n_rows, big.mark=',')} total rows pulled.\n"))
    
    # Save domain-level raw file
    path <- glue("data/raw/raw_{tolower(dom)}.csv")
    write_csv(raw_data_list[[dom]], path)
    cat(glue("  💾 Saved: {path}\n"))
  }
}


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 4 ── Combine all domains into one master raw dataset
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\n📦 Assembling master raw dataset...\n")

raw_all <- bind_rows(raw_data_list)

cat(glue("  Dimensions: {format(nrow(raw_all), big.mark=',')} rows × {ncol(raw_all)} columns\n"))
cat(glue("  Indicators: {n_distinct(raw_all$indicator_code)}\n"))
cat(glue("  Countries:  {n_distinct(raw_all$ref_area)}\n"))
cat(glue("  Years:      {min(raw_all$time_period, na.rm=TRUE)} – ",
         "{max(raw_all$time_period, na.rm=TRUE)}\n"))

write_csv(raw_all, "data/raw/raw_all_indicators.csv")
cat("  💾 Saved: data/raw/raw_all_indicators.csv\n\n")


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 5 ── Quick data audit (raw)
# ─────────────────────────────────────────────────────────────────────────────

cat("🔍 Quick raw data audit:\n")

audit <- raw_all %>%
  group_by(domain, indicator_code, indicator_label) %>%
  summarise(
    n_obs          = n(),
    n_countries    = n_distinct(ref_area),
    year_min       = min(time_period, na.rm = TRUE),
    year_max       = max(time_period, na.rm = TRUE),
    pct_missing    = round(mean(is.na(obs_value)) * 100, 1),
    .groups        = "drop"
  ) %>%
  arrange(domain, indicator_code)

print(audit, n = 50)
write_csv(audit, "data/raw/raw_audit.csv")
cat("  💾 Saved: data/raw/raw_audit.csv\n\n")

toc()
cat("\n✅ Data pull complete. Run source(\"R/02_data_cleaning.R\") next.\n\n")