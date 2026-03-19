# =============================================================================
# 00_setup.R
# UNICEF Data Science Project — Package Setup & Global Configuration
# =============================================================================
# Purpose : Install all required packages and set project-wide options
# Run once: source("R/00_setup.R")
# =============================================================================

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════╗\n")
cat("║      🌍  UNICEF Child Welfare — Data Science Project            ║\n")
cat("║      Step 0: Environment Setup                                  ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n\n")

# ── 0.1  CRAN packages required ──────────────────────────────────────────────
cran_packages <- c(
  # Data access
  "unicefData",       # UNICEF SDMX API client (the star of the show)
  
  # Data wrangling
  "tidyverse",        # dplyr, tidyr, ggplot2, readr, stringr, purrr, forcats
  "janitor",          # clean_names(), tabyl(), adorn_*()
  "skimr",            # skim() — rich summary statistics
  "naniar",           # missing value visualisation
  "lubridate",        # date/time helpers
  
  # Visualisation
  "ggplot2",          # already in tidyverse but explicit for clarity
  "ggthemes",         # clean_theme(), economist theme
  "ggrepel",          # non-overlapping text labels
  "patchwork",        # compose multiple ggplots
  "scales",           # number formatting helpers
  "RColorBrewer",     # colour palettes
  "viridis",          # perceptually uniform palettes
  "countrycode",      # ISO country code <-> name conversion
  "sf",               # spatial data for maps
  "rnaturalearth",    # world map geometries
  "rnaturalearthdata",# accompanying data for rnaturalearth
  
  # Modelling
  "broom",            # tidy model outputs
  "corrplot",         # correlation matrix plots
  "cluster",          # clustering algorithms
  "factoextra",       # PCA + cluster visualisation
  "caret",            # ML preprocessing + evaluation
  "randomForest",     # Random Forest for variable importance
  "lme4",             # mixed-effects models
  
  # Reporting
  "knitr",            # R Markdown engine
  "kableExtra",       # publication-quality HTML/LaTeX tables
  "rmarkdown",        # R Markdown rendering
  "DT",               # interactive DataTables
  "plotly",           # interactive ggplot2 -> plotly conversion
  "htmlwidgets",      # save interactive widgets
  
  # Utilities
  "glue",             # string interpolation
  "here",             # project-relative file paths
  "tictoc"            # execution timing
)

# ── 0.2  Install missing packages ─────────────────────────────────────────────
installed <- rownames(installed.packages())
to_install <- setdiff(cran_packages, installed)

if (length(to_install) > 0) {
  cat(sprintf("📦 Installing %d missing package(s):\n", length(to_install)))
  cat(paste(" •", to_install, collapse = "\n"), "\n\n")
  install.packages(
    to_install,
    repos      = "https://cloud.r-project.org",
    quiet      = TRUE,
    dependencies = TRUE
  )
  cat("✅ All packages installed.\n\n")
} else {
  cat("✅ All required packages are already installed.\n\n")
}

# ── 0.3  Load core libraries ──────────────────────────────────────────────────
suppressPackageStartupMessages({
  library(unicefData)
  library(tidyverse)
  library(janitor)
  library(skimr)
  library(naniar)
  library(lubridate)
  library(ggrepel)
  library(patchwork)
  library(scales)
  library(RColorBrewer)
  library(viridis)
  library(countrycode)
  library(broom)
  library(corrplot)
  library(cluster)
  library(factoextra)
  library(knitr)
  library(kableExtra)
  library(glue)
  library(here)
  library(tictoc)
})

cat("📚 Core libraries loaded.\n\n")

# ── 0.4  Global ggplot2 theme ─────────────────────────────────────────────────
theme_unicef <- function(base_size = 12) {
  theme_minimal(base_size = base_size) %+replace%
    theme(
      # Titles & captions
      plot.title      = element_text(face = "bold", size = base_size + 3,
                                     colour = "#1a1a2e", margin = margin(b = 6)),
      plot.subtitle   = element_text(size = base_size, colour = "#444466",
                                     margin = margin(b = 10)),
      plot.caption    = element_text(size = base_size - 3, colour = "#888899",
                                     hjust = 0),
      # Axes
      axis.title      = element_text(size = base_size - 1, colour = "#333344"),
      axis.text       = element_text(size = base_size - 2, colour = "#555566"),
      # Grid
      panel.grid.major = element_line(colour = "#EEEEF2", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      # Legend
      legend.position  = "bottom",
      legend.title     = element_text(face = "bold", size = base_size - 1),
      legend.key.size  = unit(0.4, "cm"),
      # Strip (facets)
      strip.text       = element_text(face = "bold", size = base_size - 1,
                                      colour = "#1a1a2e"),
      strip.background = element_rect(fill = "#F0F0F8", colour = NA),
      # Plot margin
      plot.margin      = margin(12, 12, 12, 12)
    )
}

theme_set(theme_unicef())

# ── 0.5  UNICEF brand colour palette ─────────────────────────────────────────
unicef_colours <- list(
  blue        = "#1CABE2",
  dark_blue   = "#374EA2",
  green       = "#00833D",
  orange      = "#F26A21",
  red         = "#E2231A",
  purple      = "#6E2585",
  yellow      = "#FFC20E",
  teal        = "#00AED9",
  light_grey  = "#F0F0F0",
  dark_grey   = "#666666"
)

unicef_palette <- unlist(unicef_colours)

# ── 0.6  Project directory paths ─────────────────────────────────────────────
proj_dirs <- list(
  raw    = "data/raw",
  clean  = "data/clean",
  plots  = "output/plots",
  tables = "output/tables",
  report = "output/report"
)

# Create dirs if they don't exist
invisible(lapply(proj_dirs, dir.create, showWarnings = FALSE, recursive = TRUE))

# ── 0.7  Global options ───────────────────────────────────────────────────────
options(
  scipen    = 999,          # avoid scientific notation
  digits    = 4,
  dplyr.summarise.inform = FALSE,
  readr.show_col_types   = FALSE
)

# ── 0.8  Utility functions shared across all scripts ─────────────────────────

#' Save a ggplot to the plots folder
save_plot <- function(plot, filename, width = 10, height = 7, dpi = 180) {
  path <- file.path(proj_dirs$plots, filename)
  ggsave(path, plot = plot, width = width, height = height, dpi = dpi,
         bg = "white")
  cat(glue("  💾 Saved: {path}\n"))
  invisible(plot)
}

#' Save a data frame to the tables folder
save_table <- function(df, filename) {
  path <- file.path(proj_dirs$tables, filename)
  write_csv(df, path)
  cat(glue("  💾 Saved: {path}\n"))
  invisible(df)
}

#' Add continent/region labels using countrycode
add_region <- function(df, iso3_col = "ref_area") {
  df %>%
    mutate(
      continent = countrycode({{ iso3_col }}, "iso3c", "continent",
                              warn = FALSE),
      region    = countrycode({{ iso3_col }}, "iso3c", "region",
                              warn = FALSE),
      country   = countrycode({{ iso3_col }}, "iso3c", "country.name",
                              warn = FALSE)
    )
}

cat("⚙️  Global configuration set.\n")
cat(glue("📁 Output paths confirmed under: {getwd()}\n\n"))
cat("✅ Setup complete. Run source(\"R/01_data_pull.R\") next.\n\n")