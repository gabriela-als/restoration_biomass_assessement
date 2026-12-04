# Data loading and cleaning shared by every figure document.
# Reads data/extraction-rs-gabi-clean.csv and builds `dados` plus the
# palettes and helpers used by the figure code. Paths are relative to the
# repository root, which is where Quarto runs the .qmd files.

required <- c(
  "readr", "dplyr", "tidyr", "stringr", "forcats", "purrr", "tibble",
  "ggplot2", "scales", "viridis", "maps", "patchwork", "sf", "ggspatial",  "ggtext",
  "ggalluvial", "ggvenn", "gridExtra", "eulerr", "ggplotify", "ggrepel", "tidytext",
  "ggforce", "ggfx", "svglite", "ragg", "shadowtext"
)
for (pkg in required) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}
library(readr); library(dplyr); library(tidyr); library(stringr)
library(forcats); library(purrr); library(tibble); library(ggplot2); library(scales)
library(viridis); library(maps); library(patchwork); library(sf); library(ggspatial);library(ggtext)
library(ggalluvial); library(ggvenn); library(gridExtra); library(grid); library(gtable)
library(eulerr); library(ggplotify); library(ggrepel); library(tidytext)

PATH_DATA       <- "data/extraction-rs-gabi-clean.csv"
PATH_ECOREGIONS <- "data/ecoregions_tropical_subtropical_simplified.geojson"

ACCENT  <- "#1B3A5B"
OK_BLUE <- "#2C5BA0"
OK_RED  <- "#C04A2B"
OK_TEAL <- "#3F8F8A"

theme_pub <- function(base_size = 12) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      plot.title.position   = "plot",
      plot.margin           = margin(t = 4, r = 12, b = 4, l = 6),
      axis.title            = element_text(face = "plain", color = "grey20"),
      axis.text             = element_text(color = "grey25"),
      axis.title.x          = element_text(margin = margin(t = 8)),
      axis.title.y          = element_text(margin = margin(r = 8)),
      panel.grid.major.y    = element_line(color = "grey92", linewidth = 0.4),
      panel.grid.major.x    = element_blank(),
      panel.grid.minor      = element_blank(),
      legend.position       = "bottom",
      legend.title          = element_text(face = "bold", size = rel(0.85)),
      legend.text           = element_text(size = rel(0.80)),
      legend.key.height     = unit(8, "pt"),
      strip.text            = element_text(face = "bold", color = "grey15"),
      plot.tag              = element_text(face = "bold", size = 13, color = ACCENT),
      plot.caption          = element_text(face = "bold", size = rel(0.78),
                                            color = ACCENT, hjust = 1,
                                            margin = margin(t = 6)),
      plot.caption.position = "plot"
    )
}
theme_set(theme_pub())

# Helper: standard "n" caption placed outside the plot panel (bottom-right).
n_caption <- function(n, of = NULL, unit = "studies") {
  if (is.null(of)) sprintf("n = %d %s", n, unit)
  else sprintf("n = %d of %d %s", n, of, unit)
}

pal_biome <- c(
  "Tropical & Subtropical Moist Broadleaf Forests"            = "#0B4F25",
  "Tropical & Subtropical Dry Broadleaf Forests"              = "#D49E2A",
  "Tropical & Subtropical Coniferous Forests"                 = "#9BCB7D",
  "Tropical & Subtropical Grasslands, Savannas & Shrublands"  = "#E07A24"
)
pal_biome_short <- c(
  "Trop. & Subtrop. Moist Broadleaf Forests" = "#0B4F25",
  "Trop. & Subtrop. Dry Broadleaf Forests"   = "#D49E2A",
  "Trop. & Subtrop. Savannas & Shrublands"   = "#E07A24",
  "Trop. & Subtrop. Coniferous Forests"      = "#9BCB7D",
  "Deserts & Xeric Shrublands"               = "#A05A2C",
  "Mediterranean Forests & Scrub"            = "#3F8F8A",
  "Montane Grasslands & Shrublands"          = "#6A4C9C",
  "Temperate Broadleaf & Mixed Forests"      = "#2C5BA0",
  "Mixed (multi-biome)"                      = "#9C9C9C"
)
pal_biomass_method <- c(
  "Allometric equation from literature" = "#2C5BA0",
  "Equation development through destructive harvesting" = "#C04A2B",
  "Allometric equations combined with destructive sampling for specific pools" = "#E8A219",
  "Assessed through wood volume" = "#0E8A6E",
  "Destructive harvesting with proportional extrapolation" = "#6A4C9C"
)
# Shared restoration-method colours used across figures (map, bars, AGB
# trajectories, etc.): plantings = dark green, naturally regenerating = lime,
# both strategies = purple.
COL_ACTIVE  <- "#1B7A3E"
COL_PASSIVE <- "#B8D94C"
COL_BOTH    <- "#6A4C9C"
# Darker forest green for Old Growth Forests (equation-origin charts).
COL_CONSERVED <- "#0B4F25"
# Canonical `method` labels (match the CSV):
#   Naturally regenerating forests | Restoration plantings | Both
# Named-vector order = legend / stack bottom -> top for bars.
pal_method <- c(
  "Naturally regenerating forests" = COL_PASSIVE,
  "Restoration plantings"          = COL_ACTIVE,
  "Both"                           = COL_BOTH
)
pal_method_label <- function(x) {
  dplyr::recode(as.character(x),
    "passive"                     = "Naturally regenerating forests",
    "secondary forests"           = "Naturally regenerating forests",
    "passive restoration"         = "Naturally regenerating forests",
    "active"                      = "Restoration plantings",
    "active restoration"          = "Restoration plantings",
    "active and passive"          = "Both",
    "both restoration strategies" = "Both",
    "Both restoration strategies" = "Both",
    .default = as.character(x)
  )
}
# Collapse raw `method` onto the three CSV labels above (keeps legacy aliases).
merge_method <- function(x) {
  s <- str_to_lower(str_trim(coalesce(as.character(x), "")))
  case_when(
    s %in% c("naturally regenerating forests", "passive",
             "secondary forests", "passive restoration") ~ "Naturally regenerating forests",
    s %in% c("restoration plantings", "active",
             "active restoration")                       ~ "Restoration plantings",
    s %in% c("both", "active and passive",
             "both restoration strategies")              ~ "Both",
    !nzchar(s)                                           ~ NA_character_,
    TRUE                                                 ~ NA_character_
  )
}

is_blank <- function(x) is.na(x) | !nzchar(str_trim(as.character(x)))
na_token <- function(x) {
  s <- str_to_lower(str_trim(coalesce(as.character(x), "")))
  is.na(x) | s == "" | s == "na" | s == "n/a"
}
first_number <- function(x) {
  m <- str_extract(as.character(x), "-?\\d+(?:[\\.,]\\d+)?")
  as.numeric(str_replace(m, ",", "."))
}
mean_range_or_first <- function(x) {
  s <- as.character(x)
  if (is.na(s) || !nzchar(s)) return(NA_real_)
  s <- str_replace(s, ",", ".")
  m <- str_match(s, "(\\d+(?:\\.\\d+)?)\\s*(?:to|a|\\u2013|-)\\s*(\\d+(?:\\.\\d+)?)")
  if (!is.na(m[1, 1])) return(mean(c(as.numeric(m[1, 2]), as.numeric(m[1, 3]))))
  first_number(s)
}
single_country <- function(x) {
  x <- str_trim(x); x <- str_replace(x, ";.*$", "")
  str_replace(x, " and .*$", "")
}
short_biome <- function(x) {
  x <- str_trim(x)
  case_when(
    is_blank(x) ~ NA_character_,
    str_detect(x, ";") ~ "Mixed (multi-biome)",
    str_detect(x, "Tropical & Subtropical Moist") ~ "Trop. & Subtrop. Moist Broadleaf Forests",
    str_detect(x, "Tropical & Subtropical Dry") ~ "Trop. & Subtrop. Dry Broadleaf Forests",
    str_detect(x, "Tropical & Subtropical Grasslands") ~ "Trop. & Subtrop. Savannas & Shrublands",
    str_detect(x, "Tropical & Subtropical Conif") ~ "Trop. & Subtrop. Coniferous Forests",
    str_detect(x, "Deserts") ~ "Deserts & Xeric Shrublands",
    str_detect(x, "Mediterranean") ~ "Mediterranean Forests & Scrub",
    str_detect(x, "Montane Grasslands") ~ "Montane Grasslands & Shrublands",
    str_detect(x, "Temperate Broadleaf") ~ "Temperate Broadleaf & Mixed Forests",
    TRUE ~ x
  )
}
std_biomass_method <- function(x) {
  # Prefer the exact CSV label; only fall back for legacy synonyms.
  # "proportional extrapolation" MUST be matched before the generic
  # "destructive" branch, otherwise those studies are swallowed by
  # "Equation development through destructive harvesting".
  s <- str_trim(coalesce(x, ""))
  s_l <- str_to_lower(s)
  case_when(
    !nzchar(s_l) | s_l %in% c("na", "n/a") ~ NA_character_,
    s %in% names(pal_biomass_method) ~ s,
    str_detect(s_l, "combined with destructive") ~
      "Allometric equations combined with destructive sampling for specific pools",
    str_detect(s_l, "wood volume|geometric volume") ~
      "Assessed through wood volume",
    str_detect(s_l, "literature") ~
      "Allometric equation from literature",
    str_detect(s_l, "proportional (scaling|extrapolation)") ~
      "Destructive harvesting with proportional extrapolation",
    str_detect(s_l, "equation development|destructive") ~
      "Equation development through destructive harvesting",
    TRUE ~ s
  )
}
mention_table <- function(values, drop_blank = TRUE) {
  out <- values %>% str_split(";") %>% unlist() %>% str_trim()
  if (drop_blank) out <- out[nzchar(out)]
  tibble(category = out) %>% count(category, sort = TRUE)
}
sort_ids <- function(x) {
  x <- x[!is.na(x) & nzchar(x)]
  num <- suppressWarnings(as.numeric(x))
  x[order(is.na(num), num, x)]
}

raw <- read_csv(
  PATH_DATA, show_col_types = FALSE,
  col_types = cols(.default = col_character()),
  locale = locale(encoding = "UTF-8")
) %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), "", .x))) %>%
  mutate(status_final = ifelse(nzchar(str_trim(status_final)),
                               str_trim(status_final), "missing"))

dados <- raw %>% filter(tolower(status_final) == "yes")
n_studies <- nrow(dados)

dados <- dados %>%
  mutate(
    country_clean = single_country(country),
    biome_short   = short_biome(biome),
    pub_year      = suppressWarnings(as.integer(pub_year_std)),
    precip_mm     = suppressWarnings(as.numeric(str_replace(
                       str_extract(precipitation_year_mm_std, "\\d+(?:[\\.,]\\d+)?"), ",", "."))),
    temp_c        = suppressWarnings(as.numeric(str_replace(
                       str_extract(mean_temperature_celcius_std, "-?\\d+(?:[\\.,]\\d+)?"), ",", "."))),
    elev_m        = suppressWarnings(as.numeric(str_replace(
                       str_extract(mean_elevation_m_std, "-?\\d+(?:[\\.,]\\d+)?"), ",", "."))),
    age_num       = vapply(restoration_age_years_std, mean_range_or_first, numeric(1)),
    agb_num       = vapply(AGB_estimate_ton_per_ha_std, mean_range_or_first, numeric(1)),
    sampled_m2    = vapply(.data[["total area sampled/ site (m2)"]], function(x) {
                       if (is_blank(x)) return(NA_real_)
                       parts <- str_trim(str_split(x, ";")[[1]])
                       nums  <- suppressWarnings(as.numeric(str_replace(
                         str_extract(parts, "\\d+(?:[\\.,]\\d+)?"), ",", ".")))
                       if (all(is.na(nums))) NA_real_ else sum(nums, na.rm = TRUE)
                     }, numeric(1)),
    # Parse restored area from the RAW column with unit awareness (ha / km2 / m2).
    # Pure numeric / ";"-separated cells are treated as m2. Free-text prose
    # without an explicit area unit is left as NA (avoids e.g. "27 fragmentos" -> 27).
    restored_m2   = vapply(total_area_restored_m2_raw, function(x) {
                       if (is_blank(x)) return(NA_real_)
                       s <- str_to_lower(str_replace_all(x, ",", "."))
                       s <- str_replace_all(s, "\u00a0", " ")
                       # Explicit hectares
                       ha <- str_match_all(s, "(\\d+(?:\\.\\d+)?)\\s*ha\\b")[[1]]
                       if (nrow(ha) > 0)
                         return(sum(as.numeric(ha[, 2]), na.rm = TRUE) * 10000)
                       # Explicit km2
                       km <- str_match_all(s, "(\\d+(?:\\.\\d+)?)\\s*km\\s*[2\u00b2]?")[[1]]
                       if (nrow(km) > 0)
                         return(sum(as.numeric(km[, 2]), na.rm = TRUE) * 1e6)
                       # Explicit m2
                       m2 <- str_match_all(s, "(\\d+(?:\\.\\d+)?)\\s*m\\s*[2\u00b2]")[[1]]
                       if (nrow(m2) > 0)
                         return(sum(as.numeric(m2[, 2]), na.rm = TRUE))
                       # Pure numeric / semicolon list -> assume m2
                       if (str_detect(str_trim(x), "^[\\d\\s,.;]+$")) {
                         parts <- str_trim(str_split(x, ";")[[1]])
                         nums  <- suppressWarnings(as.numeric(str_replace(parts, ",", ".")))
                         if (!all(is.na(nums))) return(sum(nums, na.rm = TRUE))
                       }
                       NA_real_
                     }, numeric(1)),
    restored_ha   = restored_m2 / 10000,
    sampled_ha    = sampled_m2 / 10000,
    pct_sampled   = ifelse(!is.na(sampled_m2) & !is.na(restored_m2) & restored_m2 > 0,
                           100 * sampled_m2 / restored_m2, NA_real_),
    biomass_method = std_biomass_method(`method for biomass assessment`),
    method         = merge_method(method)
  )

# Sampling intensity % provided in the sheet (authoritative for the >=80% rule)
if ("Divisao" %in% names(dados)) {
  dados$divisao_pct <- suppressWarnings(as.numeric(str_replace_all(
    str_replace_all(str_trim(dados$Divisao), "%", ""), ",", ".")))
} else {
  dados$divisao_pct <- NA_real_
}

# --- Chave (2004) error typology --------------------------------------------
# Four exclusive sources of uncertainty in AGB estimates:
# (1) tree measurement; (2) allometric model choice; (3) within-plot sampling;
# (4) representativeness of a plot network at landscape scale.
pal_chave <- c(
  "Type 1 \u2014 Measurement"            = "#3F8F8A",
  "Type 2 \u2014 Allometric model"       = "#C04A2B",
  "Type 3 \u2014 Within-plot sampling"   = "#E8A219",
  "Type 4 \u2014 Landscape / among-plot" = "#2C5BA0",
  "Multiple"                             = "#6A4C9C",
  "Not reported"                         = "grey75"
)
map_chave_error <- function(err_type, reported) {
  rep <- str_trim(coalesce(reported, ""))
  et  <- str_to_lower(str_trim(coalesce(err_type, "")))
  case_when(
    rep == "No" | !nzchar(rep)                          ~ "Not reported",
    str_detect(et, "multiple")                          ~ "Multiple",
    str_detect(et, "type\\s*1|measurement")             ~ "Type 1 \u2014 Measurement",
    str_detect(et, "type\\s*2|allometric|model")        ~ "Type 2 \u2014 Allometric model",
    str_detect(et, "type\\s*3|within[- ]plot")          ~ "Type 3 \u2014 Within-plot sampling",
    str_detect(et, "type\\s*4|among[- ]plot|landscape") ~ "Type 4 \u2014 Landscape / among-plot",
    TRUE                                                ~ "Multiple"
  )
}

# --- Equation scope: the original CSV classes -------------------------------
# `method for biomass assessment` is kept exactly as extracted (5 classes),
# with the same colours as the biomass-method palette.
pal_eq_scope <- pal_biomass_method
map_eq_scope <- function(method) {
  s <- str_trim(coalesce(method, ""))
  ifelse(nzchar(s), std_biomass_method(s), NA_character_)
}

# --- Equation provenance: source vegetation and spatial match ---------------
# Two extraction columns describing WHERE the allometric equation came from,
# kept with their exact CSV classes (no grouping):
#   `equations developed from restored, conserved or secondary forests areas`
#   `same region of the experiment`
# Levels are ordered from "closest to the restoration site" to "farthest".
pal_eq_source <- c(
  "Restoration plantings"            = COL_ACTIVE,
  "Naturally regenerating forests"   = COL_PASSIVE,
  "Old Growth Forests"               = COL_CONSERVED,
  "Multiple origins"                 = "#9C9C9C"
)
# Raw CSV values remapped to the display names used in F2/F3/provenance.
map_eq_source <- function(x) {
  s <- str_to_lower(str_trim(coalesce(as.character(x), "")))
  case_when(
    na_token(x) | !nzchar(s)      ~ NA_character_,
    s == "restored"               ~ "Restoration plantings",
    s == "secondary forests"      ~ "Naturally regenerating forests",
    s == "conserved"              ~ "Old Growth Forests",
    s == "more than one equation" ~ "Multiple origins",
    TRUE                          ~ NA_character_
  )
}
pal_eq_region <- c(
  "same area"              = "#1B3A5B",
  "same biome"             = "#2C5BA0",
  "same country"           = "#3F8F8A",
  "same continent"         = "#E8A219",
  "global"                 = "#C04A2B",
  "more than one equation" = "#9C9C9C"
)
clean_class <- function(x) {
  s <- str_to_lower(str_trim(coalesce(as.character(x), "")))
  ifelse(na_token(x), NA_character_, s)
}

# First numeric token of a messy error / AGB cell ("4.4; 2.2" -> 4.4).
# Text-only cells ("Graphically reported", "Different unit") stay NA.
first_num_cell <- function(x) {
  s <- str_trim(coalesce(as.character(x), ""))
  if (!nzchar(s)) return(NA_real_)
  if (str_detect(str_to_lower(s), "graphic|different unit|not reported")) return(NA_real_)
  suppressWarnings(as.numeric(str_extract(str_replace_all(s, ",", "."), "\\d+(?:\\.\\d+)?")))
}

dados <- dados %>%
  mutate(
    error_chave   = factor(map_chave_error(Error_Type, Reported_AGB_AGC_Error),
                           levels = names(pal_chave)),
    eq_scope      = factor(map_eq_scope(`method for biomass assessment`),
                           levels = names(pal_eq_scope)),
    eq_source_area = factor(
      map_eq_source(`equations developed from restored, conserved or secondary forests areas`),
      levels = names(pal_eq_source)),
    eq_region_match = factor(clean_class(`same region of the experiment`),
                             levels = names(pal_eq_region)),
    abs_err_num   = vapply(Absolute_Error_Mg_ha, first_num_cell, numeric(1)),
    rel_err_num   = vapply(Relative_Error_Percent, first_num_cell, numeric(1)),
    # Standardized Error_Metric label -- kept EXACTLY as extracted (no
    # collapsing) because Standard error / Standard deviation / 95% CI /
    # Range / etc. are NOT the same statistic and must never be pooled
    # together as if they were comparable magnitudes of "the error".
    error_metric_std = str_trim(coalesce(Error_Metric, "")),
    error_metric_std = ifelse(nzchar(error_metric_std), error_metric_std, NA_character_),
    reports_error = Reported_AGB_AGC_Error %in%
      c("Yes, for AGB", "Yes, for AGC", "Yes, for both")
  )

# --- Put every convertible error onto ONE common scale: Standard error ------
# Standard error, Standard deviation and a 95% confidence interval are all
# related to the same underlying precision, just scaled differently:
#   SE = SD / sqrt(n)                (n = replicates behind the mean)
#   SE = (95% CI half-width) / 1.96  (normal approximation)
# Pooling them untransformed -- as an early version of these figures did --
# is wrong, because SD is typically ~sqrt(n) times larger than SE.
#
# The values come from the DEDICATED standardized columns, never from the
# free-text `Absolute_Error_Mg_ha` (which mixes AGB and AGC in one cell and
# does not say which statistic each number is):
#   AGB_SE_std / AGB_SD_std / `AGB_95% Confidence Interval_std`
#   AGC_SE_std / AGC_SD_std / `AGC_95% Confidence Interval_std`
# AGC values (error AND estimate) are converted to a biomass basis with the
# IPCC carbon fraction (C = biomass x 0.47), which brings in the studies that
# only report carbon. For the RELATIVE error the factor cancels out, so the
# choice of 0.47 only affects the absolute-error axis.
CARBON_FRACTION <- 0.47

# Cells are frequently ";"-separated per site/age, so we always take the FIRST
# entry, consistently for error, estimate and n -- they then all describe the
# same site. Ranges ("40-64") are averaged.
first_part_num <- function(x) {
  s <- str_trim(coalesce(as.character(x), ""))
  if (!nzchar(s)) return(NA_real_)
  mean_range_or_first(str_trim(str_split(s, ";")[[1]][1]))
}
# The CI columns hold EITHER the full interval ("78.46-152.46", half-width =
# (hi - lo)/2) OR a single +/- value that is already the half-width.
ci_half_width <- function(x) {
  s <- str_trim(coalesce(as.character(x), ""))
  if (!nzchar(s)) return(NA_real_)
  s <- str_replace_all(str_trim(str_split(s, ";")[[1]][1]), ",", ".")
  m <- str_match(s, "(\\d+(?:\\.\\d+)?)\\s*(?:to|\u2013|\u2014|-)\\s*(\\d+(?:\\.\\d+)?)")
  if (!is.na(m[1, 1])) return((as.numeric(m[1, 3]) - as.numeric(m[1, 2])) / 2)
  first_number(s)
}
col_num <- function(col) vapply(dados[[col]], first_part_num, numeric(1))
col_ci  <- function(col) vapply(dados[[col]], ci_half_width, numeric(1))

agb_est <- col_num("AGB_estimate_ton_per_ha_std")
agc_est <- col_num("AGC_estimate_ton_per_ha_std")
agb_se  <- col_num("AGB_SE_std");  agc_se <- col_num("AGC_SE_std")
agb_sd  <- col_num("AGB_SD_std");  agc_sd <- col_num("AGC_SD_std")
agb_ci  <- col_ci("AGB_95% Confidence Interval_std")
agc_ci  <- col_ci("AGC_95% Confidence Interval_std")

# n = number of replicates the mean +/- error was computed over. The extraction
# column `n areas (restored) evaluated` is the direct source; it agrees with
# (area sampled / plot size) in 21 of the 22 SD studies where both exist, and
# additionally covers studies with no sampled-area value (e.g. id 182).
n_areas_eval    <- col_num("n areas (restored) evaluated")
plot_size_first <- col_num("plot size (m2)")
sampled_first   <- col_num("total area sampled/ site (m2)")
n_plots_derived <- sampled_first / plot_size_first
n_eff_error <- ifelse(!is.na(n_areas_eval) & n_areas_eval > 1, n_areas_eval,
                      ifelse(!is.na(n_plots_derived) & n_plots_derived > 1,
                             n_plots_derived, NA_real_))

# Mean biomass used by the error figures: AGB when extracted, otherwise the
# reported AGC put on a biomass basis. (`agb_num` above is left untouched, so
# the AGB-trajectory figures keep using AGB as extracted.)
agb_for_err     <- ifelse(!is.na(agb_est), agb_est, agc_est / CARBON_FRACTION)
agb_for_err_src <- ifelse(!is.na(agb_est), "AGB as extracted",
                          ifelse(!is.na(agc_est), "AGC / 0.47", NA_character_))

# Error on the SE scale, taken from the pool whose estimate we are using, so
# error and biomass always refer to the same quantity. Within a pool the
# preference is SE > 95% CI > SD, because each extra step adds assumptions.
se_scale <- function(se, ci, sd, n, fac) {
  case_when(
    !is.na(se) ~ se * fac,
    !is.na(ci) ~ ci * fac / 1.96,
    !is.na(sd) & !is.na(n) & n > 1 ~ sd * fac / sqrt(n),
    TRUE ~ NA_real_
  )
}
se_label <- function(se, ci, sd, n, pool) {
  case_when(
    !is.na(se) ~ paste0("SE (", pool, ")"),
    !is.na(ci) ~ paste0("95% CI / 1.96 (", pool, ")"),
    !is.na(sd) & !is.na(n) & n > 1 ~ paste0("SD / sqrt(n) (", pool, ")"),
    !is.na(sd) ~ paste0("SD but no usable n (", pool, ")"),
    TRUE ~ NA_character_
  )
}
raw_value <- function(se, ci, sd) {
  case_when(!is.na(se) ~ se, !is.na(ci) ~ ci, !is.na(sd) ~ sd, TRUE ~ NA_real_)
}
use_agb  <- !is.na(agb_est)
err_agb  <- se_scale(agb_se, agb_ci, agb_sd, n_eff_error, 1)
err_agc  <- se_scale(agc_se, agc_ci, agc_sd, n_eff_error, 1 / CARBON_FRACTION)
lab_agb  <- se_label(agb_se, agb_ci, agb_sd, n_eff_error, "AGB")
lab_agc  <- se_label(agc_se, agc_ci, agc_sd, n_eff_error, "AGC")
raw_agb  <- raw_value(agb_se, agb_ci, agb_sd)
raw_agc  <- raw_value(agc_se, agc_ci, agc_sd)
# Studies reporting both: use AGB (no carbon conversion); fall back to AGC.
err_se_std <- ifelse(use_agb & !is.na(err_agb), err_agb,
                     ifelse(use_agb, NA_real_, err_agc))
err_se_src <- ifelse(use_agb & !is.na(err_agb), lab_agb,
                     ifelse(use_agb, lab_agb, lab_agc))
err_raw    <- ifelse(use_agb, raw_agb, raw_agc)

dados <- dados %>%
  mutate(
    plot_size_first = plot_size_first,
    sampled_first   = sampled_first,
    n_areas_eval    = n_areas_eval,
    n_eff_error     = n_eff_error,
    agb_for_err     = agb_for_err,
    agb_for_err_src = agb_for_err_src,
    err_se_std      = err_se_std,
    err_se_src      = err_se_src,
    err_raw         = err_raw,   # value as extracted, before the SE conversion
    # Standardized relative error: standardized error (SE scale) as a % of the
    # study's mean biomass -- NOT the raw, sparse and metric-heterogeneous
    # `Relative_Error_Percent` column.
    rel_se_std  = ifelse(!is.na(err_se_std) & !is.na(agb_for_err) & agb_for_err > 0,
                        100 * err_se_std / agb_for_err, NA_real_),
    # A standard error above half of the mean means the extracted error and
    # estimate cannot be describing the same quantity (e.g. id a050, whose
    # AGC_SE_std list is not aligned with AGC_estimate_ton_per_ha_std) or the
    # dispersion is so large that the mean is meaningless (id 198, SD 3.97 for
    # a mean of 2.65). These are flagged for re-extraction, not plotted.
    err_implausible = !is.na(rel_se_std) & rel_se_std > 50
  )

parse_first_coord <- function(text) {
  if (is_blank(text)) return(c(NA_real_, NA_real_))
  first <- str_split(text, ";")[[1]][1]
  nums  <- str_extract_all(first, "-?\\d+(?:\\.\\d+)?")[[1]]
  if (length(nums) < 2) return(c(NA_real_, NA_real_))
  as.numeric(nums[1:2])
}
coords <- t(vapply(dados$coordinates_dd_std, parse_first_coord, numeric(2)))
dados$lat <- coords[, 1]
dados$lon <- coords[, 2]

# --- Per-observation (long) view for chronosequence figures -----------------
expand_vectors <- function(df, vec_cols) {
  vec_cols <- intersect(vec_cols, names(df))
  if (length(vec_cols) == 0) {
    df$obs_idx <- 1L
    return(df)
  }
  static_cols <- setdiff(names(df), vec_cols)
  out_list <- vector("list", nrow(df))
  for (i in seq_len(nrow(df))) {
    row <- df[i, , drop = FALSE]
    splits <- lapply(vec_cols, function(c) {
      v <- as.character(row[[c]])
      if (is.na(v) || !nzchar(v)) return(NA_character_)
      parts <- str_trim(str_split(v, ";")[[1]])
      parts[!nzchar(parts)] <- NA_character_
      parts
    })
    names(splits) <- vec_cols
    n_max <- max(vapply(splits, length, integer(1)))
    splits <- lapply(splits, function(v) {
      if (length(v) == n_max)        v
      else if (length(v) == 1)        rep(v, n_max)
      else                            c(v, rep(NA_character_, n_max - length(v)))
    })
    static <- as.list(row[static_cols])
    static <- lapply(static, function(x) rep(x, n_max))
    out_list[[i]] <- as_tibble(c(static, splits,
                                 list(obs_idx = seq_len(n_max))))
  }
  bind_rows(out_list)
}

parse_num <- function(x) {
  s <- str_replace(as.character(x), ",", ".")
  m <- str_extract(s, "-?\\d+(?:\\.\\d+)?")
  suppressWarnings(as.numeric(m))
}

vec_cols_slides <- c(
  "restoration_age_years_std", "AGB_estimate_ton_per_ha_std",
  "total area sampled/ site (m2)", "allometric_equation_reference_std"
)
vec_cols_slides <- intersect(vec_cols_slides, names(dados))
dados_long <- expand_vectors(dados, vec_cols_slides) %>%
  mutate(
    age_obs     = ifelse(na_token(restoration_age_years_std),
                         NA_real_, parse_num(restoration_age_years_std)),
    agb_obs     = ifelse(na_token(AGB_estimate_ton_per_ha_std),
                         NA_real_, parse_num(AGB_estimate_ton_per_ha_std)),
    sampled_obs = ifelse(na_token(.data[["total area sampled/ site (m2)"]]),
                         NA_real_, parse_num(.data[["total area sampled/ site (m2)"]]))
  )
n_obs <- nrow(dados_long)


# --- plot_ages_new: expand to individual plots (age + method) ----------------
# Formats: "17 (9x)"; "5 (10x)p; 5 (5x)n"; "3; 3; 4"; "2,95 (35x)".
# Frequency (nx) optional; repeated ages count as separate plots.
# For method == "Both": suffix p = Restoration plantings, n = Naturally regenerating.
# NA tokens / unparseable tokens are dropped (not imputed).
parse_plot_ages_new <- function(text, method) {
  empty <- tibble(age = numeric(), method_plot = character())
  if (is_blank(text) || na_token(text)) return(empty)
  method <- as.character(method)
  if (length(method) != 1L || is.na(method) || !nzchar(method)) return(empty)

  tokens <- str_trim(str_split(as.character(text), ";")[[1]])
  tokens <- tokens[nzchar(tokens)]
  if (!length(tokens)) return(empty)

  # Drop explicit NA tokens before regex (e.g. "NA (5x)")
  tokens <- tokens[!str_detect(str_to_lower(tokens), "^na\\b")]
  if (!length(tokens)) return(empty)

  m <- str_match(
    tokens,
    "^(\\d+(?:[.,]\\d+)?)\\s*(?:\\(\\s*(\\d+)\\s*x\\s*\\))?\\s*([pPnN])?\\s*$"
  )
  ok <- !is.na(m[, 1])
  if (!any(ok)) return(empty)
  m <- m[ok, , drop = FALSE]

  age  <- suppressWarnings(as.numeric(str_replace(m[, 2], ",", ".")))
  freq <- ifelse(is.na(m[, 3]) | !nzchar(m[, 3]), 1L, as.integer(m[, 3]))
  suf  <- str_to_lower(dplyr::coalesce(m[, 4], ""))

  if (identical(method, "Both")) {
    method_plot <- dplyr::case_when(
      suf == "p" ~ "Restoration plantings",
      suf == "n" ~ "Naturally regenerating forests",
      TRUE       ~ NA_character_
    )
  } else {
    method_plot <- rep(method, length(age))
  }

  keep <- !is.na(age) & age >= 0 & !is.na(method_plot) & !is.na(freq) & freq > 0
  if (!any(keep)) return(empty)

  tibble(
    age         = rep(age[keep], times = freq[keep]),
    method_plot = rep(method_plot[keep], times = freq[keep])
  )
}

df_plot_ages <- dados %>%
  filter(!is_blank(plot_ages_new), !na_token(plot_ages_new), !is.na(method)) %>%
  transmute(id, method, plot_ages_new) %>%
  mutate(parsed = purrr::map2(plot_ages_new, method, parse_plot_ages_new)) %>%
  select(id, parsed) %>%
  tidyr::unnest(parsed) %>%
  rename(method = method_plot)


# Top-N equations within each group (for faceted bar charts)
per_group_top <- function(df, top_n = 8) {
  totals <- df %>%
    group_by(group_var) %>%
    summarise(group_total = n_distinct(id), .groups = "drop") %>%
    arrange(desc(group_total))
  df %>%
    group_by(group_var, equation) %>%
    summarise(n = n_distinct(id), .groups = "drop") %>%
    arrange(desc(n)) %>%
    group_by(group_var) %>%
    slice_max(order_by = n, n = top_n, with_ties = FALSE) %>%
    ungroup() %>%
    left_join(totals, by = "group_var") %>%
    mutate(
      panel = paste0(stringr::str_wrap(as.character(group_var), width = 28),
                     "\n(n = ", group_total, ")"),
      panel = fct_reorder(panel, -group_total)
    )
}
plot_per_group <- function(df, fig_title, fig_subtitle = NULL, ncol = 2,
                            fig_caption = NULL) {
  ggplot(df, aes(x = n, y = tidytext::reorder_within(equation, n, panel),
                 fill = panel)) +
    geom_col(width = 0.78, show.legend = FALSE) +
    geom_text(aes(label = n), hjust = -0.18, size = 2.8, color = "grey25") +
    tidytext::scale_y_reordered() +
    facet_wrap(~ panel, ncol = ncol, scales = "free") +
    scale_fill_viridis_d(option = "D", begin = 0.15, end = 0.85) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.30)),
                       breaks = scales::pretty_breaks(3)) +
    labs(title = fig_title, subtitle = fig_subtitle,
         x = "Number of studies", y = NULL,
         caption = fig_caption) +
    theme(panel.grid.major.y = element_blank(),
          axis.text.y  = element_text(size = rel(0.72)),
          strip.text   = element_text(size = rel(0.85), lineheight = 1.1,
                                      margin = margin(t = 5, b = 5)),
          strip.clip   = "off")
}

# --- Helper for the speaker-note observations --------------------------------
fmt_excl <- function(ids) {
  ids <- sort_ids(ids)
  if (!length(ids)) sprintf("none (all %d shown)", n_studies)
  else sprintf("n = %d (%s)", length(ids), paste(ids, collapse = ", "))
}
# "yes" detector for inclusion columns (cell starts with "yes", not "no")
yn <- function(x) {
  s <- str_to_lower(coalesce(x, ""))
  ifelse(str_detect(s, "^yes") & !str_detect(s, "^no"), "Y", "N")
}

# --- Verification tables (rendered as images) --------------------------------
# Frequency table (value -> count) with a TOTAL row; all columns as character.
ftab <- function(x, lab = "Value") {
  x <- ifelse(is.na(x) | !nzchar(str_trim(as.character(x))), "(blank)", as.character(x))
  d <- tibble(v = x) %>% count(v, name = "n") %>% arrange(desc(n))
  out <- tibble(!!lab := d$v, n = as.character(d$n))
  bind_rows(out, tibble(!!lab := "TOTAL", n = as.character(sum(d$n))))
}
# Frequency table with an extra mapping column (e.g. Venn Y/N, or class label)
ftab_map <- function(x, mapfun, lab = "Value", map_lab = "Used as") {
  x <- ifelse(is.na(x) | !nzchar(str_trim(as.character(x))), "(blank)", as.character(x))
  d <- tibble(v = x) %>% count(v, name = "n") %>%
    mutate(m = mapfun(v)) %>% arrange(m, desc(n))
  out <- tibble(!!lab := d$v, !!map_lab := d$m, n = as.character(d$n))
  bind_rows(out, tibble(!!lab := "TOTAL", !!map_lab := "", n = as.character(sum(d$n))))
}
# Reshape a 2-column freq table into `k` side-by-side (value, n) blocks
wide_freq <- function(tb, k) {
  nm <- names(tb); n <- nrow(tb); per <- ceiling(n / k); pad <- per * k - n
  if (pad > 0) {
    add <- as.data.frame(matrix("", pad, ncol(tb)), stringsAsFactors = FALSE)
    names(add) <- nm; tb <- rbind(tb, add)
  }
  out <- do.call(cbind, lapply(seq_len(k),
            function(j) tb[((j - 1) * per + 1):(j * per), , drop = FALSE]))
  colnames(out) <- rep(nm, k); out
}
# A titled table grob, top-anchored; long tables are widened into `nsplit` blocks
tgrob <- function(tb, title, nsplit = 1, fs = 8) {
  if (nsplit > 1 && nrow(tb) > nsplit) tb <- wide_freq(tb, nsplit)
  th <- gridExtra::ttheme_minimal(
    base_size = fs,
    core    = list(fg_params = list(hjust = 0, x = 0.05),
                   bg_params = list(fill = c("grey98", "white"))),
    colhead = list(fg_params = list(fontface = "bold", col = "#1B3A5B"),
                   bg_params = list(fill = "grey92")))
  g <- gridExtra::tableGrob(tb, rows = NULL, theme = th)
  # add a top margin row + a title row spanning all columns (inside the gtable)
  g <- gtable::gtable_add_rows(g, heights = grid::unit(c(1.6, 1.7), "lines"), pos = 0)
  g <- gtable::gtable_add_grob(g, grid::textGrob(title,
         gp = grid::gpar(fontface = "bold", fontsize = fs + 1, col = "#1B3A5B")),
         t = 2, l = 1, r = ncol(g))
  # anchor the whole table to the top of whatever cell it is placed in
  grid::grobTree(g, vp = grid::viewport(y = 1, just = "top", height = grid::grobHeight(g)))
}
# split a ";"-separated column into its trimmed non-blank parts (mentions)
split_parts <- function(x, drop = character(0)) {
  p <- unlist(str_split(x, ";")); p <- str_trim(p)
  p <- p[nzchar(p) & !(p %in% drop)]
  p
}
# Same as split_parts(), but de-duplicated WITHIN each cell, so a study that
# lists the same equation more than once (or repeats it across its own
# ";"-aligned observations) still counts as a single mention.
split_parts_unique <- function(x, drop = character(0)) {
  unlist(lapply(x, function(cell) {
    q <- str_trim(str_split(coalesce(as.character(cell), ""), ";")[[1]])
    q <- q[nzchar(q) & !(q %in% drop)]
    unique(q)
  }))
}

src_col <- if ("previous_land_use_classes" %in% names(dados))
  "previous_land_use_classes" else "previous_land_use_std"
eq_col  <- if ("allometric_equation_reference_std" %in% names(dados))
  "allometric_equation_reference_std" else "allometric equation reference"
eq_ok   <- !is_blank(dados[[eq_col]]) &
  !dados[[eq_col]] %in% c("Not reported", "Destructive method")

eq_origin_col <- "equations developed from restored, conserved or secondary forests areas"
clean_origin <- function(x) {
  s <- str_to_lower(str_trim(coalesce(x, "")))
  case_when(
    s %in% c("", "na")             ~ "Not informed",
    str_detect(s, "more than one") ~ "Multiple origins",
    str_detect(s, "restored")      ~ "Restoration plantings",
    str_detect(s, "secondary")     ~ "Naturally regenerating forests",
    str_detect(s, "conserved")     ~ "Old Growth Forests",
    TRUE                            ~ "Other"
  )
}
