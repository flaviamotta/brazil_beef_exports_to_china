library(fixest)
library(dplyr)
library(stargazer)
library(car)
library(broom)
library(readxl)
library(tidyr)
library(purrr)
library(stringr)
library(knitr)


# Working directory ------------------------------------------------------------
setwd("~/Code/brazil_beef_exports_to_china")
GTA_DIR <- "Data/gta_transactions"
DATA_DIR <- "Data/"
output_DIR <- "Data/output/"
RESULTS_DIR <- "Results/mun_results/"
RESULTS_ROBU <- "Results/mun_robustness/"


load(file.path(output_DIR, "municipal_main.Rdata"))
load(file.path(output_DIR, "all_centroids.Rdata"))

# Add centroids
municipal_main <- municipal_main %>%
  left_join(
    all_centroids %>% select(CD_MUN, lon, lat),
    by = c("MunicipalCode" = "CD_MUN")
  )

#checking
cat("NAs em lat:", sum(is.na(municipal_main$lat)), "\n")
cat("NAs em lon:", sum(is.na(municipal_main$lon)), "\n")

# Restricted sample (excluding municipalities that never consistently 
# supplied male cattle for slaughter: 3 urban/peri-urban municipalities 
# in GO and 11 municipalities in PA with negligible beef cattle activity)
municipal_supplier <- municipal_main %>%
  filter(always_sells_male == 1)


# SETUP ------------------------------------------------------------------------

# 1 - Variable lists -----------------------------------------------------------

# Supply outcomes - cumulative
# supply_vars_cumulative <- c("pct_u24", "pct_u36",
#                             "head_u24_male", "head_u36_male",
#                             "stocking_rate")

supply_vars_cumulative <- c("head_tot", "head_male", "head_13_24_male", 
                            "head_25_36_male",
                            "head_36plus_male")

# Supply outcomes - mutually exclusive bins
# supply_vars_bins <- c("pct_0_12", "pct_13_24", 
#                       "pct_25_36", "pct_36plus")
supply_vars_bins <- c("pct_13_24", "pct_25_36", "pct_36plus")

# Land use outcomes
# land_vars <- c("pct_pasture", "pct_crop", 
#                "deforest_forest_pct", "deforest_native_pct", "to_crop_pct")
land_vars <- c("pct_pasture", "pct_crop", 
               "to_crop_pct", "deforest_forest_pct", "deforest_native_pct")

# Pasture degradation
land_vars_degradation <- c("stocking_rate","pct_degraded", "pct_severe")

# Mechanism outcomes - fixed definition
# mechanism_vars_fixed <- c("head_u24_male_hv_fixed", "head_u36_male_hv_fixed",
#                           "pct_u24_hv_fixed", "pct_u36_hv_fixed")


mechanism_vars_fixed <- c("pct_13_24_hv_fixed", "pct_25_36_hv_fixed", 
                          "pct_36plus_hv_fixed",
                          "head_13_24_male_hv_fixed", 
                          "head_25_36_male_hv_fixed",
                          "head_36plus_male_hv_fixed")

# Mechanism outcomes - varying definition
# mechanism_vars_varying <- c("head_u24_male_hv_varying", 
#                             "head_u36_male_hv_varying",
#                             "pct_u24_hv_varying", 
#                             "pct_u36_hv_varying")

mechanism_vars_varying <- c("pct_13_24_hv_varying", "pct_25_36_hv_varying",
                            "pct_36plus_hv_varying",
                            "head_13_24_male_hv_varying", 
                            "head_25_36_male_hv_varying",
                            "head_36plus_male_hv_varying")

# 2 - Clustering specifications ------------------------------------------------
vcov_list <- list(
  #state_year   = ~state^year,
  municipality = ~MunicipalCode
  # twoway       = ~MunicipalCode + state^year
)

vcov_robus <- list(
  #state_year   = ~state^year
  municipality = ~MunicipalCode
  #twoway       = ~MunicipalCode + state^year
)

# vcov by subsample - single-state subsamples use municipality clustering
vcov_by_sample <- list(
  exposed    = ~MunicipalCode,#~state^year,
  no_close   = ~MunicipalCode,#~state^year,
  no_far     = ~MunicipalCode,#~state^year,
  no_extreme = ~MunicipalCode,#~state^year,
  full       = ~MunicipalCode,#~state^year,
  until_2019 = ~MunicipalCode,#~state^year,
  PA_GO      = ~MunicipalCode,#~state^year,
  PA         = ~MunicipalCode,
  GO         = ~MunicipalCode,
  MT         = ~MunicipalCode
)

# 4 - IV pairs -----------------------------------------------------------------
endog_instrument_pairs <- list(
  #"china_exposure_bin ~ IV_lag"      = "lag",
  "china_exposure_bin ~ IV_baseline" = "baseline"
)

# 5 - Variable labels for fixest -----------------------------------------------
fixest::setFixest_dict(c(
  # treatment variables
  china_exposure_bin = "Current shares x current approval",
  IV_lag             = "IV (lagged shares)",
  IV_baseline        = "Baseline shares x current approval",
  china_exposure_est = "Current shares x current approval x avg. volume",
  china_binary       = "Any exposure (0/1)",
  # supply outcomes
  pct_u24            = "Pct. under 24 months",
  pct_u36            = "Pct. under 36 months",
  pct_0_12           = "Pct. 0-12 months",
  pct_13_24          = "Pct. 13-24 months",
  pct_25_36          = "Pct. 25-36 months",
  pct_36plus         = "Pct. 36+ months",
  head_u24_male      = "Head under 24 months",
  head_u36_male      = "Head under 36 months",
  head_13_24_male    = "Head 13-24 months",
  head_24_36_male    = "Head 25-36 months",
  head_36plus_male   = "Head 36+ months",
  stocking_rate      = "Stocking Rate (head/ha)",
  # land use outcomes
  pct_pasture        = "Pct. pasture",
  pct_crop           = "Pct. crop",
  to_crop_pct        = "Pct. to crop",
  deforest_forest_pct = "Deforestation (forest)",
  deforest_native_pct = "Deforestation (native veg.)",
  pct_severe         = "Pct. severe degradation",
  pct_degraded       = "Pct. degraded pasture",
  # mechanism outcomes
  # fixed definition
  head_u24_male_hv_fixed   = "Head U24 (high-vol. fixed)",
  head_u36_male_hv_fixed   = "Head U36 (high-vol. fixed)",
  head_13_24_male_hv_fixed = "Head 13-24 (high-vol. fixed)",
  head_25_36_male_hv_fixed = "Head 25-36 (high-vol. fixed)",
  head_36plus_male_hv_fixed = "Head 36+ (high-vol. fixed)",
  pct_u24_hv_fixed         = "Pct. U24 (high-vol. fixed)",
  pct_u36_hv_fixed         = "Pct. U36 (high-vol. fixed)",
  pct_13_24_hv_fixed       = "Pct. 13-24 (high-vol. fixed)",
  pct_25_36_hv_fixed       = "Pct. 25-36 (high-vol. fixed)",
  pct_36plus_hv_fixed      = "Pct. 36+ (high-vol. fixed)",
  # varying definition
  head_u24_male_hv_varying = "Head U24 (high-vol. varying)",
  head_u36_male_hv_varying = "Head U36 (high-vol. varying)",
  head_13_24_male_hv_varying = "Head 13-24 (high-vol. varying)",
  head_25_36_male_hv_varying = "Head 25-36 (high-vol. varying)",
  head_36plus_male_hv_varying = "Head 36+ (high-vol. varying)",
  pct_u24_hv_varying          = "Pct. U24 (high-vol. varying)",
  pct_u36_hv_varying          = "Pct. U36 (high-vol. varying)",
  pct_13_24_hv_varying       = "Pct. 13-24 (high-vol. varying)",
  pct_25_36_hv_varying       = "Pct. 25-36 (high-vol. varying)",
  pct_36plus_hv_varying      = "Pct. 36+ (high-vol. varying)",
  # Lags
  "fit_l(china_exposure_bin, 0)" = "Share x approval (t)",
  "fit_l(china_exposure_bin, 1)" = "Share x approval (t-1)",
  "fit_l(china_exposure_bin, 2)" = "Share x approval (t-2)"
))


# HELPER FUNCTIONS -------------------------------------------------------------

# TWFE only --------------------------------------------------------------------
twfe_only <- function(data, dependent_var, vcov) {
  formula <- as.formula(paste(dependent_var, 
                        "~ china_exposure_bin | MunicipalCode + state^year"))
  feols(formula, data = data, vcov = vcov)
}

# IV model ---------------------------------------------------------------------
iv_model <- function(data, dependent_var, endog_instrument_pair, vcov) {
  formula <- as.formula(paste0(dependent_var, 
                               " ~ 1 | MunicipalCode + state^year | ",
                               endog_instrument_pair))
  feols(formula, data = data, vcov = vcov)
}

# Reduced form function --------------------------------------------------------
reduced_form <- function(data, dependent_var, vcov) {
  formula <- as.formula(paste(dependent_var, 
                              "~ IV_baseline | MunicipalCode + state^year"))
  feols(formula, data = data, vcov = vcov)
}


# Table formatting functions ---------------------------------------------------
remove_model_numbers <- function(x) {
  x <- gsub("^\\s*& \\(1\\) & \\(2\\).*\n", "", x, perl = TRUE)
  return(x)
}

change_column_widths <- function(x, n_cols) {
  old <- paste0("{l", paste(rep("c", n_cols), collapse = ""), "}")
  new <- paste0("{m{3cm}", paste(rep(" m{1.8cm}", n_cols), collapse = ""), "}")
  gsub(old, new, x, fixed = TRUE)
}

both <- function(x, n_cols) {
  x <- remove_model_numbers(x)
  x <- change_column_widths(x, n_cols)
  return(x)
}

change_column_widths_wide <- function(x, n_cols) {
  old <- paste0("{l", paste(rep("c", n_cols), collapse = ""), "}")
  new <- paste0("{m{7cm}", paste(rep(" m{2.2cm}", n_cols), collapse = ""), "}")
  gsub(old, new, x, fixed = TRUE)
}

both_wide <- function(x, n_cols) {
  x <- remove_model_numbers(x)
  x <- change_column_widths_wide(x, n_cols)
  return(x)
}

change_column_fs <- function(x, n_cols) {
  old <- paste0("{l", paste(rep("c", n_cols), collapse = ""), "}")
  new <- paste0("{m{8cm}", paste(rep(" m{6cm}", n_cols), collapse = ""), "}")
  gsub(old, new, x, fixed = TRUE)
}

both_fs <- function(x, n_cols) {
  x <- remove_model_numbers(x)
  x <- change_column_fs(x, n_cols)
  return(x)
}

add_fstat <- function(x, fstat) {
  fstat_line <- paste0("   F-statistic & ", fstat, "\\\\\\\\\n")
  x <- gsub("\\\\bottomrule", paste0(fstat_line, "\\\\bottomrule"), x)
  return(x)
}

# MAIN REGRESSIONS -------------------------------------------------------------

# organize variable groups and their names
var_groups <- list(
  supply_cumulative  = supply_vars_cumulative,
  supply_bins        = supply_vars_bins,
  land               = land_vars,
  land_degradation   = land_vars_degradation,
  mechanisms_fixed   = mechanism_vars_fixed,
  mechanisms_varying = mechanism_vars_varying
)

# 1 - LOOP: TWFE ONLY ----------------------------------------------------------

for (group_name in names(var_groups)) {
  vars <- var_groups[[group_name]]
  
  for (vcov_name in names(vcov_list)) {
    vcov <- vcov_list[[vcov_name]]
    
    # run models
    models <- lapply(vars, function(v) {
      twfe_only(municipal_supplier, v, vcov)
    })
    names(models) <- vars
    
    # save table
    filename <- paste0(RESULTS_DIR, "twfe_", group_name, "_", vcov_name, ".tex")
    n_cols <- length(vars)
    
    fixest::etable(models,
                   depvar = FALSE, drop.section = "fixef",
                   tex = TRUE, digits = 3, fitstat = c("ar2"),
                   file = filename,
                   replace = TRUE,
                   postprocess.tex = function(x) {
                     if (group_name %in% c("supply_bins", "land_degradation")) {
                       both_wide(x, n_cols)
                     } else {
                       both(x, n_cols)
                     }
                   },
                   style.tex = fixest::style.tex("aer", line.top = "",
                                                 fixef.title = "\\midrule",
                    var.title = "$\\textit{Panel A: Ordinary least squares}$"))
                                      #var.title = "$\\textbf{Fixed eﬀects}$"))
  }
}

cat("TWFE models done!\n")

# note: 32singleton municipalities are automatically removed by fixest
# because they appear in only one state-year cell (no within-variation):

# 2 - LOOP: IV MODELS ----------------------------------------------------------

for (group_name in names(var_groups)) {
  vars <- var_groups[[group_name]]
  
  for (iv_name in names(endog_instrument_pairs)) {
    iv_label <- endog_instrument_pairs[[iv_name]]
    
    for (vcov_name in names(vcov_list)) {
      vcov <- vcov_list[[vcov_name]]
      
      # run models
      models <- lapply(vars, function(v) {
        iv_model(municipal_supplier, v, iv_name, vcov)
      })
      names(models) <- vars
      
      # save table
      filename <- paste0(RESULTS_DIR, "iv_", iv_label, "_", 
                         group_name, "_", vcov_name, ".tex")
      n_cols <- length(vars)
      # iv_title <- if (iv_label == "lag") "IV: lagged shares" else "IV: baseline shares"
      # iv_fits <- if (iv_label == "lag") c("ar2") else c("my","n", "ar2")
      iv_fits <- c("my","n", "ar2")
      fixest::etable(models,
                     depvar = FALSE, drop.section = "fixef",
                     tex = TRUE, digits = 3, fitstat = iv_fits,
                     file = filename,
                     replace = TRUE,
                     postprocess.tex = function(x) {
                       if (group_name %in% c("supply_bins", "land_degradation")) {
                         both_wide(x, n_cols)
                       } else {
                         both(x, n_cols)
                       }
                     },
                     style.tex = fixest::style.tex("aer", line.top = "",
                                                   fixef.title = "\\midrule",
                    var.title = "$\\textit{Panel C: Two-stage least squares}$"))
                            #var.title = paste0("$\\textbf{", iv_title, "}$")))
    }
  }
}

cat("IV models done!\n")


# SE COMPARISON TABLE ----------------------------------------------------------

# clusters state x year
municipal_supplier %>%
  distinct(state, year) %>%
  nrow()
# 26 clusters

# clusters municipio
municipal_supplier %>%
  distinct(MunicipalCode) %>%
  nrow()
# 510 clusters


# IV baseline only, all three clustering specifications
# One row per outcome: coef | SE(state x year) | SE(municipality) | SE(two-way)

all_vars <- c(supply_vars_cumulative, supply_vars_bins, land_vars,
              land_vars_degradation, mechanism_vars_fixed,
              mechanism_vars_varying)

add_stars <- function(se, pval) {
  stars <- case_when(
    pval < 0.01 ~ "***",
    pval < 0.05 ~ "**",
    pval < 0.10 ~ "*",
    TRUE        ~ ""
  )
  paste0("(", format(round(se, 4), nsmall = 4), ")", stars)
}

se_table <- lapply(all_vars, function(v) {
  m_mun <- iv_model(municipal_supplier, v, 
                    "china_exposure_bin ~ IV_baseline", ~MunicipalCode)
  m_sy  <- iv_model(municipal_supplier, v, 
                    "china_exposure_bin ~ IV_baseline", ~state^year)
  m_tw  <- iv_model(municipal_supplier, v, 
                    "china_exposure_bin ~ IV_baseline", ~MunicipalCode + 
                      state^year)
  m_con <- iv_model(municipal_supplier, v,
                    "china_exposure_bin ~ IV_baseline",
                    conley(cutoff = 500, distance = "spherical"))
  
  data.frame(
    outcome    = v,
    coef       = round(coef(m_sy)[1], 4),
    se_mun     = add_stars(se(m_mun)[1], pvalue(m_mun)[1]),
    se_sy      = add_stars(se(m_sy)[1],  pvalue(m_sy)[1]),
    se_tw      = add_stars(se(m_tw)[1],  pvalue(m_tw)[1]),
    se_con  = add_stars(se(m_con)[1], pvalue(m_con)[1])
  )
}) %>% bind_rows()

print(se_table)
# 3 - FIRST STAGE --------------------------------------------------------------

# for (vcov_name in names(vcov_list)) {
#   vcov <- vcov_list[[vcov_name]]
#   
#   fs_lag <- feols(china_exposure_bin ~ IV_lag | MunicipalCode + state^year,
#                   data = municipal_supplier, vcov = vcov)
#   
#   fs_baseline <- feols(china_exposure_bin 
#                        ~ IV_baseline | MunicipalCode + state^year,
#                        data = municipal_supplier, vcov = vcov)
#   
#   # extract F-statistics
#   f_lag      <- linearHypothesis(fs_lag,      "IV_lag = 0",      test = "F")
#   f_baseline <- linearHypothesis(fs_baseline, "IV_baseline = 0", test = "F")
#   
#   f_lag_val      <- round(f_lag$F[2],      2)
#   f_baseline_val <- round(f_baseline$F[2], 2)
#   
#   filename <- paste0(RESULTS_DIR, "first_stage_", vcov_name, ".tex")
#   
#   fixest::etable(fs_lag, fs_baseline,
#                  depvar = FALSE, drop.section = "fixef",
#                  tex = TRUE, digits = 3, fitstat = c("ar2"),
#                  extralines = 
#                    list("F-statistic" = c(f_lag_val, f_baseline_val)),
#                  file = filename,
#                  replace = TRUE,
#                  postprocess.tex = function(x) both(x, 2),
#                  style.tex = fixest::style.tex("aer", line.top = "",
#                                                fixef.title = "\\midrule"))
# }

for (vcov_name in names(vcov_list)) {
  vcov <- vcov_list[[vcov_name]]
  
  fs_baseline <- feols(china_exposure_bin 
                       ~ IV_baseline | MunicipalCode + state^year,
                       data = municipal_supplier, vcov = vcov)
  
  f_baseline <- linearHypothesis(fs_baseline, "IV_baseline = 0", test = "F")
  f_baseline_val <- round(f_baseline$F[2], 2)
  
  filename <- paste0(RESULTS_DIR, "first_stage_", vcov_name, ".tex")
  
  fixest::etable(fs_baseline,
                 depvar = FALSE, drop.section = "fixef",
                 tex = TRUE, digits = 3, fitstat = c("ar2"),
                 file = filename,
                 replace = TRUE,
                 postprocess.tex = function(x) {
                   x <- both_fs(x, 1)
                   x <- add_fstat(x, f_baseline_val)
                   x <- gsub("& \\(1\\)\\\\\\\\", "", x)
                   x <- sub("\\\\midrule", "", x)
                   return(x)
                 },
                 style.tex = fixest::style.tex("aer", line.top = "",
                                               fixef.title = "\\midrule"))
}

cat("First stage models done!\n")


# 4 - LOOP: REDUCED FORM -------------------------------------------------------
for (group_name in names(var_groups)) {
  vars <- var_groups[[group_name]]
  
  for (vcov_name in names(vcov_list)) {
    vcov <- vcov_list[[vcov_name]]
    
    # run models
    models <- lapply(vars, function(v) {
      reduced_form(municipal_supplier, v, vcov)
    })
    names(models) <- vars
    
    # save table
    filename <- paste0(RESULTS_DIR, "rf_", group_name, "_", vcov_name, ".tex")
    n_cols <- length(vars)
    
    fixest::etable(models,
                   depvar = FALSE, drop.section = "fixef",
                   tex = TRUE, digits = 3, fitstat = c("ar2"),
                   file = filename,
                   replace = TRUE,
                   postprocess.tex = function(x) {
                     if (group_name %in% c("supply_bins", "land_degradation")) {
                       both_wide(x, n_cols)
                     } else {
                       both(x, n_cols)
                     }
                   },
                   style.tex = fixest::style.tex("aer", line.top = "",
                                                 fixef.title = "\\midrule",
                  var.title = "$\\textit{Panel B: Ordinary least squares}$"))
                                      #var.title = "$\\textbf{Reduced form}$"))
  }
}

cat("Reduced form models done!\n")

# ROBUSTNESS: ------------------------------------------------------------------

# 1 - LEADS --------------------------------------------------------------------
# Tests sensitivity to different time windows
# Spec 1: one lag only (no current treatment)
# Spec 2: current + one lag
# Spec 3: current + one lag + two lags

# set panel structure for lead robustness
municipal_supplier_lead <- panel(municipal_supplier,
                                 panel.id = ~MunicipalCode + year)

lag_specs <- list(
  "lag1_only" = "l(china_exposure_bin, 1) ~ l(IV_baseline, 1)"
  ,"lag1" = "l(china_exposure_bin, 0:1) ~ l(IV_baseline, 0:1)"
  #"lag2" = "l(china_exposure_bin, 0:2) ~ l(IV_baseline, 0:2)"
)

lag_titles <- list(
  "lag1_only" = "IV: baseline shares -- one lag only"
  ,"lag1" = "IV: baseline shares -- current + one lag"
  #"lag2" = "IV: baseline shares -- current + two lags"
)

lead_groups <- list(
  supply_cumulative = supply_vars_cumulative,
  supply_bins       = supply_vars_bins,
  land              = land_vars
)

for (group_name in names(lead_groups)) {
  vars <- lead_groups[[group_name]]
  
  for (lag_name in names(lag_specs)) {
    iv_pair  <- lag_specs[[lag_name]]
    iv_title <- lag_titles[[lag_name]]
    
    for (vcov_name in names(vcov_robus)) {
      vcov <- vcov_robus[[vcov_name]]
      
      models <- lapply(vars, function(v) {
        formula <- as.formula(paste0(
          v, " ~ 1 | MunicipalCode + state^year | ", iv_pair
        ))
        feols(formula, data = municipal_supplier_lead, vcov = vcov)
      })
      names(models) <- vars
      
      filename <- paste0(RESULTS_ROBU, "iv_baseline_distlag_",
                         lag_name, "_", group_name, "_", vcov_name, ".tex")
      n_cols <- length(vars)
      
      fixest::etable(models,
               depvar = FALSE, drop.section = "fixef",
               tex = TRUE, digits = 3, fitstat = c("n"), #c("my", "n", "ar2"),
               file = filename,
               replace = TRUE,
               postprocess.tex = function(x) {
                 if (group_name %in% c("supply_bins", "land_degradation")) {
                   both_wide(x, n_cols)
                 } else {
                   both(x, n_cols)
                 }
               },
               style.tex = fixest::style.tex(
               "aer", line.top = "",
                fixef.title = "\\midrule",
               var.title = "$\\textit{Panel C: Lagged exposure}$"))
              #var.title = paste0("$\\textbf{", iv_title, "}$")))
    }
  }
}

cat("Distributed lag models done!\n")

# 2 - SUBSAMPLES ---------------------------------------------------------------

# Municipalities with any positive China exposure
municipal_exposed <- municipal_supplier %>%
  filter(any_china_exposure == 1)

# Excluding municipalities very close to approved plants (<50km)
municipal_no_close <- municipal_supplier %>%
  filter(very_close_approved == 0)

# Excluding municipalities very far from approved plants (>300km)
municipal_no_far <- municipal_supplier %>%
  filter(very_far_approved == 0)

# Excluding municipalities with extreme baseline exposure (top 5% IV_baseline)
municipal_no_extreme <- municipal_supplier %>%
  filter(extreme_baseline_exposure == 0)

# Including municipalities that do not sell males every year (14 municipalities)
municipal_full <- municipal_main

# Panel until 2019
municipal_2019 <- municipal_supplier %>%
  filter(year < 2020)

# Excluding Mato Grosso (PA and GO only)
municipal_PA_GO <- municipal_supplier %>%
  filter(state %in% c("PA", "GO"))

# Only PA
municipal_PA <- municipal_supplier %>%
  filter(state %in% c("PA"))

# Only GO
municipal_GO <- municipal_supplier %>%
  filter(state %in% c("GO"))

# Only MT
municipal_MT <- municipal_supplier %>%
  filter(state %in% c("MT"))

# check
cat("Sample:", nrow(municipal_supplier), "\n")
cat("Positive exposure:", nrow(municipal_exposed), "\n")
cat("No very close:", nrow(municipal_no_close), "\n")
cat("No very far:", nrow(municipal_no_far), "\n")
cat("No extreme exposure:", nrow(municipal_no_extreme), "\n")
cat("Full panel:", nrow(municipal_full), "\n")
cat("Until 2019:", nrow(municipal_2019), "\n")
cat("PA and GO only:", nrow(municipal_PA_GO), "\n")
cat("PA only:", nrow(municipal_PA), "\n")
cat("GO only:", nrow(municipal_GO), "\n")
cat("MT only:", nrow(municipal_MT), "\n")

# define subsamples
subsamples <- list(
  exposed     = municipal_exposed,
  no_close    = municipal_no_close,
  no_far      = municipal_no_far,
  no_extreme  = municipal_no_extreme,
  full        = municipal_full,
  until_2019  = municipal_2019,
  PA_GO       = municipal_PA_GO,
  PA          = municipal_PA,
  GO          = municipal_GO,
  MT          = municipal_MT
)

# loop over subsamples, variable groups and clustering - baseline IV only
for (sample_name in names(subsamples)) {
  d <- subsamples[[sample_name]]
  vcov <- vcov_by_sample[[sample_name]]
  
  # first stage
  fs <- feols(china_exposure_bin ~ IV_baseline | MunicipalCode + state^year,
              data = d, vcov = vcov)
  
  f_stat     <- linearHypothesis(fs, "IV_baseline = 0", test = "F")
  f_stat_val <- round(f_stat$F[2], 2)
  
  filename_fs <- paste0(RESULTS_ROBU, "first_stage_baseline_",
                        sample_name, "_municipality.tex")
  
  fixest::etable(fs,
                 depvar = FALSE, drop.section = "fixef",
                 tex = TRUE, digits = 3, fitstat = c("n"),
                 file = filename_fs,
                 replace = TRUE,
                 postprocess.tex = function(x) {
                   x <- both_fs(x, 1)
                   x <- add_fstat(x, f_stat_val)
                   x <- gsub("& \\(1\\)\\\\\\\\", "", x)
                   x <- sub("\\\\midrule", "", x)
                   return(x)
                 },
                 style.tex = fixest::style.tex("aer", line.top = "",
                                               fixef.title = "\\midrule"))
  
  cat("First stage", sample_name, "- F stat:", f_stat_val, "\n")
  
  for (group_name in names(var_groups)) {
    vars <- var_groups[[group_name]]
    vcov_out <- vcov_by_sample[[sample_name]]
    
    models <- lapply(vars, function(v) {
      iv_model(d, v, "china_exposure_bin ~ IV_baseline", vcov_out)
    })
    names(models) <- vars
    
    filename <- paste0(RESULTS_ROBU, "iv_baseline_",
                       group_name, "_", sample_name, "_municipality.tex")
    n_cols <- length(vars)
    
    fixest::etable(models,
                   depvar = FALSE, drop.section = "fixef",
                   tex = TRUE, digits = 3, fitstat = c("n"),
                   file = filename,
                   replace = TRUE,
                   postprocess.tex = function(x) {
                     if (group_name %in% c("supply_bins", "land_degradation")) {
                       both_wide(x, n_cols)
                     } else {
                       both(x, n_cols)
                     }
                   },
                   style.tex = fixest::style.tex("aer", line.top = "",
                                                 fixef.title = "\\midrule",
                             var.title = ""))
                            #var.title = "$\\textbf{IV: baseline shares}$"))
  }
  cat("Subsample", sample_name, "done!\n")
}

cat("All robustness models done!\n")

# 3 - ALTERNATIVE TREATMENTS ---------------------------------------------------

# alternative treatment variables
alternative_treat <- c("china_exposure_est", "china_binary")

# outcomes for alternative treatment robustness
var_groups_alt <- list(
  supply_cumulative  = supply_vars_cumulative,
  supply_bins        = supply_vars_bins,
  land               = land_vars
)

# IV pairs for alternative treatments
alt_instrument_pairs <- list(
  "china_exposure_est ~ IV_baseline" = "est_baseline",
  "china_binary ~ IV_baseline"       = "binary_baseline"
)


# loop over alternative treatments AND variable groups
for (iv_name in names(alt_instrument_pairs)) {
  iv_label <- alt_instrument_pairs[[iv_name]]
  
  # define panel title based on treatment definition
  alt_title <- if (iv_label == "est_baseline") {
    "$\\textit{Panel A: Volume-weighted exposure}$"
  } else {
    "$\\textit{Panel B: Binary exposure}$"
  }
  
  for (group_name in names(var_groups_alt)) {
    vars  <- var_groups_alt[[group_name]]
    
    for (vcov_name in names(vcov_robus)) {
      vcov <- vcov_robus[[vcov_name]]
      
      # run IV models
      models <- lapply(vars, function(v) {
        iv_model(municipal_supplier, v, iv_name, vcov)
      })
      names(models) <- vars
      
      # save table
      filename <- paste0(RESULTS_ROBU, "iv_", iv_label, "_",
                         group_name, "_", vcov_name, ".tex")
      n_cols <- length(vars)
      
      fixest::etable(models,
                     depvar = FALSE, drop.section = "fixef",
                     tex = TRUE, digits = 3, fitstat = c("n"),
                     file = filename,
                     replace = TRUE,
                     postprocess.tex = function(x) {
                       if (group_name %in% c("supply_bins", 
                                             "land_degradation")) {
                         both_wide(x, n_cols)
                       } else {
                         both(x, n_cols)
                       }
                     },
                     style.tex = fixest::style.tex("aer", line.top = "",
                                                   fixef.title = "\\midrule",
                                                   var.title = alt_title))
    }
  }
  
  # first stage - one per treatment definition (same across groups)
  for (vcov_name in names(vcov_robus)) {
    vcov <- vcov_robus[[vcov_name]]
    
    fs <- feols(as.formula(paste(strsplit(iv_name, " ~ ")[[1]][1],
                                 "~ IV_baseline | MunicipalCode + state^year")),
                data = municipal_supplier, vcov = vcov)
    
    f_stat     <- linearHypothesis(fs, "IV_baseline = 0", test = "F")
    f_stat_val <- round(f_stat$F[2], 2)
    
    filename_fs <- paste0(RESULTS_ROBU, "first_stage_", iv_label, "_",
                          vcov_name, ".tex")
    
    fixest::etable(fs,
                   depvar = FALSE, drop.section = "fixef",
                   tex = TRUE, digits = 3, fitstat = c("n"),
                   file = filename_fs,
                   replace = TRUE,
                   postprocess.tex = function(x) {
                     x <- both_fs(x, 1)
                     x <- add_fstat(x, f_stat_val)
                     x <- gsub("& \\(1\\)\\\\\\\\", "", x)
                     x <- sub("\\\\midrule", "", x)
                     return(x)
                   },
                   style.tex = fixest::style.tex("aer", line.top = "",
                                                 fixef.title = "\\midrule"))
  }
  cat("Alternative treatment", iv_label, "done!\n")
}

cat("All alternative treatment models done!\n")

# SUMMARY STATISTICS -----------------------------------------------------------

# 1 - Mean, Sd, Median, Min, Max -----------------------------------------------
load(file.path(output_DIR, "gta.Rdata"))
# identify singletons - municipalities that appear in only one state-year cell
singletons <- municipal_supplier %>%
  group_by(MunicipalCode, state, year) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(MunicipalCode) %>%
  summarise(n_state_year_cells = n_distinct(paste(state, year)), 
            .groups = "drop") %>%
  filter(n_state_year_cells == 1) %>%
  left_join(
    gta %>% distinct(sellerMunCode, sellerMun, sellerState),
    by = c("MunicipalCode" = "sellerMunCode")
  )

print(singletons)
cat("N singletons:", nrow(singletons), "\n")


# # A tibble: 2 × 4
# MunicipalCode n_state_year_cells sellerMun           sellerState
# <dbl>              <int> <chr>               <chr>      
#   1       1504422                  1 Marituba            PA         
#   2       5221858                  1 Valparaiso de Goias GO   

singleton_codes <- c(1504422, 5221858)

municipal_supplier_reg <- municipal_supplier %>%
  filter(!MunicipalCode %in% singleton_codes)

# function to compute summary stats for a vector
sum_stats <- function(x) {
  c(N    = sum(!is.na(x)),
    Mean = mean(x, na.rm = TRUE),
    SD   = sd(x, na.rm = TRUE),
    Min  = min(x, na.rm = TRUE),
    Max  = max(x, na.rm = TRUE))
}

# define variables by panel
panel_A <- c("china_exposure_bin", "IV_baseline")

# panel_B <- c("head_tot", "head_male",
#              "head_u24_male", "head_u36_male",
#              "pct_u24", "pct_u36",
#              "pct_0_12", "pct_13_24", "pct_25_36", "pct_36plus",
#              "stocking_rate")

panel_B <- c("pct_13_24", "pct_25_36", "pct_36plus", "head_13_24_male", 
             "head_25_36_male", "head_36plus_male", "head_tot", "head_male",
             "stocking_rate")

panel_C <- c("pct_pasture", "pct_crop",
             "deforest_forest_pct", "deforest_native_pct", "to_crop_pct",
             "pct_degraded", "pct_severe")

# panel_D <- c("head_tot_hv_fixed", 
#              "head_u24_male_hv_fixed", "head_u36_male_hv_fixed",
#              "pct_u24_hv_fixed", "pct_u36_hv_fixed",
#              "head_tot_hv_varying",
#              "head_u24_male_hv_varying", "head_u36_male_hv_varying",
#              "pct_u24_hv_varying", "pct_u36_hv_varying")

panel_D <- c("pct_13_24_hv_fixed", "pct_25_36_hv_fixed", 
             "pct_36plus_hv_fixed",
             "head_13_24_male_hv_fixed", 
             "head_25_36_male_hv_fixed",
             "head_36plus_male_hv_fixed",
             "head_tot_hv_fixed", "head_male_hv_fixed",
             "pct_13_24_hv_varying", "pct_25_36_hv_varying",
             "pct_36plus_hv_varying",
             "head_13_24_male_hv_varying", 
             "head_25_36_male_hv_varying",
             "head_36plus_male_hv_varying",
             "head_tot_hv_varying", "head_male_hv_varying")

# compute stats for each panel
compute_panel <- function(vars, data) {
  do.call(rbind, lapply(vars, function(v) {
    stats <- sum_stats(data[[v]])
    data.frame(Variable = v,
               N        = stats["N"],
               Mean     = round(stats["Mean"], 4),
               SD       = round(stats["SD"], 4),
               Min      = round(stats["Min"], 4),
               Max      = round(stats["Max"], 4))
  }))
}

stats_A <- compute_panel(panel_A, municipal_supplier_reg)
stats_B <- compute_panel(panel_B, municipal_supplier_reg)
stats_C <- compute_panel(panel_C, municipal_supplier_reg)
stats_D <- compute_panel(panel_D, municipal_supplier_reg)

# check
print(stats_A)
print(stats_B)
print(stats_C)
print(stats_D)

rm(gta)

# 2 - Data Structure by State --------------------------------------------------

load(file.path(output_DIR, "municipal_trans.Rdata"))

# add state of slaughterhouse based on ExporterMunicipalCode
municipal_trans <- municipal_trans %>%
  mutate(exporter_state = case_when(
    substr(as.character(ExporterMunicipalCode), 1, 2) == "15" ~ "PA",
    substr(as.character(ExporterMunicipalCode), 1, 2) == "51" ~ "MT",
    substr(as.character(ExporterMunicipalCode), 1, 2) == "52" ~ "GO",
    TRUE ~ "Other"
  ))

# check
municipal_trans %>%
  filter(ever_approved == 1) %>%
  distinct(exporter_state, CompanyName, SIF) %>%
  arrange(exporter_state) %>%
  print(n = 50)

# slaughterhouses and approved slaughterhouses by exporter state
slaughter_by_state <- municipal_trans %>%
  filter(exporter_state %in% c("GO", "MT", "PA")) %>%
  group_by(exporter_state) %>%
  summarise(
    n_slaughterhouses = n_distinct(SIF),
    n_ever_approved   = n_distinct(SIF[ever_approved == 1]),
    .groups = "drop"
  )

# approval years by exporter state
approval_years_by_state <- municipal_trans %>%
  filter(approved == 1,
         exporter_state %in% c("GO", "MT", "PA")) %>%
  group_by(exporter_state, CompanyCnpjId) %>%
  summarise(first_approval_year = min(year), .groups = "drop") %>%
  group_by(exporter_state) %>%
  summarise(
    approval_years = paste(sort(unique(first_approval_year)), collapse = ", "),
    .groups = "drop"
  )

# municipalities and observations from municipal_supplier_reg
mun_obs_by_state <- municipal_supplier_reg %>%
  group_by(state) %>%
  summarise(
    n_municipalities = n_distinct(MunicipalCode),
    n_observations   = n(),
    year_min         = min(year),
    year_max         = max(year),
    .groups = "drop"
  ) %>%
  mutate(period = paste0(year_min, "--", year_max)) %>%
  select(-year_min, -year_max)

# merge all
data_structure_table <- slaughter_by_state %>%
  left_join(approval_years_by_state, by = "exporter_state") %>%
  left_join(mun_obs_by_state, by = c("exporter_state" = "state")) %>%
  rename(state = exporter_state) %>%
  select(state, n_municipalities, n_slaughterhouses,
         n_ever_approved, approval_years,
         n_observations, period)

print(data_structure_table)

rm(slaughter_by_state, singletons, approval_years_by_state, 
   data_structure_table)
