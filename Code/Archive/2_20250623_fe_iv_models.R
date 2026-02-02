setwd("C:/Users/marins/Box/brazil_beef_exports_to_china")
# setwd("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china")

library(fixest)
library(dplyr)

load("Data/municipal_main.Rdata")

#add pasture degradation

# #Include pasture degradation
# municipal_pasture <- bind_rows(
#   lapply(2013:2023, function(i) {
#     name_file <- paste0("Data/municipal_datasets/ufmg_lapig/brasil_pasture_vigor_col9_s100_year=", i, ".csv")
#     df <- read.csv(file = name_file, sep = ",")
#     df$year <- i
#     return(df)
#   })
# )
# 
# municipal_pasture <- municipal_pasture %>% 
#   rename(MunicipalCode = geocod_mun)
# 
# municipal_pasture$area_intermediate <- ifelse(municipal_pasture$classe == "Intermediário", municipal_pasture$area_past_ha , 0)
# municipal_pasture$area_severe <- ifelse(municipal_pasture$classe == "Severa", municipal_pasture$area_past_ha, 0)
# 
# municipal_pasture <- municipal_pasture %>% 
#   group_by(MunicipalCode, year) %>% 
#   summarise(
#     area_intermediate = sum(area_intermediate),
#     area_severe = sum(area_severe),
#     .groups = "drop"
#   )
# 
# municipal_main <- municipal_main %>% 
#   left_join(municipal_pasture, by = c("MunicipalCode", "year"))
# 
# municipal_baseline_pasture <- subset(municipal_main, year == 2013)
# municipal_baseline_pasture <- municipal_baseline_pasture %>% 
#   select("MunicipalCode", "pasture") %>% 
#   rename(pasture_2015 = pasture)
# municipal_main <- municipal_main %>% 
#   left_join(municipal_baseline_pasture, by = "MunicipalCode")
# 
# municipal_main$percent_severe <- municipal_main$area_severe / municipal_main$pasture_2015
# municipal_main$percent_degraded <- (municipal_main$area_intermediate + municipal_main$area_severe) / municipal_main$pasture_2015
# municipal_main$percent_severe <- ifelse(municipal_main$pasture_2015 < 400, NA, municipal_main$percent_severe)
# municipal_main$percent_degraded <- ifelse(municipal_main$pasture_2015 < 400, NA, municipal_main$percent_degraded)

fixest::setFixest_dict(c(china_exposure_bin = "Share x approval (0/1)",
                         china_bin = "Any exposure (0/1)",
                         china_exposure_est = "Share x approval (0/1) x Avg. volume"))

remove_model_numbers <- function(x) {
  # Remove lines starting specifically with & (1) & (2)
  x <- gsub("^\\s*& \\(1\\) & \\(2\\).*\n", "", x, perl = TRUE)
  return(x)
}

change_column_widths_4<- function(x) {
  #adjust the column widths of the table
  x <- gsub("{lcccc}", "{m{4cm} m{1.6cm} m{1.6cm} m{1.6cm} m{1.6cm}}", x, perl=TRUE)
  return(x)
}

#function to remove model numbers and adjust column width
both_4<-function(x){
  x <- gsub("^\\s*& \\(1\\) & \\(2\\).*\n", "", x, perl = TRUE)
  x <- gsub("{lcccc}", "{m{4cm} m{1.6cm} m{1.6cm} m{1.6cm} m{1.6cm} }", x, perl=TRUE)
  return(x)
}

change_column_widths_5<- function(x) {
  #adjust the column widths of the table
  x <- gsub("{lccccc}", "{m{4cm} m{1.6cm} m{1.6cm} m{1.6cm} m{1.6cm} m{1.6cm} }", x, perl=TRUE)
  return(x)
}

#function to remove model numbers and adjust column width
both_5<-function(x){
  x <- gsub("^\\s*& \\(1\\) & \\(2\\).*\n", "", x, perl = TRUE)
  x <- gsub("{lccccc}", "{m{4cm} m{1.6cm} m{1.6cm} m{1.6cm} m{1.6cm} m{1.6cm} }", x, perl=TRUE)
  return(x)
}

#regressions 

municipal_supplier <- subset(municipal_main,  year > 2012 & year < 2023 & municipal_main$head_male > 0 )
municipal_supplier <- subset(municipal_supplier, (state == 11 & year < 2018) | state == 15 | (state == 51 & year < 2019) | state == 52)



# Define the function
twfe_only <- function(data, dependent_var, independent_vars) {
  # Construct the formula dynamically
  formula <- as.formula(paste(dependent_var, "~", paste(independent_vars, collapse = " + "), "| MunicipalCode + state^year"))
  
  # Run the feols regression
  model <- feols(formula, data = data)
  return(model)  # Explicitly return the model object
}

municipal_supplier$log_sellers_high <- asinh(municipal_supplier$n_sellers_high)
# Lists of dependent and independent variables
dependent_var_list <- c("pct_pasture",  "pct_crop", "to_crop_pct", "deforest_tot_pct", "deforest_past_pct",  "percent_severe", "percent_degraded", "pct_u24", "pct_u36", "head_u24_male", "head_u36_male", "head_u24_male_hv", "head_u36_male_hv", "pct_u24_male_hv", "pct_u36_male_hv", "n_sellers_high", "log_sellers_high", "pct_hv")
independent_var_list <- c("china_exposure_bin", "china_exposure_est", "china_binary")


#summary stats 
# Load stargazer
library(stargazer)

summary_stats <- municipal_supplier[, dependent_var_list]
# Export summary statistics to LaTeX
stargazer(summary_stats, type = "latex", summary = TRUE, out = "Results/summary_outcomes.tex")

summary_stats <- municipal_supplier[, independent_var_list]
stargazer(summary_stats, type = "latex", summary = TRUE, out = "summary_treatment.tex")

df_2022 <- subset(municipal_supplier, year == 2022)
summary(df_2022$china_exposure_bin)

summary_2015 <- municipal_supplier %>% 
  filter(year == 2015) %>%
  group_by(state) %>% 
  summarise(
    head_u24_male = sum(head_u24_male),
    pct_u24 = mean(pct_u24),
    pasture = sum(pasture)
  )

summary_2022 <- municipal_supplier %>% 
  filter(year == 2022) %>%
  group_by(state) %>% 
  summarise(
    head_u24_male = sum(head_u24_male),
    pct_u24 = mean(pct_u24),
    pasture = sum(pasture)
  )



# Create an empty list to store models
model_list <- list()

# Loop over variables and store results
for (x in dependent_var_list) {
  for (y in independent_var_list) {
    model <- twfe_only(municipal_supplier, x, y)  # Capture the returned model object
    model_list[[paste0(x, "_", y)]] <- model  # Save the model into a list with a unique name
    print(model)
  }
}

# Assume model_list contains all your models
main_models_supply <- model_list[seq(22, length(model_list), by = 3)]
volume_models_supply <- model_list[seq(23, length(model_list), by = 3)]
binary_models_supply <- model_list[seq(24, length(model_list), by = 3)]

print(model_list)


fixest::etable(main_models_supply, 
depvar = FALSE, drop.section = "fixef",
tex=TRUE, digits=3, fitstat=c( "ar2"), 
# keep=c("IHS"),
file="Results/main_models_supply.tex",
postprocess.tex = change_column_widths_4,
replace = TRUE,
style.tex=fixest::style.tex("aer", line.top ="",
                            fixef.title = "\\midrule", 
var.title = "$\\textbf{Fixed effects}$"))

fixest::etable(volume_models_supply, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("my", "n", "ar2"), 
               # keep=c("IHS"),
               file="Results/volume_models_supply.tex",
               postprocess.tex = change_column_widths_4,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule"))
fixest::etable(binary_models_supply, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("my", "n", "ar2"), 
               # keep=c("IHS"),
               file="Results/binary_models_supply.tex",
               postprocess.tex = change_column_widths_4,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule"))


main_models_land <- model_list[seq(1, 13, by = 3)]
volume_models_land <- model_list[seq(2, 14, by = 3)]
binary_models_land <- model_list[seq(3, 15, by = 3)]

main_models_mechanisms <- model_list[seq(16, 19, by = 3)]

fixest::etable(main_models_land, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("ar2"), 
               # keep=c("IHS"),
               file="Results/main_models_land.tex",
               postprocess.tex = change_column_widths_5,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule", 
                        var.title = "$\\textbf{Fixed effects}$"))

fixest::etable(volume_models_land, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("my", "n", "ar2"), 
               # keep=c("IHS"),
               file="Results/volume_models_land.tex",
               postprocess.tex = change_column_widths_5,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule", 
                     var.title = "$\\textbf{Fixed effects}$"))
fixest::etable(binary_models_land, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("my", "n", "ar2"), 
               # keep=c("IHS"),
               file="Results/binary_models_land.tex",
               postprocess.tex = change_column_widths_5,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule", 
                          var.title = "$\\textbf{Fixed effects}$"))


fixest::etable(main_models_mechanisms, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("ar2"), 
               # keep=c("IHS"),
               file="Results/main_models_mechanisms.tex",
               postprocess.tex = remove_model_numbers,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule", 
                                           var.title = "$\\textbf{Fixed effects}$"))

#IV function code 
#for now writing it with endogenous/iv pairs.  
#trying with lagged share and baseline share 
#both are strong instruments 

endog_instrument_pairs <- list("china_exposure_bin ~ IV_multi_lag_bin" = "bin_lag",
                               "china_exposure_bin ~ IV_multi_baseline_bin"= "bin_baseline") 
#just running the first stage to see them 
first_stage_lag <- twfe_only(municipal_supplier, "china_exposure_bin", "IV_multi_lag_bin")
first_stage_base <- twfe_only(municipal_supplier, "china_exposure_bin", "IV_multi_baseline_bin")

print(first_stage_lag$fstat)

fixest::etable(first_stage_lag, first_stage_base,
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("ar2"), 
               file="Results/first_stage.tex",
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule"))

iv_model <- function(data, dependent_var, endog_instrument_pair) {
  # Construct the formula dynamically
  formula <- as.formula(paste0(dependent_var, "~ 1  ", "| MunicipalCode + state^year |", endog_instrument_pair))
  
  # Run the feols regression
  model <- feols(fml = formula, data = data)
  return(model)  # Explicitly return the model object
}

model_list_iv<- list()

for (x in dependent_var_list) {
  for (y in names(endog_instrument_pairs)) {
    model <- iv_model(municipal_supplier, x, y)  # Capture the returned model object
    model_list_iv[[paste0(x, "_", y)]] <- model  # Save the model into a list with a unique name
  }
}

summary(model_list_iv[[1]], stage = 1)
summary(model_list_iv[[2]], stage = 1)

lag_models_supply <- model_list_iv[seq(15, length(model_list_iv), by = 2)]
baseline_models_supply <- model_list_iv[seq(16, length(model_list_iv), by = 2)]

lag_models_land <- model_list_iv[seq(1, 9, by = 2)]
baseline_models_land <- model_list_iv[seq(2, 10, by = 2)]

lag_models_mechanisms <- model_list_iv[seq(11, 13, by = 2)]
baseline_models_mechanisms <- model_list_iv[seq(12, 14, by = 2)]


fixest::etable(lag_models_supply, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("ar2"), 
               # keep=c("IHS"),
               file="Results/lag_models_supply.tex",
               postprocess.tex = both_4,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule", 
               var.title = "$\\textbf{IV: lagged shares}$"))
fixest::etable(baseline_models_supply, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("my", "n", "ar2"), 
               # keep=c("IHS"),
               file="Results/baseline_models_supply.tex",
               postprocess.tex = both_4,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule", 
               var.title = "$\\textbf{IV: baseline shares}$"))

fixest::etable(lag_models_land, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("ar2"), 
               # keep=c("IHS"),
               file="Results/lag_models_land.tex",
               postprocess.tex = both_5,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule", 
               var.title = "$\\textbf{IV: lagged shares}$"))
fixest::etable(baseline_models_land, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("my", "n", "ar2"), 
               # keep=c("IHS"),
               file="Results/baseline_models_land.tex",
               postprocess.tex = both_5,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule",
               var.title = "$\\textbf{IV: baseline shares}$"))

fixest::etable(lag_models_mechanisms, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("ar2"), 
               # keep=c("IHS"),
               file="Results/lag_models_mechanisms.tex",
               postprocess.tex = remove_model_numbers,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule", 
                                           var.title = "$\\textbf{IV: lagged shares}$"))
fixest::etable(baseline_models_mechanisms, 
               depvar = FALSE, drop.section = "fixef",
               tex=TRUE, digits=3, fitstat=c("my", "n", "ar2"), 
               # keep=c("IHS"),
               file="Results/baseline_models_mechanisms.tex",
               postprocess.tex = remove_model_numbers,
               replace = TRUE,
               style.tex=fixest::style.tex("aer", line.top ="",
                                           fixef.title = "\\midrule",
                                           var.title = "$\\textbf{IV: baseline shares}$"))

#Back of the envelope 

BOE <- municipal_supplier %>%
  group_by(state, year) %>%
  summarise(
    exposure = mean(china_exposure_bin, na.rm = TRUE),
    pct_u24 = sum(china_exposure_bin * 0.13, na.rm = TRUE),
    head_u24 = sum(china_exposure_bin * 4564, na.rm = TRUE),
    pasture_loss = sum(china_exposure_bin * pasture * -0.2, na.rm = TRUE),
    avoided_defo = sum(china_exposure_bin * TotalMunicipalAreaHa * -0.002, na.rm = TRUE),
    avoided_defo_amazon = sum(china_exposure_bin * TotalMunicipalAreaHa * -0.002 * Pct_of_Mun_in_LegalAm / 100, na.rm = TRUE)) %>% 
      ungroup()

BOE_totals <- BOE %>% 
  summarise(pasture_loss = sum(pasture_loss),
            avoided_defo = sum(avoided_defo),
            avoided_defo_amazon = sum(avoided_defo_amazon)
  )

            
#single outcome models
#Outcome 1
#conversion to crops 
#diff in diff 
m_to_crop <- feols(fml = to_crop_pct ~ china_exposure_bin | MunicipalCode + state^year , cluster = ~MunicipalCode, data = municipal_supplier)
#IV 
m_iv1_to_crop <- feols(fml = to_crop_pct ~ 1 | MunicipalCode + state^year | china_exposure_bin ~ IV_multi_lag_bin, cluster = ~MunicipalCode, data = municipal_supplier)
m_iv3_to_crop <- feols(fml = to_crop_pct ~ 1 | MunicipalCode + state^year | china_exposure_bin ~ IV_cons_lag, cluster = ~MunicipalCode, data = municipal_supplier)

#first stage results 
summary(m_iv1_to_crop, stage = 1)
#summary(m_iv2_to_crop, stage = 1)
summary(m_iv3_to_crop, stage = 1)
#summary(m_iv4_to_crop, stage = 1)


fixest::etable(m_to_crop, m_iv1_to_crop, m_iv3_to_crop)

fixest::etable(list(m_to_crop, m_iv1_to_crop),
               se.below = TRUE,
               signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.1),
               fitstat = ~ n + r2 + f,
               tex = TRUE)

mean_to_crop_pct <- mean(municipal_supplier$to_crop_pct, na.rm = TRUE)
print(mean_to_crop_pct)

#deforestation 
m_defo <- feols(fml = deforest_tot_pct ~ china_exposure_bin | MunicipalCode + state^year , cluster = ~MunicipalCode, data = municipal_supplier)
m_iv1_defo <- feols(fml = deforest_tot_pct ~ 1 | MunicipalCode + state^year | china_exposure_bin ~ IV_multi_lag_bin, cluster = ~MunicipalCode, data = municipal_supplier)
#m_iv3_defo <- feols(fml = deforest_tot_pct ~ 1 | MunicipalCode + year | china_exposure ~ IV_cons_lag, data = municipal_main)


fixest::etable(m_defo, m_iv1_defo)

#Outcome 2
#defo for pasture only 
m_defo_past <- feols(fml = deforest_past_pct ~ china_exposure_bin | MunicipalCode + state^year , cluster = ~MunicipalCode, data = municipal_supplier)
m_iv1_defo_past <- feols(fml = deforest_past_pct ~ 1 | MunicipalCode + state^year | china_exposure_bin ~ IV_multi_lag_bin, cluster = ~MunicipalCode, data = municipal_supplier)

mean_deforest_past_pct <- mean(municipal_supplier$deforest_past_pct, na.rm = TRUE)
print(mean_deforest_past_pct)

#fixest::etable(m_defo_past, m_iv1_defo_past)

fixest::etable(list(m_defo_past, m_iv1_defo_past),
       se.below = TRUE,
       signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.1),
       fitstat = ~ n + r2 + f,
       tex = TRUE)

#age 
#pct under 24
m_bin_u24 <- feols(fml = pct_u24 ~ china_exposure_bin | MunicipalCode + state^year , cluster = ~MunicipalCode, data = municipal_supplier)
m_u24 <- feols(fml = pct_u24 ~ china_exposure_bin | MunicipalCode + state^year , cluster = ~MunicipalCode, data = municipal_supplier)
m_iv1_u24 <- feols(fml = pct_u24 ~ 1 | MunicipalCode + state^year | china_exposure_bin ~ IV_multi_lag_bin, cluster = ~MunicipalCode, data = municipal_supplier)
#total head under 24
m_bin_u24_heads <- feols(fml = head_u24_male ~ china_exposure_bin | MunicipalCode + year , cluster = ~MunicipalCode, data = municipal_supplier)
m_u24_heads <- feols(fml = head_u24_male ~ china_exposure_bin | MunicipalCode + year , cluster = ~MunicipalCode, data = municipal_supplier)
m_iv1_u24_heads <- feols(fml = head_u24_male ~ 1 | MunicipalCode + year | china_exposure_bin ~ IV_multi_lag_bin, cluster = ~MunicipalCode, data = municipal_supplier)
#log total head under 24 (confirm no zeros, if so try inverse hyperbolic sine )

#pct under 36 
m_bin_u36 <- feols(fml = pct_u36 ~ china_exposure_bin | MunicipalCode + year , cluster = ~MunicipalCode, data = municipal_supplier)
m_u36 <- feols(fml = pct_u36 ~ china_exposure_bin | MunicipalCode + year , cluster = ~MunicipalCode, data = municipal_supplier)
m_iv1_u36 <- feols(fml = pct_u36 ~ 1 | MunicipalCode + year | china_exposure_bin ~ IV_multi_lag_bin, cluster = ~MunicipalCode, data = municipal_supplier)

m_bin_u36_heads <- feols(fml = head_u36_male ~ china_exposure_bin | MunicipalCode + year , cluster = ~MunicipalCode, data = municipal_supplier)
m_u36_heads <- feols(fml = head_u36_male ~ china_exposure_bin | MunicipalCode + year , cluster = ~MunicipalCode, data = municipal_supplier)
m_iv1_u36_heads <- feols(fml = head_u36_male ~ 1 | MunicipalCode + year | china_exposure_bin ~ IV_multi_lag_bin, cluster = ~MunicipalCode, data = municipal_supplier)

fixest::etable(m_bin_u24, m_bin_u24_heads, m_bin_u36, m_bin_u36_heads)
fixest::etable(m_u24, m_iv1_u24, m_u24_heads, m_iv1_u24_heads)
fixest::etable(m_u36, m_iv1_u36, m_u36_heads, m_iv1_u36_heads)


fixest::etable(list(m_u24, m_iv1_u24),
               se.below = TRUE,
               signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.1),
               fitstat = ~ n + r2 + f,
               tex = TRUE)

mean_pct_u24 <- mean(municipal_supplier$pct_u24, na.rm = TRUE)
print(mean_pct_u24)

sum(municipal_main$pct_u36)


#Back of the envelope calculation

back_of_env <- municipal_supplier %>%
  filter(year == 2020) %>%
  select(MunicipalCode, year, 
         TotalMunicipalAreaHa, 
         china_exposure_bin,
         legal_amazon,
         state) %>%
  mutate(ha_spared = TotalMunicipalAreaHa * china_exposure_bin * 
           abs(m_iv1_defo_past$coefficients)) %>%
  group_by(state) %>%
  summarise(ha_spared_biome = sum(ha_spared), .groups = "drop")
