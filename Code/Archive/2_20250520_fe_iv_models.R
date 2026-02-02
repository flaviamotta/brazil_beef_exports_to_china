setwd("C:/Users/marins/Box/brazil_beef_exports_to_china")
setwd("C:/Users/lacas/OneDrive/FLÁVIA/PhD/Research/brazil_beef_exports_to_china")


load("Data/municipal_main.Rdata")


#regressions 

municipal_supplier <- subset(municipal_main,  year > 2012 &  municipal_main$head_male > 0 )


# Define the function
twfe_only <- function(data, dependent_var, independent_vars) {
  # Construct the formula dynamically
  formula <- as.formula(paste(dependent_var, "~", paste(independent_vars, collapse = " + "), "| MunicipalCode + state^year"))
  
  # Run the feols regression
  model <- feols(formula, data = data)
  return(model)  # Explicitly return the model object
}

# Lists of dependent and independent variables
dependent_var_list <- c("to_crop_pct", "deforest_tot_pct", "deforest_past_pct", "pct_u24", "pct_u36", "head_u24_male", "head_u36_male")
independent_var_list <- c("china_exposure_bin", "china_exposure_est", "china_binary")

# Create an empty list to store models
model_list <- list()

# Loop over variables and store results
for (x in dependent_var_list) {
  for (y in independent_var_list) {
    model <- twfe_only(municipal_supplier, x, y)  # Capture the returned model object
    model_list[[paste0(x, "_", y)]] <- model  # Save the model into a list with a unique name
  }
}

#we have a sample size change when we do percent of head.  Municipalities with no male head sales??
#there are a lot of them.  Why is that? #need to go back to the age datasets and make sure we're not filtering wrong
#then go to the property-level datasets and see who is selling to the slaughterhouses that sell to China 
etable(model_list)

#old code
#Use this to create functions for the IV models 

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
