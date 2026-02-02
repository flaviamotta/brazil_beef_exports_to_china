setwd("C:/Users/marins/Box/brazil_beef_exports_to_china")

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

#conversion to crops 
#diff in diff 
m_to_crop <- feols(fml = to_crop_pct ~ china_exposure_bin | MunicipalCode + state^year , data = municipal_supplier)
#IV 
m_iv1_to_crop <- feols(fml = to_crop_pct ~ 1 | MunicipalCode + state^year | china_exposure_bin ~ IV_multi_lag_bin, data = municipal_supplier)
m_iv3_to_crop <- feols(fml = to_crop_pct ~ 1 | MunicipalCode + state^year | china_exposure_bin ~ IV_cons_lag, data = municipal_supplier)

#first stage results 
summary(m_iv1_to_crop, stage = 1)
#summary(m_iv2_to_crop, stage = 1)
summary(m_iv3_to_crop, stage = 1)
#summary(m_iv4_to_crop, stage = 1)


fixest::etable(m_to_crop, m_iv1_to_crop, m_iv3_to_crop)

#deforestation 
m_defo <- feols(fml = deforest_tot_pct ~ china_exposure_bin | MunicipalCode + state^year , data = municipal_supplier)
m_iv1_defo <- feols(fml = deforest_tot_pct ~ 1 | MunicipalCode + state^year | china_exposure_bin ~ IV_multi_lag_bin, data = municipal_supplier)
#m_iv3_defo <- feols(fml = deforest_tot_pct ~ 1 | MunicipalCode + year | china_exposure ~ IV_cons_lag, data = municipal_main)


fixest::etable(m_defo, m_iv1_defo)

#defo for pasture only 
m_defo_past <- feols(fml = deforest_past_pct ~ china_exposure_bin | MunicipalCode + state^year , data = municipal_supplier)
m_iv1_defo_past <- feols(fml = deforest_past_pct ~ 1 | MunicipalCode + state^year | china_exposure_bin ~ IV_multi_lag_bin, data = municipal_supplier)


fixest::etable(m_defo_past, m_iv1_defo_past)

#age 
#pct under 24
m_bin_u24 <- feols(fml = pct_u24 ~ china_exposure_bin | MunicipalCode + state^year , data = municipal_supplier)
m_u24 <- feols(fml = pct_u24 ~ china_exposure_bin | MunicipalCode + state^year , data = municipal_supplier)
m_iv1_u24 <- feols(fml = pct_u24 ~ 1 | MunicipalCode + state^year | china_exposure_bin ~ IV_multi_lag_bin, data = municipal_supplier)
#total head under 24
m_bin_u24_heads <- feols(fml = head_u24_male ~ china_exposure_bin | MunicipalCode + year , data = municipal_supplier)
m_u24_heads <- feols(fml = head_u24_male ~ china_exposure_bin | MunicipalCode + year , data = municipal_supplier)
m_iv1_u24_heads <- feols(fml = head_u24_male ~ 1 | MunicipalCode + year | china_exposure_bin ~ IV_multi_lag_bin, data = municipal_supplier)
#log total head under 24 (confirm no zeros, if so try inverse hyperbolic sine )

#pct under 36 
m_bin_u36 <- feols(fml = pct_u36 ~ china_exposure_bin | MunicipalCode + year , data = municipal_supplier)
m_u36 <- feols(fml = pct_u36 ~ china_exposure_bin | MunicipalCode + year , data = municipal_supplier)
m_iv1_u36 <- feols(fml = pct_u36 ~ 1 | MunicipalCode + year | china_exposure_bin ~ IV_multi_lag_bin, data = municipal_supplier)

m_bin_u36_heads <- feols(fml = head_u36_male ~ china_exposure_bin | MunicipalCode + year , data = municipal_supplier)
m_u36_heads <- feols(fml = head_u36_male ~ china_exposure_bin | MunicipalCode + year , data = municipal_supplier)
m_iv1_u36_heads <- feols(fml = head_u36_male ~ 1 | MunicipalCode + year | china_exposure_bin ~ IV_multi_lag_bin, data = municipal_supplier)

fixest::etable(m_bin_u24, m_bin_u24_heads, m_bin_u36, m_bin_u36_heads)
fixest::etable(m_u24, m_iv1_u24, m_u24_heads, m_iv1_u24_heads)
fixest::etable(m_u36, m_iv1_u36, m_u36_heads, m_iv1_u36_heads)

sum(municipal_main$pct_u36)
