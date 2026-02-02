#Merge data sources for China exports and Brazilian beef supply paper
#libraries 
install.packages("fuzzyjoin")
install.packages("tidyr")
install.packages("tidyverse")
install.packages("ivreg")
library(tidyverse)
library(dplyr)
require("lfe")
require("stargazer")
library(stringr)
library(tidyr)
library(foreign)
#library(multcomp)
#library(RcppRoll)
library(fuzzyjoin)
library(fixest)
library(readr)



#Working directory 
setwd("C:/Users/marins/Box/brazil_beef_exports_to_china")

#Read in data by type and format for merges 

#1. national level beef export data
beef_export_annual <- read.csv(file = "mdic/mdic_bovine_export_volume_to_china_per_product_per_year.csv")

#We only want beef for consumption 
#look at purposes
unique(beef_export_annual$NO_NCM_ING)
#remove exports with terms associated with leather 
matches <- c("leath", "skin", "tan")
beef_export_annual$leather <- grepl(paste(matches, collapse = "|"), beef_export_annual$NO_NCM_ING,ignore.case = TRUE)
beef_export_annual_meat <- subset(beef_export_annual, beef_export_annual$leather == "FALSE")

#annual total kg of exports across meat products 
annual_exports <- beef_export_annual_meat  %>%
  group_by(CO_ANO) %>%
  summarise(export_kg = sum(kg_liquido),
            .groups = 'drop')
annual_exports <- annual_exports %>%
  rename(year = CO_ANO)

#remove originals from memory 
rm(beef_export_annual, beef_export_annual_meat)

#2. trase export data -- sales to China only 
# trase_main <- read.csv(file="trase/export_volume_all_countries_per_year_logistics_hub_exporter_group.csv")
trase_china <- read.csv(file="trase/export_volume_china_mainland_per_year_logistics_hub_exporter_group_imputed.csv")

trase_china <- trase_china %>%
  rename(Company = exporter_group, volume_china = volume, ExporterMunicipalCode = MunicipalCode)

trase_china <- trase_china %>%
  group_by(ExporterMunicipalCode, Company, year) %>%
  summarise(volume_china = sum(volume_china))

#our states have municipal codes starting with 51, 15, 52, and 11 and we want the post-liberalization years 
trase_china_sample <- subset(trase_china, (ExporterMunicipalCode > 1100000 & ExporterMunicipalCode < 1200000) | (ExporterMunicipalCode > 1500000 & ExporterMunicipalCode < 1600000) | (ExporterMunicipalCode > 5100000 & ExporterMunicipalCode < 5300000) & year > 2014)

#remove original 
rm(trase_china)

#3. municipal land use and cover 
#read in biome size and mapbiomas 
municipal_mapbiomas <- read.csv(file = "municipal_datasets/mapbiomas/mapbiomas_collection9_coverage_stats.csv")

#only keep ag categories 
municipal_mapbiomas <- subset(municipal_mapbiomas, (class_level_1 == "3. Farming" | class_level_1 == "1. Forest") & class_level_2 != "3.3. Forest Plantation")

#rename geocode as MunicipalCode
municipal_mapbiomas <- municipal_mapbiomas %>%
  rename(MunicipalCode = geocode)

#reshape long 
municipal_mapbiomas <- reshape(data = municipal_mapbiomas,
                               idvar = "temp",
                               varying = 13:51,
                               sep = "",
                               timevar = "year",
                               times = c(seq(1985, 2022)),
                               direction = "long" )

#create dataset one by one for each category of interest 
municipal_mapbiomas_forest <- subset(municipal_mapbiomas, class_level_1 == "1. Forest")
municipal_mapbiomas_forest <- municipal_mapbiomas_forest %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(forest = sum(X))

municipal_mapbiomas_pasture <- subset(municipal_mapbiomas, class_level_2 == "3.1. Pasture")
municipal_mapbiomas_pasture <- municipal_mapbiomas_pasture %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(pasture = sum(X))

municipal_mapbiomas_crop <- subset(municipal_mapbiomas, class_level_1 == "3. Farming" & class_level_2 != "3.1. Pasture")
municipal_mapbiomas_crop <- municipal_mapbiomas_crop %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(crop = sum(X))


#Now rearrange biome data 
municipal_biome <- read.csv(file = "municipal_datasets/municipality_biome_legalam.csv", sep = ";")

municipal_biome = reshape(data = municipal_biome,
                          idvar = "MunicipalCode",
                          v.names = c("BiomeHa", "Pct_of_Mun_in_Biome"),
                          timevar = "Biome",
                          direction = "wide")

#dummy variable for amazon
municipal_biome$legal_amazon <- ifelse(municipal_biome$Pct_of_Mun_in_LegalAm > 0, 1, 0)
municipal_biome <- select(municipal_biome, legal_amazon, Pct_of_Mun_in_LegalAm, TotalMunicipalAreaHa, MunicipalCode )

#merge biome and total area with mapbiomas categories 

municipal_land <- merge(municipal_mapbiomas_forest, municipal_biome, "MunicipalCode")
municipal_land <- merge(municipal_mapbiomas_crop, municipal_land, c("MunicipalCode", "year"))
municipal_land <- merge(municipal_mapbiomas_pasture, municipal_land, c("MunicipalCode", "year"))

municipal_land$pct_forest <- municipal_land$forest / municipal_land$TotalMunicipalAreaHa
municipal_land$pct_pasture <- municipal_land$pasture / municipal_land$TotalMunicipalAreaHa
municipal_land$pct_crop <- municipal_land$crop / municipal_land$TotalMunicipalAreaHa
#some forest values > 1 -- follow up 

#remove originals 
rm(municipal_mapbiomas, municipal_mapbiomas_forest, municipal_mapbiomas_crop, municipal_mapbiomas_pasture)

#Now mapbiomas transitions 
municipal_mapbiomas_transitions <- read.csv(file = "municipal_datasets/mapbiomas/mapbiomas_collection9_transition_stats.csv")
municipal_mapbiomas_transitions <- subset(municipal_mapbiomas_transitions, state == "Mato Grosso" | state == "Rondônia" | state == "Pará" | state == "Goiás")
municipal_mapbiomas_transitions = select(municipal_mapbiomas_transitions, state:X2022_2023)
#reshape long 
municipal_mapbiomas_transitions <- reshape(data = municipal_mapbiomas_transitions,
                               idvar = "temp",
                               varying = 17:51,
                               sep = "",
                               timevar = "year",
                               times = c(seq(1985, 2022)),
                               direction = "long" )

municipal_mapbiomas_transitions <- municipal_mapbiomas_transitions %>% 
  rename(MunicipalCode = geocode)
municipal_mapbiomas_deforest <- subset(municipal_mapbiomas_transitions, class_level_1_from == "1. Forest" & class_level_1_to != "1. Forest")
municipal_mapbiomas_deforest_pasture <- subset(municipal_mapbiomas_deforest, class_level_2_to == "3.1. Pasture")
municipal_mapbiomas_deforest_crop <- subset(municipal_mapbiomas_deforest, class_level_2_to == "3.2. Agriculture")
municipal_mapbiomas_to_crop <- subset(municipal_mapbiomas_transitions, class_level_2_from != "3.2. Agriculture" & class_level_2_to == "3.2. Agriculture")
municipal_mapbiomas_pasture_crop <- subset(municipal_mapbiomas_transitions, class_level_2_from == "3.1. Pasture" & class_level_2_to == "3.2. Agriculture")

municipal_mapbiomas_deforest <- municipal_mapbiomas_deforest %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(deforest_tot_ha = sum(X)) 

municipal_mapbiomas_deforest_pasture <- municipal_mapbiomas_deforest_pasture %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(deforest_past_ha = sum(X))

municipal_mapbiomas_deforest_crop <- municipal_mapbiomas_deforest_crop %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(deforest_crop_ha = sum(X)) 

municipal_mapbiomas_pasture_crop <- municipal_mapbiomas_pasture_crop %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(pasture_crop_ha = sum(X)) 

municipal_mapbiomas_to_crop <- municipal_mapbiomas_to_crop %>%
  group_by(MunicipalCode, year) %>% 
  summarise(to_crop_ha = sum(X))

municipal_transitions <- merge(municipal_mapbiomas_deforest, municipal_mapbiomas_deforest_pasture, c('MunicipalCode', 'year'))
municipal_transitions <- merge(municipal_transitions, municipal_mapbiomas_deforest_crop, c('MunicipalCode', 'year'))
municipal_transitions <- merge(municipal_transitions, municipal_mapbiomas_to_crop, c('MunicipalCode', 'year'))
municipal_transitions <- merge(municipal_transitions, municipal_mapbiomas_pasture_crop, c('MunicipalCode', 'year'))
municipal_transitions$year <- str_split_i(municipal_transitions$year, "_", 1)

rm(municipal_biome, municipal_mapbiomas_deforest, municipal_mapbiomas_deforest_crop, municipal_mapbiomas_deforest_pasture, municipal_mapbiomas_to_crop, municipal_mapbiomas_pasture_crop, municipal_mapbiomas_transitions)
#municipal slaughter destinations 

#4. GTA transactions 
#municipal head to each slaughterhouse unit -- pre-calculated by Jake within fixed distances 
#municipal_trans <- read_csv(file = "municipal_datasets/slaughterhouse_exposure/trans_heads_per_company_all_distances.csv", col_names = T)
#municipal_trans_60 <- read.csv(file = "municipal_datasets/slaughterhouse_exposure/trans_heads_per_company_within_60km.csv")
#municipal_trans_100 <- read.csv(file = "municipal_datasets/slaughterhouse_exposure/trans_heads_per_company_within_100km.csv")
#municipal_trans_140 <- read.csv(file = "municipal_datasets/slaughterhouse_exposure/trans_heads_per_company_within_140km.csv")

#use this one just to read in SIF variable
municipal_trans_muni <- read.csv(file = "municipal_datasets/slaughterhouse_exposure/trans_heads_per_company_per_municipality.csv")
slaughterhouse_sif <- municipal_trans_muni %>%
  group_by(CompanyCpfCnpjId, Year) %>%
  summarise(Sif = max(Sif))

#rename for merges 
slaughterhouse_sif<- slaughterhouse_sif %>%
  rename(CompanyCnpjId = CompanyCpfCnpjId)

#transaction-level gta data

# List of X values for generating dataset names
X_values <- c("MT", "PA", "RO", "GO")

# Initialize empty lists to store the results for all municipalities and properties
municipality_list <- list()
property_list <- list()
municipal_trans_list <- list()

# Loop through each X value
for (X in X_values) {
  # Create dataset names dynamically
  main_file <- paste0("gta_transactions/", X, "_transactions.csv")
  age_file <- paste0("gta_transactions/", X, "_transaction_heads_sex_age.csv")
  
  # Read the CSV files for the current X value
  main <- read_csv(file = main_file, col_names = TRUE, show_col_types = FALSE)
  age <- read_csv(file = age_file, col_names = TRUE, show_col_types = FALSE)  
  # Filter and process the 'main' dataset
  main <- subset(main, Purpose == "ABATE" | Purpose == "EXPORTACAO" | Purpose == "ABATE SANITARIO")
  
  # Process the 'age' dataset
  age$head_male <- ifelse(age$Sexo == "M" | age$Sexo == "Macho", age$Heads, 0)
  age$head_u24_male <- if_else((age$Sexo == "M" | age$Sexo == "Macho") & age$AgeGroup != "36 MESES OU MAIS" & age$AgeGroup != "25 A 36 MESES", age$Heads, 0)
  age$head_u36_male <- if_else((age$Sexo == "M" | age$Sexo == "Macho") & age$AgeGroup != "36 MESES OU MAIS", age$Heads, 0)
  
  # Summarize the 'age' data
  age_id <- age %>% 
    group_by(TransactionId) %>%
    summarise(head_tot = sum(Heads),
              head_male = sum(head_male),
              head_u36_male = sum(head_u36_male),
              head_u24_male = sum(head_u24_male),
              )
  
  # Merge 'main' and 'age_id'
  main <- merge(main, age_id, 'TransactionId')
  main$EmissaoDate <- as.Date(main$EmissaoDate)
  main$Year <- as.numeric(format(main$EmissaoDate, format = "%Y"))
  
  # Create property summary
  property <- main %>%
    group_by(sellerSICARId, Year, sellerMunCode) %>% 
    summarise(head_tot = sum(head_tot),
              head_male = sum(head_male),
              head_u36_male = sum(head_u36_male),
              head_u24_male = sum(head_u24_male))
  
  # Calculate percentages
  property$pct_u36 <- property$head_u36_male / property$head_male
  property$pct_u24 <- property$head_u24_male / property$head_male
  
  # Store the processed property data
  property_list[[paste0("property_", X)]] <- property
  
  # Create municipality summary
  municipality <- property %>%
    group_by(sellerMunCode, Year) %>% 
    summarise(head_tot = sum(head_tot), 
              head_male = sum(head_male),
              head_u36_male = sum(head_u36_male),
              head_u24_male = sum(head_u24_male))
  
  # Calculate percentages
  municipality$pct_u36 <- municipality$head_u36_male / municipality$head_male
  municipality$pct_u24 <- municipality$head_u24_male / municipality$head_male
  
  # Store the processed municipality data
  municipality_list[[paste0("municipality_", X)]] <- municipality
  
  municipal_trans <- main %>%
    group_by(sellerMunCode, CompanyCnpjId, Year, CompanyName) %>%
    summarise(head_tot = sum(head_tot),
              head_male = sum(head_male),
              head_u36_male = sum(head_u36_male),
              head_u24_male = sum(head_u24_male),
              ExporterMunicipalCode = max(buyerMunCode),
              MunicipalCentroidDistanceKm = mean(MunicipalCentroidDistanceKm))
  
  municipal_trans_list[[paste0("municipal_trans_", X)]] <- municipal_trans
}

# After the loop, bind all the processed data together for property and municipality
property_final <- do.call(rbind, property_list)
municipality_final <- do.call(rbind, municipality_list)
municipal_trans <-do.call(rbind, municipal_trans_list)

#add Sif variable 
municipal_trans <- merge(municipal_trans, slaughterhouse_sif, c('CompanyCnpjId', 'Year'))

municipal_trans<- municipal_trans %>%
  rename(MunicipalCode = sellerMunCode, year = Year, Company = CompanyName)


rm(main, property, age, age_id)

# Now you have your final datasets:
# property_final: A combined dataset for all properties
# municipality_final: A combined dataset for all municipalities


#MERGES 

#Transactions for slaughter 
#need to flag each slaughterhouse as SIF/exporter/exporter to China in a given year 
#Then collapse to sending municipality with separate variables for in munic, within 60, within 100, within 140 
#rename vars in trase data 

#using a fuzzy match allowing 10 character difference (allows for S/A or alimentos)
municipal_trans <- subset(municipal_trans, !is.na(Company))
municipal_trans <- municipal_trans %>%
  stringdist_join(
  trase_china_sample, 
         by = 'Company',
         mode = 'full',
        method = 'lv',
        max_dist = 10,
        ignore_case = TRUE,
        distance_col = 'distance')

#then only keep cases where the company is in the same municipality and year or there is no exporter 
municipal_trans_good <- subset(municipal_trans, (ExporterMunicipalCode.x == ExporterMunicipalCode.y &  year.x == year.y) | is.na(volume_china))
#manually remove the bad matches 
municipal_trans_good$volume_china <- ifelse(municipal_trans_good$Company.x == "COAGRO" | municipal_trans_good$Company.x == "RUDI DE ROS" | municipal_trans_good$Company.x == "FRIGONORTE" | municipal_trans_good$Company.x == "", NA, municipal_trans_good$volume_china)
municipal_trans_match <- subset(municipal_trans_good, !is.na(municipal_trans_good$volume_china))

#evaluate matches relative to full list of exports from sample 
municipal_trans_match <- municipal_trans_match[order(municipal_trans_match$Company.y, municipal_trans_match$ExporterMunicipalCode.y, municipal_trans_match$year.y),]
trase_china_sample <- trase_china_sample[order(trase_china_sample$Company, trase_china_sample$ExporterMunicipalCode, trase_china_sample$year),]
unique(municipal_trans_match[,c('Company.y', 'year.y', 'ExporterMunicipalCode.y')]) 
#missing: observations from 51 in 2020, Minerva in 1100288, and Mataboi alimentos 

#clean up municipal_trans_good to get rid of duplicate columns and rename the x columns 
municipal_trans_good = municipal_trans_good[,!grepl(".y$",names(municipal_trans_good))]
municipal_trans <- municipal_trans_good %>% 
  rename(Company = Company.x, ExporterMunicipalCode = ExporterMunicipalCode.x, year = year.x )

#merge with annual exports 
rm(municipal_trans_good, municipal_trans_match) 

#Conservative IV: baseline exposure to SIFS x annual China shock to Brazil 
#Step 1. Annual total heads from Brazil to China
#Step 2. Each SIF as percent of municipal total sales, aggregate to total SIF share 
#Step 3: Lag share by 1
#Step 3.5 Baseline 2014 share 
#Step 4. Multiply share by total national volume to China  
#Ste 5. Sum over all SIF connected to the municipality 

#Multi-industry IV: each SIF is an industry -- calculate exposure to that "industry"
#each SIF receives an annual "shock"
#municipal shift-share is sum over all SIFs(lagged exposure to the SIF * the SIF's shock) 
#Step 1. Annual total heads from that SIF to China 
#Step 2. SIF as percent of municipal total sales
#Step 3. Lag share by 1
#Step 3.5 Baseline 2014 share 
#Step 4. Multiply lag share by SIF volume to China
#Step 5. Sum over all SIF connected to the municipality 

#1. 
#conservative: above 

#multi-industry 
municipal_head_annual <- municipal_trans %>% 
  group_by(MunicipalCode, year) %>%
  summarise(head_tot_mun = sum(head_tot))
#2.
municipal_trans <- merge(municipal_trans, municipal_head_annual, c('year', 'MunicipalCode'))
municipal_trans$company_share <- municipal_trans$head_tot / municipal_trans$head_tot_mun
#3. 
municipal_trans <- municipal_trans[order(municipal_trans$MunicipalCode, municipal_trans$Company, municipal_trans$year),]
municipal_trans <- mutate(municipal_trans, company_share_l1 = lag(company_share))
#3.5 
municipal_trans$baseline_share <- ifelse(municipal_trans$year == 2014, municipal_trans$company_share, 0)
municipal_share_baseline <- municipal_trans %>% 
  group_by(MunicipalCode, Company) %>%
  summarise(baseline_share = max(baseline_share))
municipal_trans = select(municipal_trans, -baseline_share)
municipal_trans <- merge(municipal_trans, municipal_share_baseline, c('MunicipalCode', 'Company'))

#4. 
#conservative 
municipal_trans <- merge(municipal_trans, annual_exports, 'year')
municipal_trans$share_sif <- municipal_trans$company_share_l1 * municipal_trans$Sif * municipal_trans$export_kg
municipal_trans$share_sif_baseline <- municipal_trans$baseline_share * municipal_trans$Sif * municipal_trans$export_kg 

#multi-industry 
municipal_trans$volume_china <- ifelse(is.na(municipal_trans$volume_china), 0, municipal_trans$volume_china)
municipal_trans$share_china_current <- municipal_trans$company_share * municipal_trans$volume_china 
municipal_trans$share_china_lag <- municipal_trans$company_share_l1 * municipal_trans$volume_china 
municipal_trans$share_china_baseline <- municipal_trans$baseline_share * municipal_trans$volume_china 

#multi-industry, any export 
municipal_trans$any_china <- ifelse(municipal_trans$volume_china > 0, 1, 0)
municipal_trans$any_china_current <- municipal_trans$company_share * municipal_trans$any_china
municipal_trans$any_china_lag <- municipal_trans$company_share_l1 * municipal_trans$any_china 
municipal_trans$any_china_baseline <- municipal_trans$baseline_share * municipal_trans$any_china 


#5. 
#convert to annual municipal data, share to SIF 
municipal_trans$Heads_SIF <- municipal_trans$head_tot * municipal_trans$Sif
municipal_trans_annual <- municipal_trans %>% 
  group_by(MunicipalCode, year) %>%
  summarise(head_tot = sum(head_tot),
            Heads_SIF = sum(Heads_SIF),
            head_male = sum(head_male),
            head_u24_male = sum(head_u24_male),
            head_u36_male = sum(head_u36_male),
            china_exposure = sum(share_china_current),
            IV_multi_lag = sum(share_china_lag),
            IV_multi_baseline = sum(share_china_baseline),
            china_exposure_bin = sum(any_china_current),
            IV_multi_lag_bin = sum(any_china_lag),
            IV_multi_baseline_bin = sum(any_china_baseline),
            IV_cons_lag = sum(share_sif),
            IV_cons_baseline = sum(share_sif_baseline))
municipal_trans_annual$share_SIF <- municipal_trans_annual$Heads_SIF / municipal_trans_annual$head_tot

municipal_trans_annual$pct_u24 = municipal_trans_annual$head_u24_male / municipal_trans_annual$head_male
municipal_trans_annual$pct_u36 = municipal_trans_annual$head_u36_male / municipal_trans_annual$head_male
municipal_trans_annual$china_binary = ifelse(municipal_trans_annual$china_exposure > 0, 1, 0)

  
#merge with municipal land, transitions, total exports 

municipal_main <- merge(municipal_trans_annual, municipal_land, c('year', 'MunicipalCode'))
municipal_main <- merge(municipal_main, municipal_transitions, c('year', 'MunicipalCode'))
municipal_main <- merge(municipal_main, annual_exports, 'year')

#outcome variable creation 
municipal_main$deforest_tot_pct <- municipal_main$deforest_tot_ha / municipal_main$TotalMunicipalAreaHa
municipal_main$deforest_past_pct <- municipal_main$deforest_past_ha / municipal_main$TotalMunicipalAreaHa
municipal_main$deforest_crop_pct <- municipal_main$deforest_crop_ha / municipal_main$TotalMunicipalAreaHa
municipal_main$to_crop_pct <- municipal_main$to_crop_ha / municipal_main$TotalMunicipalAreaHa


municipal_main <- municipal_main[order(municipal_main$MunicipalCode, municipal_main$year),]
unique(municipal_trans_annual$year)
unique(municipal_transitions$year)
unique(annual_exports$year)

unique(municipal_trans$MunicipalCode)
unique(municipal_transitions$MunicipalCode)