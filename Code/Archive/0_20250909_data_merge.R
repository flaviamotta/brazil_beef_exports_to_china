#Merge data sources for China exports and Brazilian beef supply paper
#libraries 
install.packages("fuzzyjoin")
#install.packages("tidyr")
#install.packages("tidyverse")
#install.packages("ivreg")
library(tidyverse)
library(dplyr)
require("lfe")
# require("stargazer")
library(stringr)
library(tidyr)
library(foreign)
#library(multcomp)
#library(RcppRoll)
library(fuzzyjoin)
library(fixest)
library(readr)
library(readxl)#new library
library(reshape2)#new library 

#Linux--------------------------------------------------------------------------
#install.packages("unix")
#library(unix)
#rlimit_as(1e14)
#-------------------------------------------------------------------------------


#Working directory 
#setwd("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Data")
 setwd("C:/Users/marins/Box/brazil_beef_exports_to_china/Data")
#setwd("/home/mpotto/Code/Flavia/brazil_beef_exports_to_china/Data")

#Read in data by type and format for merges 

#1. national level beef export data
beef_export_annual <- read.csv(file = "mdic/mdic_bovine_export_volume_to_china_per_product_per_year.csv")

#We only want beef for consumption 
#look at purposes
unique(beef_export_annual$NO_NCM_ING)
#remove exports that are not related to beef using the NCM
#These NCM codes are related to: Leather, fat, antibodies, and bovine pericardium (biomaterials for medical implants)
matches <- c(15020011, 15020019, 15021090, 30019020, 38221940, 
             41012010, 41012110, 41015010, 41015020, 41019010, 
             41019020, 41019030, 41041011, 41041012, 41041090, 
             41041111, 41041112, 41041113, 41041114, 41041121, 
             41041122, 41041123, 41041124, 41041910, 41041920, 
             41041930, 41041940, 41042211, 41042212, 41042213, 
             41042219, 41042900, 41043111, 41043911, 41043912, 
             41043990, 41044110, 41044120, 41044130, 41044920, 
             41071110, 41071120, 41071210, 41071220, 41071910, 
             41071920, 41079110, 41079210, 41079910)

beef_export_annual$notmeat <- beef_export_annual$CO_NCM %in% matches
beef_export_annual_meat <- subset(beef_export_annual,
                                   beef_export_annual$notmeat == "FALSE")

#annual total kg of exports across meat products 
annual_exports <- beef_export_annual_meat  %>%
  group_by(CO_ANO) %>%
  summarise(export_kg = sum(kg_liquido),
            .groups = 'drop')
annual_exports <- annual_exports %>%
  rename(year = CO_ANO)

#remove originals from memory 
rm(beef_export_annual, beef_export_annual_meat)


#3. municipal land use and cover 
#read in biome size and mapbiomas 
municipal_mapbiomas <- read.csv(file = "municipal_datasets/mapbiomas/mapbiomas_collection10_coverage_stats.csv")

#only keep ag categories 
municipal_mapbiomas <- subset(municipal_mapbiomas, (class_level_1 == "3. Farming" | class_level_1 == "1. Forest") & class_level_2 != "3.3. Forest Plantation")

#rename geocode as MunicipalCode
municipal_mapbiomas <- municipal_mapbiomas %>%
  rename(MunicipalCode = geocode)

#reshape long 
municipal_mapbiomas <- reshape(data = municipal_mapbiomas,
                               idvar = "temp",
                               varying = 15:54,
                               sep = "",
                               timevar = "year",
                               times = c(seq(1985, 2024)),
                               direction = "long" )

#create dataset one by one for each category of interest 
municipal_mapbiomas_forest <- subset(municipal_mapbiomas, class_level_1 == "1. Forest")
municipal_mapbiomas_forest <- municipal_mapbiomas_forest %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(forest = sum(X), .groups = "drop")

municipal_mapbiomas_pasture <- subset(municipal_mapbiomas, class_level_2 == "3.1. Pasture")
municipal_mapbiomas_pasture <- municipal_mapbiomas_pasture %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(pasture = sum(X), .groups = "drop")

municipal_mapbiomas_crop <- subset(municipal_mapbiomas, class_level_1 == "3. Farming" & class_level_2 != "3.1. Pasture")
municipal_mapbiomas_crop <- municipal_mapbiomas_crop %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(crop = sum(X), .groups = "drop")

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

#################################### Follow up #################################
municipalities_greater_than_1 <- municipal_land$MunicipalCode[municipal_land$pct_forest > 1]
municipalities_greater_than_1
#The municipality with pct_forest > 1 is Presidente Vargas, MA (2109304).
#I don't think there is anything wrong with the code since I calculated
#the values manually using the data sets, and the values are greater than 1.
################################################################################

#remove originals 
rm(municipal_mapbiomas, municipal_mapbiomas_forest, 
   municipal_mapbiomas_crop, municipal_mapbiomas_pasture, 
   municipalities_greater_than_1)

#Now mapbiomas transitions 
municipal_mapbiomas_transitions <- read.csv(file = "municipal_datasets/mapbiomas/mapbiomas_collection9_transition_stats.csv")
municipal_mapbiomas_transitions <- subset(municipal_mapbiomas_transitions, state == "Mato Grosso" | state == "Rondônia" | state == "Pará" | state == "Goiás")
municipal_mapbiomas_transitions = select(municipal_mapbiomas_transitions, state:X2022_2023)
#reshape long 
municipal_mapbiomas_transitions <- reshape(data = municipal_mapbiomas_transitions,
                               idvar = "temp",
                               varying = 16:53,
                               sep = "",
                               timevar = "year",
                               times = c(seq(1985, 2022)),
                               direction = "long" )

municipal_mapbiomas_transitions <- municipal_mapbiomas_transitions %>% 
  rename(MunicipalCode = geocode)
years <- str_split_fixed(municipal_mapbiomas_transitions$year, "_", n = 2)
municipal_mapbiomas_transitions$year <- years[,1]
rm(years)
municipal_mapbiomas_deforest <- subset(municipal_mapbiomas_transitions, class_level_1_from == "1. Forest" & class_level_1_to != "1. Forest")
municipal_mapbiomas_deforest_pasture <- subset(municipal_mapbiomas_deforest, class_level_2_to == "3.1. Pasture")
municipal_mapbiomas_deforest_crop <- subset(municipal_mapbiomas_deforest, class_level_2_to == "3.2. Agriculture")
municipal_mapbiomas_to_crop <- subset(municipal_mapbiomas_transitions, class_level_2_from != "3.2. Agriculture" & class_level_2_to == "3.2. Agriculture")
municipal_mapbiomas_pasture_crop <- subset(municipal_mapbiomas_transitions, class_level_2_from == "3.1. Pasture" & class_level_2_to == "3.2. Agriculture")

municipal_mapbiomas_deforest <- municipal_mapbiomas_deforest %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(deforest_tot_ha = sum(X), .groups = "drop") 

municipal_mapbiomas_deforest_pasture <- municipal_mapbiomas_deforest_pasture %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(deforest_past_ha = sum(X), .groups = "drop")

municipal_mapbiomas_deforest_crop <- municipal_mapbiomas_deforest_crop %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(deforest_crop_ha = sum(X), .groups = "drop") 

municipal_mapbiomas_pasture_crop <- municipal_mapbiomas_pasture_crop %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(pasture_crop_ha = sum(X), .groups = "drop") 

municipal_mapbiomas_to_crop <- municipal_mapbiomas_to_crop %>%
  group_by(MunicipalCode, year) %>% 
  summarise(to_crop_ha = sum(X), .groups = "drop")

municipal_transitions <- merge(municipal_mapbiomas_deforest, municipal_mapbiomas_deforest_pasture, c('MunicipalCode', 'year'))
municipal_transitions <- merge(municipal_transitions, municipal_mapbiomas_deforest_crop, c('MunicipalCode', 'year'))
municipal_transitions <- merge(municipal_transitions, municipal_mapbiomas_to_crop, c('MunicipalCode', 'year'))
municipal_transitions <- merge(municipal_transitions, municipal_mapbiomas_pasture_crop, c('MunicipalCode', 'year'))
municipal_transitions$year <- map_chr(str_split(municipal_transitions$year,"_"), 1)
municipal_transitions$year <- as.numeric(municipal_transitions$year)

rm(municipal_biome, municipal_mapbiomas_deforest, municipal_mapbiomas_deforest_crop, municipal_mapbiomas_deforest_pasture, municipal_mapbiomas_to_crop, municipal_mapbiomas_pasture_crop, municipal_mapbiomas_transitions)
#municipal slaughter destinations 

#Include pasture degradation
municipal_pasture <- bind_rows(
  lapply(2013:2023, function(i) {
    name_file <- paste0("municipal_datasets/ufmg_lapig/brasil_pasture_vigor_col9_s100_year=", i, ".csv")
    df <- read.csv(file = name_file, sep = ",")
    df$year <- i
    return(df)
  })
)

municipal_pasture <- municipal_pasture %>% 
  rename(MunicipalCode = geocod_mun)

municipal_pasture$area_intermediate <- ifelse(municipal_pasture$classe == "Intermediário", municipal_pasture$area_past_ha , 0)
municipal_pasture$area_severe <- ifelse(municipal_pasture$classe == "Severa", municipal_pasture$area_past_ha, 0)

municipal_pasture <- municipal_pasture %>% 
  group_by(MunicipalCode, year) %>% 
  summarise(
    area_intermediate = sum(area_intermediate),
    area_severe = sum(area_severe)
  )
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
  summarise(Sif = first(SifCode), .groups = "drop")

#rename for merges 
slaughterhouse_sif<- slaughterhouse_sif %>%
  rename(CompanyCnpjId = CompanyCpfCnpjId)

# Identify companies that have at least one valid SIF
valid_sif <- slaughterhouse_sif %>%
  filter(!(Sif %in% c(-1, 0)) & !is.na(Sif)) %>%
  distinct(CompanyCnpjId)

# Check if these companies also have invalid SIF values
potential_corrections <- slaughterhouse_sif %>%
  filter(CompanyCnpjId %in% valid_sif$CompanyCnpjId & 
           (Sif %in% c(-1, 0) | is.na(Sif)))

# View the observations that might need correction
potential_corrections
#So, we can move on, because there is no correction to be made

rm(valid_sif,potential_corrections)

#Creating a Dummy variable for SIF
slaughterhouse_sif$SIF_binary <- ifelse(is.na(slaughterhouse_sif$Sif) | 
                                          slaughterhouse_sif$Sif %in% c(-1, 0), 
                                        0, 1)
#transaction-level gta data

# List of X values for generating dataset names
X_values <- c("MT", "PA", "RO", "GO")
#X_values <- c("mt", "pa", "ro", "go")

# Initialize empty lists to store the results for all municipalities and properties
municipality_list <- list()
property_list <- list()
municipal_trans_list <- list()

gc()
memory.limit(size=56000)

#Loop through each X value
for (X in X_values) {
  #update to GTA data didn't follow same naming convention 
  if (X == "MT" | X == "RO"){
    main_file <- paste0("gta_transactions/", X, "_transactions.csv")
    age_file <- paste0("gta_transactions/", X, "_transaction_heads_sex_age.csv")
    
    # Read the CSV files for the current X value
    main <- read_csv(file = main_file, col_names = TRUE, show_col_types = FALSE)
    age <- read_csv(file = age_file, col_names = TRUE, show_col_types = FALSE)
  }
  
  if (X == "PA" | X == "GO"){
    main_file <- paste0("gta_transactions/", X, "_transactions_gibbs5pt1.txt")
    age_file <- paste0("gta_transactions/", X, "_transaction_heads_sex_age_gibbs5pt1.txt")
    
    # Read the CSV files for the current X value
    main <- read_delim(file = main_file, col_names = TRUE, delim = ",", show_col_types = "FALSE")
    age <- read_delim(file = age_file, col_names = TRUE, delim = ",", show_col_types = "FALSE")
  }

    # Filter and process the 'main' dataset
  main <- subset(main, Purpose == "ABATE" | Purpose == "EXPORTACAO" | Purpose == "ABATE SANITARIO")

  # Process the 'age' dataset
  age$Sexo <- toupper(age$Sexo)
  age$head_male <- ifelse(age$Sexo == "M" | age$Sexo == "MACHO", age$Heads, 0)
  age$head_u24_male <- if_else((age$Sexo == "M" | age$Sexo == "MACHO") & age$AgeGroup != "36 MESES OU MAIS" & age$AgeGroup != "25 A 36 MESES", age$Heads, 0)
  age$head_u36_male <- if_else((age$Sexo == "M" | age$Sexo == "MACHO") & age$AgeGroup != "36 MESES OU MAIS", age$Heads, 0)

  # Summarize the 'age' data
  age_id <- age %>%
    group_by(TransactionId) %>%
    summarise(head_tot = sum(Heads),
              head_male = sum(head_male),
              head_u36_male = sum(head_u36_male),
              head_u24_male = sum(head_u24_male),
              .groups = "drop")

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
              head_u24_male = sum(head_u24_male),
              .groups = "drop")

  # Calculate percentages
  # property$pct_u36 <- property$head_u36_male / property$head_male
  # property$pct_u24 <- property$head_u24_male / property$head_male
  property$pct_u36 <- with(property, ifelse(head_male == 0, 0, 
                                            head_u36_male / head_male))
  property$pct_u24 <- with(property, ifelse(head_male == 0, 0, 
                                            head_u24_male / head_male))
  

  # Store the processed property data
  property_list[[paste0("property_", X)]] <- property

  # Create municipality summary
  municipality <- property %>%
    group_by(sellerMunCode, Year) %>%
    summarise(head_tot = sum(head_tot),
              head_male = sum(head_male),
              head_u36_male = sum(head_u36_male),
              head_u24_male = sum(head_u24_male),
              .groups = "drop")

  # Calculate percentages
  # municipality$pct_u36 <- municipality$head_u36_male / municipality$head_male
  # municipality$pct_u24 <- municipality$head_u24_male / municipality$head_male
  municipality$pct_u36 <- with(municipality, ifelse(head_male == 0, 0, 
                                                    head_u36_male / head_male))
  municipality$pct_u24 <- with(municipality, ifelse(head_male == 0, 0, 
                                                    head_u24_male / head_male))
  

  # Store the processed municipality data
  municipality_list[[paste0("municipality_", X)]] <- municipality

  municipal_trans <- main %>%
    group_by(sellerMunCode, CompanyCnpjId, Year, CompanyName) %>%
    summarise(head_tot = sum(head_tot),
              head_male = sum(head_male),
              head_u36_male = sum(head_u36_male),
              head_u24_male = sum(head_u24_male),
              ExporterMunicipalCode = max(buyerMunCode),
              MunicipalCentroidDistanceKm = mean(MunicipalCentroidDistanceKm),
              .groups = "drop")

  municipal_trans_list[[paste0("municipal_trans_", X)]] <- municipal_trans
}

gc()

# After the loop, bind all the processed data together for property and municipality
property_final <- do.call(rbind, property_list)
municipality_final <- do.call(rbind, municipality_list)
municipal_trans <-do.call(rbind, municipal_trans_list)

#add Sif variable 
municipal_trans <- municipal_trans %>%
  left_join(slaughterhouse_sif, by = c("CompanyCnpjId", "Year"))

municipal_trans <- municipal_trans %>%
  rename(MunicipalCode = sellerMunCode, year = Year, Company = CompanyName,
         SIF = Sif)

sum(is.na(municipal_trans$SIF))

rm(main, property, age, age_id)


# Identify companies that have at least one valid SIF
valid_sif <- municipal_trans %>%
  filter(!(SIF %in% c(-1, 0)) & !is.na(SIF))

valid_sif <- valid_sif %>%
  group_by(CompanyCnpjId, ExporterMunicipalCode, Company) %>%  
  summarise(SIF = first(SIF), .groups = "drop")

# Check if these companies also have invalid SIF values
potential_corrections <- municipal_trans %>%
  filter(CompanyCnpjId %in% valid_sif$CompanyCnpjId & 
           (SIF %in% c(-1, 0) | is.na(SIF)))

# View the observations that might need correction
view(potential_corrections)

# Update the NA values in potential_corrections
potential_corrections <- potential_corrections %>%
  left_join(valid_sif %>% select(CompanyCnpjId, ExporterMunicipalCode, SIF), 
            by = c("CompanyCnpjId", "ExporterMunicipalCode"), 
            suffix = c("", "_valid")) %>%
  mutate(SIF = ifelse(is.na(SIF_valid), SIF, SIF_valid)) %>%
  select(-SIF_valid)  # Remove helper column

# Update only the rows in municipal_trans that are in potential_corrections
municipal_trans <- municipal_trans %>%
  rows_update(potential_corrections, by = c("MunicipalCode", "CompanyCnpjId", 
                                            "year", "Company", "head_tot", 
                                            "head_male", "head_u36_male", 
                                            "head_u24_male", 
                                            "ExporterMunicipalCode", 
                                            "MunicipalCentroidDistanceKm"))
sum(is.na(municipal_trans$SIF))  
# We reduced NA observations from 11249 to 10859
#Update: this is up to 104,549 after the new data!  Find the source of these new NAs

rm(valid_sif,potential_corrections)

# Now you have your final datasets:
# property_final: A combined dataset for all properties
# municipality_final: A combined dataset for all municipalities


#Data set with all the companies approved to export to China
export_approval_list <- read_excel("Relation _ slaughterhouses _ enabled_adj.xlsx")
export_approval_list <- export_approval_list %>%
  mutate(MunicipalCode = as.integer(MunicipalCode))

# Create key_ID in export_approval_list by combining MunicipalCode and 
#first 7 chars of Establishment 
export_approval_list <- export_approval_list %>%
  mutate(key_ID = paste(MunicipalCode, substr(Establishment, 1, 7), sep = "_"))

for (x in 2015:2024){
  var <- paste0("approved_", x)
  #double check that the early approvals continue to apply later 
  export_approval_list[[var]] <- ifelse(export_approval_list$Year_Qualification<= x, 1, 0 )
  #export_approval_list[[var]] <- ifelse(export_approval_list$Year_Qualification<= x & export_approval_list$Year_Qualification > 2014 , 1, 0 )
}

approval_annual <- reshape2::melt(export_approval_list, 
                        id.vars = c("SIF", "State", "Establishment"),
                        measure.vars = paste0("approved_", 2015:2022),
                        variable.name = "year",
                        value.name = "approved")
approval_annual$year <- as.numeric(gsub("approved_", "", approval_annual$year))

approval_count <- approval_annual %>% 
  group_by(year)%>%
  summarise(total_approved = sum(approved, na.rm = TRUE))

approval_annual <- approval_annual %>%
  left_join(approval_count, by = "year")
approval_annual <- approval_annual %>% 
  left_join(annual_exports, by = "year")

approval_annual$export_vol_avg <- approval_annual$export_kg / approval_annual$total_approved * approval_annual$approved

municipal_trans2 <- municipal_trans %>%
  left_join(select(approval_annual, SIF, year, approved, export_vol_avg), by = c("SIF", "year"))

# Check unique key_IDs
unique(export_approval_list$key_ID) # Note: Two JBS in Campo Grande, MS,
# (SIF 1662 and SIF 4400)

#and data on exports from Trase 
#. trase export data -- sales to China only 
# trase_main <- read.csv(file="trase/export_volume_all_countries_per_year_logistics_hub_exporter_group.csv")
trase_china <- read.csv(file="trase/export_volume_china_mainland_per_year_logistics_hub_exporter_group_imputed.csv")

trase_china <- trase_china %>%
  rename(Company = exporter_group, volume_china = volume, ExporterMunicipalCode = MunicipalCode)


trase_china <- trase_china %>%
  group_by(ExporterMunicipalCode, State, Company, year) %>%
  summarise(volume_china = sum(volume_china), .groups = "drop")

#We are interested in the states: MT, PA, GO, RO and we want the post-liberalization years 
trase_china_sample <- subset(trase_china, State %in% c("MT", "GO", "RO","PA") 
                             & year > 2014)
#This way, we ensure that only values after 2014 are considered.

#remove original 
rm(trase_china)


# Create key_ID in trase_china_sample by combining ExporterMunicipalCode and 
#first 7 chars of Company
trase_china_sample <- trase_china_sample %>%
  mutate(key_ID = paste(ExporterMunicipalCode, substr(Company, 1, 7), sep = "_"))

# Merge trase_china_sample with export_approval_list based on key_ID
trase_china_sample <- trase_china_sample %>%
  left_join(select(export_approval_list, key_ID, SIF), by = "key_ID")



# Count NA values in SIF column after merge
sum(is.na(trase_china_sample$SIF))

# Filter unmatched records (where SIF is NA)
unmatched <- trase_china_sample %>% filter(is.na(SIF))

# Find unmatched records with matching MunicipalCode
unmatched_with_municipal_match <- unmatched %>%
  inner_join(export_approval_list, by = c("ExporterMunicipalCode" = 
                                            "MunicipalCode"))
view(unmatched_with_municipal_match)
# Confirmed that all companies with the same MunicipalCode have different names
#However, the company Fortunceres with SIF 1900 in the municipality with code
#5106752 (Pontes e Lacerda) and the company Fortunceres with SIF 1751 in the 
#municipality with code 5107958 (Tangara da Serra) are also referred as Marfrig
#companies (see https://www.adapar.pr.gov.br/sites/adapar/arquivos_restritos/files/documento/2021-09/sif_habilitac_a_o_chile.pdf)
#Because of that, we are going to substitute the NA for those SIFs.

trase_china_sample <- trase_china_sample %>%
  mutate(SIF = ifelse(key_ID == "5106752_MARFRIG" & is.na(SIF), 1900, SIF))
trase_china_sample <- trase_china_sample %>%
  mutate(SIF = ifelse(key_ID == "5107958_MARFRIG" & is.na(SIF), 1751, SIF))

#Eliminating the NA observations
trase_china_sample <- trase_china_sample %>%
  subset(!is.na(trase_china_sample$SIF))

rm(unmatched,unmatched_with_municipal_match)

###Merging municipal_trans with trase_china_sample considering SIF and Year
#Creating a new ID variable considering SIF and year

trase_china_sample <- trase_china_sample %>%
  mutate(SIF_ID = paste(SIF, year, sep = "_"))

municipal_trans2 <- municipal_trans2 %>%
  mutate(SIF_ID = paste(SIF, year, sep = "_"))

# #now convert the annual approvals to a long dataset 
# approval_annual <- trase_china_sample[, c(1:3, 7,  9:16)]
# 
# approval_annual <- melt(approval_annual, 
#                         id.vars = c("SIF"),
#                         measure.vars = paste0("approved_", 2015:2022),
#                         variable.name = "year",
#                         value.name = "approved")
# approval_annual$year <- as.numeric(gsub("approved_", "", approval_annual$year))



municipal_trans2 <- municipal_trans2 %>%
  left_join(select(trase_china_sample, SIF_ID, volume_china, SIF), by = "SIF_ID")

municipal_trans2 <- municipal_trans2 %>%
  rename(SIF = SIF.x) %>%                     # Rename SIF.x to SIF
  mutate(
    SIF_china = ifelse(is.na(SIF.y), 0, 1), # Create dummy variable that shows the SIFs authorized to sell to china per year
    volume_china = ifelse(is.na(volume_china), 0, volume_china),# Replace NA with 0
    approved = ifelse(is.na(approved), 0 , approved),# Replace NA with 0
    volume_estimated = ifelse(is.na(export_vol_avg), 0, export_vol_avg)                 
    )  %>%  
  select(-SIF.y, -export_vol_avg) # Drop SIF.y

#The following has been affected by using left_join instead of inner_join
#Let us check how many observations that matter (i.e. slaughterhouses that have 
#approval to export to china) were lost in the process of merging (i.e. they had 
#-1,0 or NA as their SIF in the slaughterhouse_sif dataframe).

#length(unique(trase_china_sample$SIF))
#length(unique(municipal_trans2$SIF.y))

#setdiff(trase_china_sample$SIF, municipal_trans2$SIF.y)

#Apparently we have one observation lost, however, by checking which SIF is 
#not present in the municipal_trans2$SIF.y, we get that the company has SIF 791.
#But this SIF is in municipal_trans and also in trase_china_sample, but the
#years are different. 

#municipal_trans %>%
#  filter(SIF == 791) %>%
#  select(year, Company)

#trase_china_sample %>%
#  filter(SIF == 791) %>%
#  select(year, Company)

#municipal_trans %>%
#  filter(SIF == 791 & year>2018) %>%
#  select(year, Company)

#Let us do one more check to see if the Exporter Muncipal codes are the same, 
#i.e., if ExporterMunicipalCode.x==ExporterMunicipalCode.y in the 
#municipal_trans2 data frame. 

# mismatches <- municipal_trans2 %>%
#   filter(ExporterMunicipalCode.x != ExporterMunicipalCode.y)
# 
# print(nrow(mismatches))  # Number of mismatches
# print(mismatches)
# 
# #Now let us do the same check but using the first 7 chr in the Company.x and 
# #Company.y
# mismatches <- municipal_trans2 %>%
#   filter(substr(Company.x, 1, 7) != substr(Company.y, 1, 7))
# 
# print(nrow(mismatches))  
# print(mismatches)        
# 
# #When comparing company names between Company.x and Company.y, some names 
# #appeared as mismatches due to prefixes 
# #(e.g., "FRIGON - IRMAOS GONCALVES COMERCIO E INDUSTRIA" vs. 
# #"IRMAOS GONCALVES COMERCIO E INDUSTRIA").
# 
# #Thus, instead of directly comparing names, let us check whether one name is a 
# #substring of the other, so that only truly different names remain in the 
# #mismatches.
# 
# mismatches <- municipal_trans2 %>%
#   filter(!str_detect(Company.x, fixed(Company.y)) & 
#            !str_detect(Company.y, fixed(Company.x)))
# 
# print(nrow(mismatches))  
# print(mismatches) 

#Perfect, so using the SIF is a good strategy.

municipal_trans <- municipal_trans2
#rm(municipal_trans2)


save(municipal_trans2, file = "municipal_trans2.Rdata")
save(property_final, file = "property_final.Rdata")

#load("property_final.Rdata")


load("property_final.Rdata")
# High-volume suppliers

# 1. Ranking sellerSICARId
ranking <- property_final %>%
  group_by(sellerSICARId) %>%
  summarise(total_head = sum(head_tot, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(total_head))

# 2. Select the top 5% of sellers
n_top <- ceiling(0.05 * nrow(ranking))
top_5_percent_ids <- ranking$sellerSICARId[1:n_top]

data_top5_2 <- ranking[1:n_top,]

# 3. Filter the dataset to include only top 5% sellers
data_top5 <- property_final %>%
  filter(sellerSICARId %in% top_5_percent_ids) %>%
  filter(!is.na(head_tot) & is.finite(head_tot))


# 4. Distributional statistics
stats <- data_top5_2 %>%
  summarise(
    head_tot_mean = mean(head_tot, na.rm = TRUE),
    head_tot_sd = sd(head_tot, na.rm = TRUE),
    head_tot_median = median(head_tot, na.rm = TRUE),
    head_tot_min = min(head_tot, na.rm = TRUE),
    head_tot_max = max(head_tot, na.rm = TRUE),
    
    head_male_mean = mean(head_male, na.rm = TRUE),
    head_male_sd = sd(head_male, na.rm = TRUE),
    head_male_median = median(head_male, na.rm = TRUE),
    head_u36_male_mean = mean(head_u36_male, na.rm = TRUE),
    head_u36_male_sd = sd(head_u36_male, na.rm = TRUE),
    head_u36_male_median = median(head_u36_male, na.rm = TRUE),
    head_u24_male_mean = mean(head_u24_male, na.rm = TRUE),
    head_u24_male_sd = sd(head_u24_male, na.rm = TRUE),
    head_u24_male_median = median(head_u24_male, na.rm = TRUE)
  )

print(stats)

# 5. Graphs

# Boxplot for head_tot
ggplot(data_top5, aes(x = "", y = head_tot)) +
  geom_boxplot(fill = "#FF5F05") +
  labs(title = "Distribution of head_tot (Top 5%)", y = "head_tot") +
  theme_classic()

# Histogram for head_tot
range_vals <- range(data_top5$head_tot, na.rm = TRUE)
binwidth_auto <- (range_vals[2] - range_vals[1]) / 30

ggplot(data_top5, aes(x = head_tot)) +
  geom_histogram(binwidth = binwidth_auto, fill = "#FF5F05") +
  labs(title = "Histogram of head_tot (Top 5%)", x = "head_tot", y = "Frequency") +
  theme_classic()

# Histogram for head_male
range_vals <- range(data_top5$head_male, na.rm = TRUE)
binwidth_auto <- (range_vals[2] - range_vals[1]) / 30  

ggplot(data_top5, aes(x = head_male)) +
  geom_histogram(binwidth = binwidth_auto, fill = "#FF5F05") +
  labs(title = "Histogram of head_male (Top 5%)", x = "head_male", y = "Frequency")+
  theme_classic()

# Time series plot of average head_tot per year
ggplot(data_top5, aes(x = Year, y = head_tot)) +
  stat_summary(fun = "mean", geom = "line", color = "tomato", size = 1.2) +
  labs(title = "Average Annual head_tot (Top 5%)", x = "Year", y = "Average head_tot")+
  theme_classic()

#MERGES 

#Transactions for slaughter 
#need to flag each slaughterhouse as SIF/exporter/exporter to China in a given year 
#Then collapse to sending municipality with separate variables for in munic, within 60, within 100, within 140 
#rename vars in trase data 

#using a fuzzy match allowing 10 character difference (allows for S/A or alimentos)
# municipal_trans <- subset(municipal_trans, !is.na(Company))
# municipal_trans <- municipal_trans %>%
#   stringdist_join(
#   trase_china_sample, 
#          by = 'Company',
#          mode = 'full',
#         method = 'lv',
#         max_dist = 1,
#         ignore_case = TRUE,
#         distance_col = 'distance')
# 
# #then only keep cases where the company is in the same municipality and year or there is no exporter 
# municipal_trans_good <- subset(municipal_trans, (ExporterMunicipalCode.x == ExporterMunicipalCode.y &  year.x == year.y) | is.na(volume_china))
# #manually remove the bad matches 
# municipal_trans_good$volume_china <- ifelse(municipal_trans_good$Company.x == "COAGRO" | municipal_trans_good$Company.x == "RUDI DE ROS" | municipal_trans_good$Company.x == "FRIGONORTE" | municipal_trans_good$Company.x == "", NA, municipal_trans_good$volume_china)
# municipal_trans_match <- subset(municipal_trans_good, !is.na(municipal_trans_good$volume_china))
# 
# #evaluate matches relative to full list of exports from sample 
# municipal_trans_match <- municipal_trans_match[order(municipal_trans_match$Company.y, municipal_trans_match$ExporterMunicipalCode.y, municipal_trans_match$year.y),]
# trase_china_sample <- trase_china_sample[order(trase_china_sample$Company, trase_china_sample$ExporterMunicipalCode, trase_china_sample$year),]
# unique(municipal_trans_match[,c('Company.y', 'year.y', 'ExporterMunicipalCode.y')]) 
# #missing: observations from 51 in 2020, Minerva in 1100288, and Mataboi alimentos 
# 
# #clean up municipal_trans_good to get rid of duplicate columns and rename the x columns 
# municipal_trans_good = municipal_trans_good[,!grepl(".y$",names(municipal_trans_good))]
# municipal_trans <- municipal_trans_good %>% 
#   rename(Company = Company.x, ExporterMunicipalCode = ExporterMunicipalCode.x, year = year.x )
# 
# #merge with annual exports 
# rm(municipal_trans_good, municipal_trans_match) 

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
  summarise(head_tot_mun = sum(head_tot), .groups = "drop")
#2.
municipal_trans <- merge(municipal_trans, municipal_head_annual, c('year', 'MunicipalCode'))
# municipal_trans$company_share <- municipal_trans$head_tot / municipal_trans$head_tot_mun
municipal_trans$company_share <- with(municipal_trans, ifelse(head_tot_mun == 0, 0, 
                                                              head_tot / head_tot_mun))
#3. 
#Lags within the same company and municipal code
municipal_trans <- municipal_trans %>%
  arrange(MunicipalCode, CompanyCnpjId, Company, year) %>%
  group_by(MunicipalCode, CompanyCnpjId, Company) %>%
  mutate(company_share_l1 = lag(company_share)) %>%
  ungroup()

#3.5 
municipal_trans$baseline_share <- ifelse(municipal_trans$year == 2014, 
                                         municipal_trans$company_share, 0)
# municipal_share_baseline <- municipal_trans %>% 
#   group_by(MunicipalCode, Company) %>%
#   summarise(baseline_share = max(baseline_share), .groups = "drop")

#Use companyCnpjID instead of Company because there are same companies with and without LTDA
municipal_share_baseline <- municipal_trans %>% 
  group_by(MunicipalCode, CompanyCnpjId) %>%
  summarise(baseline_share = max(baseline_share), .groups = "drop")

municipal_trans = select(municipal_trans, -baseline_share)
#municipal_trans <- merge(municipal_trans, municipal_share_baseline, c('MunicipalCode', 'Company'))
municipal_trans <- merge(municipal_trans, municipal_share_baseline, c('MunicipalCode', 'CompanyCnpjId'))

#To avoid NA observations
municipal_trans$company_share_l1 <- ifelse(is.na(municipal_trans$company_share_l1), 
                                           0, 
                                           municipal_trans$company_share_l1)
#4. 
#conservative 
municipal_trans <- merge(municipal_trans, annual_exports, 'year')
#this is where we want to change the variable municipal_trans$SIF to be the binary indicator
#of whether the slaughterhouse is a SIF (SIF_binary) 
#Additional option: divide export_kg by number of approved exporters in that year

#We have NA in the SIF_binary which is contaminating other variables
municipal_trans$SIF_binary <- coalesce(municipal_trans$SIF_binary, 0)
municipal_trans$share_sif <- municipal_trans$company_share_l1 * municipal_trans$SIF_binary * municipal_trans$export_kg
municipal_trans$share_sif_baseline <- municipal_trans$baseline_share * municipal_trans$SIF_binary * municipal_trans$export_kg 

#trase volume 
municipal_trans$volume_china <- ifelse(is.na(municipal_trans$volume_china), 0, municipal_trans$volume_china)
municipal_trans$share_china_trase_current <- municipal_trans$company_share * municipal_trans$volume_china 
municipal_trans$share_china_trase_lag <- municipal_trans$company_share_l1 * municipal_trans$volume_china 
municipal_trans$share_china_trase_baseline <- municipal_trans$baseline_share * municipal_trans$volume_china 

#estimated volume 
municipal_trans$share_china_estimated_current <- municipal_trans$company_share * municipal_trans$volume_estimated
municipal_trans$share_china_estimated_lag <- municipal_trans$company_share_l1 * municipal_trans$volume_estimated
municipal_trans$share_china_estimated_baseline <- municipal_trans$baseline_share * municipal_trans$volume_estimated

#multi-industry, any export 
#this is where we will use the authorization binary variable that you created
#it will replace any_china, which was constructed using Trase 
# Now we are using SIF_china instead of any_china

#municipal_trans$SIF_china <- ifelse(municipal_trans$volume_china > 0, 1, 0) #This was done when left_joining with the trase_china_sample
#binary approval based on Flavia's data 
municipal_trans$SIF_china_current <- municipal_trans$company_share * municipal_trans$approved
municipal_trans$SIF_china_lag <- municipal_trans$company_share_l1 * municipal_trans$approved
municipal_trans$SIF_china_baseline <- municipal_trans$baseline_share * municipal_trans$approved

municipal_trans_filtered2 <- municipal_trans %>%
  filter(SIF_china_current != 0)

#5. 
#convert to annual municipal data, share to SIF 
#this doesn't work since SIF isn't binary anymore 
#need to rename SIF code or SIF binary and replace throughout ->
# Now instead of SIF we use SIF_binary 

municipal_trans$Heads_SIF <- municipal_trans$head_tot * municipal_trans$SIF_binary
municipal_trans_annual <- municipal_trans %>% 
  group_by(MunicipalCode, year) %>%
  summarise(head_tot = sum(head_tot),
            Heads_SIF = sum(Heads_SIF),
            head_male = sum(head_male),
            head_u24_male = sum(head_u24_male),
            head_u36_male = sum(head_u36_male),
            china_exposure_trase = sum(share_china_trase_current),
            IV_trase_lag = sum(share_china_trase_lag),
            IV_trase_baseline = sum(share_china_trase_baseline),
            china_exposure_est = sum(share_china_estimated_current),
            IV_est_lag = sum(share_china_estimated_lag),
            IV_est_baseline = sum(share_china_estimated_baseline),
            china_exposure_bin = sum(SIF_china_current),
            IV_multi_lag_bin = sum(SIF_china_lag),
            IV_multi_baseline_bin = sum(SIF_china_baseline),
            IV_cons_lag = sum(share_sif),
            IV_cons_baseline = sum(share_sif_baseline), 
            .groups = "drop")
municipal_trans_annual$share_SIF <- municipal_trans_annual$Heads_SIF / municipal_trans_annual$head_tot

#municipal_trans_annual$pct_u24 = municipal_trans_annual$head_u24_male / municipal_trans_annual$head_male
municipal_trans_annual$pct_u24 <- with(municipal_trans_annual, ifelse(head_male == 0, 0, 
                                                  head_u24_male / head_male))

#municipal_trans_annual$pct_u36 = municipal_trans_annual$head_u36_male / municipal_trans_annual$head_male
municipal_trans_annual$pct_u36 <- with(municipal_trans_annual, ifelse(head_male == 0, 0, 
                                                                      head_u36_male / head_male))

municipal_trans_annual$china_binary = ifelse(municipal_trans_annual$china_exposure_est > 0, 1, 0)

  
#merge with municipal land, transitions, total exports 

municipal_main <- merge(municipal_trans_annual, municipal_land, c('year', 'MunicipalCode'))
municipal_main <- merge(municipal_main, municipal_transitions, c('year', 'MunicipalCode'), all.x = TRUE)
municipal_main <- merge(municipal_main, annual_exports, 'year', all.x = TRUE)
municipal_main <- merge(municipal_main, municipal_pasture, c('year', 'MunicipalCode'), all.x = TRUE)

#outcome variable creation 
municipal_main$deforest_tot_pct <- municipal_main$deforest_tot_ha / municipal_main$TotalMunicipalAreaHa
municipal_main$deforest_past_pct <- municipal_main$deforest_past_ha / municipal_main$TotalMunicipalAreaHa
municipal_main$deforest_crop_pct <- municipal_main$deforest_crop_ha / municipal_main$TotalMunicipalAreaHa
municipal_main$to_crop_pct <- municipal_main$to_crop_ha / municipal_main$TotalMunicipalAreaHa
municipal_main$percent_intermediate <- municipal_main$area_intermediate / municipal_main$TotalMunicipalAreaHa
municipal_main$percent_severe <- municipal_main$area_severe / municipal_main$TotalMunicipalAreaHa
municipal_main$percent_degraded <- (municipal_main$area_intermediate + municipal_main$area_severe) / municipal_main$TotalMunicipalAreaHa

municipal_main <- municipal_main[order(municipal_main$MunicipalCode, municipal_main$year),]
unique(municipal_trans_annual$year)
unique(municipal_transitions$year)
unique(annual_exports$year)

unique(municipal_trans$MunicipalCode)
unique(municipal_transitions$MunicipalCode)
#add state variable for FE 
municipal_main$state <- substr(municipal_main$MunicipalCode, 1, 2)
municipal_main <- subset(municipal_main, state == 11 | state == 15 | state == 51 | state == 52)
#store data 
save(municipal_main, file = "municipal_main.Rdata")