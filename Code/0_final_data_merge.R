library(fixest)
library(dplyr)
library(stargazer)
library(car)
library(broom)
library(readxl)
library(tidyr)
library(purrr)
library(stringr)
library(sf)
library(geosphere)


# Working directory ------------------------------------------------------------
setwd("~/Code/brazil_beef_exports_to_china")
GTA_DIR <- "Data/gta_transactions"
DATA_DIR <- "Data/"
output_DIR <- "Data/output/"

# SECTION 1: GTA TRANSACTIONS (cattle movements) -------------------------------

# 1.1 load_state function
#      - standardize Sexo and AgeGroup
#      - create age bins
# 1.2 create variables for balance table
# 1.3 aggregate to property level
# 1.4 high-volume suppliers (fixed and varying)
# 1.5 aggregate to municipal_trans level


# Function to clean and merge the gta data for every state
load_state <- function(state) {
  
  # load files
  main <- read.csv(file.path(GTA_DIR, 
                             paste0(state, "_transactions.csv")))
  age  <- read.csv(file.path(GTA_DIR, 
                             paste0(state, "_transaction_heads_sex_age.csv")))
  
  # filter by purpose
  main <- main %>%
    filter(Purpose %in% c("ABATE", "EXPORTACAO"))
  
  # keep only transactions to slaughterhouses
  main <- main %>%
    filter(!is.na(CompanyName))
  
  # merge with age data
  merged <- main %>%
    left_join(age, by = "TransactionId")
  
  # convert date and extract year
  merged <- merged %>%
    mutate(EmissaoDate = as.Date(EmissaoDate),
           year = as.integer(format(EmissaoDate, "%Y")))
  
  # filter years by state:
  # GO and PA: 2013-2022
  # MT: 2013-2018 (GTA data incomplete from 2019 onwards)
  merged <- merged %>%
    filter(
      year >= 2013,
      case_when(
        toupper(state) == "MT" ~ year <= 2018,
        TRUE                   ~ year <= 2022
      )
    )
  
  # add state column
  merged <- merged %>%
    mutate(state = toupper(state))
  
  return(merged)
}

# 1.1 Load the three states ----------------------------------------------------
go <- load_state("go")
mt <- load_state("mt")
pa <- load_state("pa")

# check AgeGroup and Sexo categories by state
cat("=== GO ===\n")
cat("AgeGroup:\n"); print(sort(unique(go$AgeGroup)))
cat("Sexo:\n"); print(sort(unique(go$Sexo)))

cat("\n=== MT ===\n")
cat("AgeGroup:\n"); print(sort(unique(mt$AgeGroup)))
cat("Sexo:\n"); print(sort(unique(mt$Sexo)))

cat("\n=== PA ===\n")
cat("AgeGroup:\n"); print(sort(unique(pa$AgeGroup)))
cat("Sexo:\n"); print(sort(unique(pa$Sexo)))

# standardize Sexo across all states
go <- go %>%
  mutate(Sexo = case_when(
    toupper(iconv(Sexo, to = "ASCII//TRANSLIT")) %in% c("F", "FEMEA") ~ "F",
    toupper(iconv(Sexo, to = "ASCII//TRANSLIT")) %in% c("M", "MACHO") ~ "M",
    TRUE ~ NA_character_
  ))

mt <- mt %>%
  mutate(Sexo = case_when(
    toupper(iconv(Sexo, to = "ASCII//TRANSLIT")) %in% c("F", "FEMEA") ~ "F",
    toupper(iconv(Sexo, to = "ASCII//TRANSLIT")) %in% c("M", "MACHO") ~ "M",
    TRUE ~ NA_character_
  ))

pa <- pa %>%
  mutate(Sexo = case_when(
    toupper(iconv(Sexo, to = "ASCII//TRANSLIT")) %in% c("F", "FEMEA") ~ "F",
    toupper(iconv(Sexo, to = "ASCII//TRANSLIT")) %in% c("M", "MACHO") ~ "M",
    TRUE ~ NA_character_
  ))

# check results
cat("GO:", sort(unique(go$Sexo)), "\n")
cat("MT:", sort(unique(mt$Sexo)), "\n")
cat("PA:", sort(unique(pa$Sexo)), "\n")


# check frequency of non-standard categories
pa %>%
  filter(AgeGroup %in% c("0 A 2 MESES", "3 A 8 MESES", "9 A 12 MESES", 
                         "12 MESES", "12 A 24 MESES", "6 MESES OU MAIS")) %>%
  count(AgeGroup, sort = TRUE)

mt %>%
  filter(AgeGroup == "5 A 12 MESES") %>%
  count(AgeGroup)

# Standardize AgeGroup across all states
# MT: "5 A 12 MESES" (17 obs) is a typo for "0 A 12 MESES"
mt <- mt %>%
  mutate(AgeGroup = case_when(
    AgeGroup == "5 A 12 MESES" ~ "0 A 12 MESES",
    TRUE ~ AgeGroup
  ))

# PA has more granular age categories that need to be mapped to standard bins:
# "0 A 2 MESES" (33 obs), "3 A 8 MESES" (328 obs), "9 A 12 MESES" (765 obs), 
# "12 MESES" (113 obs) → all fall within "0 A 12 MESES"
# "12 A 24 MESES" (388 obs) → mapped to "13 A 24 MESES" (same bin, different start point)
# "6 MESES OU MAIS" (1 obs) → mapped to "36 MESES OU MAIS" (likely a typo)
pa <- pa %>%
  mutate(AgeGroup = case_when(
    AgeGroup %in% c("0 A 2 MESES", "3 A 8 MESES", 
                    "9 A 12 MESES", "12 MESES")    ~ "0 A 12 MESES",
    AgeGroup == "12 A 24 MESES"                    ~ "13 A 24 MESES",
    AgeGroup == "6 MESES OU MAIS"                  ~ "36 MESES OU MAIS",
    TRUE                                           ~ AgeGroup
  ))

# check results
cat("GO:\n"); print(sort(unique(go$AgeGroup)))
cat("MT:\n"); print(sort(unique(mt$AgeGroup)))
cat("PA:\n"); print(sort(unique(pa$AgeGroup)))

# stack all states
gta <- bind_rows(go, mt, pa)

# remove transactions with missing sellerMunCode
gta <- gta %>%
  filter(!is.na(sellerMunCode))

# check result
glimpse(gta)
nrow(gta)

# check
gta %>% count(year, sort = FALSE)

rm(go,mt,pa)


# 1.2 Creating variables for balance table of municipalities -------------------

# 1.2.1 - Distance to major plants

# identify major plants by total volume purchased up to 2014 (pre-shock baseline)
major_plants <- gta %>%
  filter(year <= 2014) %>%
  group_by(CompanyCnpjId, buyerMunCode, CompanyName) %>%
  summarise(vol_total = sum(Heads, na.rm = TRUE), .groups = "drop") %>%
  ungroup() %>%
  mutate(rank = ntile(vol_total, 20)) %>%
  filter(rank == 20)

# check
nrow(major_plants)
print(major_plants %>% arrange(desc(vol_total)))


# distance from each seller municipality to nearest major plant
# using all transactions to any buyer in a major plant municipality
dist_major_plants <- gta %>%
  filter(buyerMunCode %in% major_plants$buyerMunCode) %>%
  group_by(sellerMunCode) %>%
  summarise(dist_min_major_plant = min(MunicipalCentroidDistanceKm,
                                       na.rm = TRUE),
            .groups = "drop")

# check how many panel municipalities are still missing
gta %>%
  distinct(sellerMunCode) %>%
  left_join(dist_major_plants, by = "sellerMunCode") %>%
  summarise(n_missing = sum(is.na(dist_min_major_plant)))


# identify the 14 municipalities missing distance to major plant
missing_dist <- gta %>%
  distinct(sellerMunCode, sellerMun, sellerState) %>%
  left_join(dist_major_plants, by = "sellerMunCode") %>%
  filter(is.na(dist_min_major_plant))

print(missing_dist)
# 13 municipalities in the panel have no recorded transactions with buyers located
# in the same municipality as a major plant, and will have NA for dist_min_major_plant.
# These are remote municipalities in Pará, mostly in the Marajó island region and
# lower Amazon: Mojui dos Campos, Jacareacanga, Curua, Juruti, Obidos, Melgaco,
# Gurupa, Breves, Afua, Bagre, Faro, Anajas, and Cameta.
rm(missing_dist, major_plants)

# 1.2.2 - Mutually exclusive age bins for male cattle
gta <- gta %>%
  mutate(
    # mutually exclusive bins
    head_0_12_male   = if_else(Sexo == "M" & AgeGroup == "0 A 12 MESES",   
                               Heads, 0L),
    head_13_24_male  = if_else(Sexo == "M" & AgeGroup == "13 A 24 MESES",  
                               Heads, 0L),
    head_25_36_male  = if_else(Sexo == "M" & AgeGroup == "25 A 36 MESES",  
                               Heads, 0L),
    head_36plus_male = if_else(Sexo == "M" & AgeGroup == "36 MESES OU MAIS", 
                               Heads, 0L),
    
    # cumulative bins (keeping for consistency with previous analysis)
    head_u24_male = head_0_12_male + head_13_24_male,
    head_u36_male = head_0_12_male + head_13_24_male + head_25_36_male,
    
    # total male
    head_male = if_else(Sexo == "M", Heads, 0L)
  )

# check
gta %>%
  summarise(across(c(head_0_12_male, head_13_24_male, 
                     head_25_36_male, head_36plus_male,
                     head_u24_male, head_u36_male, head_male), sum))


# check transactions with missing age/sex information
gta %>%
  filter(is.na(Heads)) %>%
  glimpse()


# check if these TransactionIds exist in the original age files
go_age_raw  <- read.csv(file.path(GTA_DIR, "go_transaction_heads_sex_age.csv"))
mt_age_raw  <- read.csv(file.path(GTA_DIR, "mt_transaction_heads_sex_age.csv"))
pa_age_raw  <- read.csv(file.path(GTA_DIR, "pa_transaction_heads_sex_age.csv"))

# get the missing TransactionIds
missing_ids <- gta %>%
  filter(is.na(Heads)) %>%
  pull(TransactionId)

# check if they exist in any age file
cat("Found in GO age file:", sum(missing_ids %in% go_age_raw$TransactionId),
    "\n")
cat("Found in MT age file:", sum(missing_ids %in% mt_age_raw$TransactionId),
    "\n")
cat("Found in PA age file:", sum(missing_ids %in% pa_age_raw$TransactionId),
    "\n")

# remove transactions with no age/sex information
# confirmed these TransactionIds do not exist in any age file - not a merge issue
gta <- gta %>%
  filter(!is.na(Heads))

# confirm
cat("Rows remaining:", nrow(gta), "\n")
cat("NAs in Heads:", sum(is.na(gta$Heads)), "\n")

# also clean up the raw age files from memory
rm(go_age_raw, mt_age_raw, pa_age_raw, missing_ids)


cat("NAs in Heads:", sum(is.na(gta$Heads)), "\n")
cat("NAs in Sexo:", sum(is.na(gta$Sexo)), "\n")
cat("NAs in AgeGroup:", sum(is.na(gta$AgeGroup)), "\n")


gta %>%
  filter(is.na(Sexo))

# remove 1 transaction with missing Sexo (data entry error -
# has AgeGroup but no Sexo)
gta <- gta %>%
  filter(!is.na(Sexo))

# confirm no more NAs in key variables
cat("NAs in Heads:", sum(is.na(gta$Heads)), "\n")
cat("NAs in Sexo:", sum(is.na(gta$Sexo)), "\n")
cat("NAs in AgeGroup:", sum(is.na(gta$AgeGroup)), "\n")


# 1.3 Creating Property final --------------------------------------------------

# aggregate to property level (sellerSICARId x CompanyCnpjId x year)
property_final <- gta %>%
  group_by(sellerSICARId, sellerMunCode, CompanyCnpjId, CompanyName, year) %>%
  summarise(
    head_tot         = sum(Heads, na.rm = TRUE),
    head_male        = sum(head_male, na.rm = TRUE),
    head_0_12_male   = sum(head_0_12_male, na.rm = TRUE),
    head_13_24_male  = sum(head_13_24_male, na.rm = TRUE),
    head_25_36_male  = sum(head_25_36_male, na.rm = TRUE),
    head_36plus_male = sum(head_36plus_male, na.rm = TRUE),
    head_u24_male    = sum(head_u24_male, na.rm = TRUE),
    head_u36_male    = sum(head_u36_male, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    pct_u24 = if_else(head_male == 0, 0, head_u24_male / head_male),
    pct_u36 = if_else(head_male == 0, 0, head_u36_male / head_male),
    pct_0_12 = if_else(head_male == 0, 0, head_0_12_male / head_male),
    pct_13_24 = if_else(head_male == 0, 0, head_13_24_male / head_male),
    pct_25_36 = if_else(head_male == 0, 0, head_25_36_male / head_male),
    pct_36plus = if_else(head_male == 0, 0, head_36plus_male / head_male)
  )

# check
glimpse(property_final)
nrow(property_final)

# add state variable
property_final <- property_final %>%
  mutate(
    state = substr(as.character(sellerMunCode), 1, 2),
    state = case_when(
      state == "15" ~ "PA",
      state == "51" ~ "MT",
      state == "52" ~ "GO",
      TRUE ~ NA_character_
    )
  )

# check - should only have PA, MT, GO
property_final %>% count(state)

# 1.4 Analyzing high-volume properties -----------------------------------------

# create seller key
property_final <- property_final %>%
  mutate(seller_key = paste0(sellerSICARId, "_", sellerMunCode))

# calculate total heads per seller per year
seller_totals <- property_final %>%
  group_by(state, year, seller_key) %>%
  summarise(total_head_year = sum(head_tot, na.rm = TRUE), .groups = "drop")

# Calculate threshold at 95th percentile by state using 2013 as baseline

# OPTION 1: fixed group - high-volume suppliers identified in 2013 only
thresholds <- seller_totals %>%
  filter(year == 2013) %>%
  group_by(state) %>%
  summarise(threshold = quantile(total_head_year, 0.95, na.rm = TRUE),
            .groups = "drop")

# fixed set of high-volume sellers in 2013
highvol_fixed <- seller_totals %>%
  filter(year == 2013) %>%
  left_join(thresholds, by = "state") %>%
  filter(total_head_year >= threshold) %>%
  distinct(seller_key) %>%
  mutate(high_volume_fixed = 1)

# OPTION 2: fixed threshold, but group varies by year
seller_highvol_varying <- seller_totals %>%
  left_join(thresholds, by = "state") %>%
  mutate(high_volume_varying = if_else(total_head_year >= threshold, 1, 0))

# check
cat("N high-volume sellers in 2013 (fixed):", nrow(highvol_fixed), "\n")
seller_highvol_varying %>% 
  group_by(year) %>% 
  summarise(n_highvol = sum(high_volume_varying), .groups = "drop")


# add both high-volume indicators to property_final
property_final <- property_final %>%
  # option 1: fixed group
  left_join(highvol_fixed, by = "seller_key") %>%
  mutate(high_volume_fixed = if_else(is.na(high_volume_fixed), 
                                     0, high_volume_fixed)) %>%
  # option 2: varying group
  left_join(seller_highvol_varying %>% select(seller_key, year, 
                                              high_volume_varying),
            by = c("seller_key", "year")) %>%
  mutate(high_volume_varying = if_else(is.na(high_volume_varying), 0, 
                                       high_volume_varying))

# check
property_final %>% count(high_volume_fixed, high_volume_varying)


# summary table by state and year
hv_table <- seller_highvol_varying %>%
  group_by(state, year) %>%
  summarise(n_varying = sum(high_volume_varying), .groups = "drop") %>%
  left_join(
    seller_totals %>%
      filter(year == 2013) %>%
      left_join(highvol_fixed, by = "seller_key") %>%
      mutate(high_volume_fixed = if_else(is.na(high_volume_fixed), 0, 
                                         high_volume_fixed)) %>%
      group_by(state) %>%
      summarise(n_fixed = sum(high_volume_fixed), .groups = "drop"),
    by = "state"
  )

print(hv_table)
print(hv_table, n = 27)


# 1.5 Creating Municipality transactions data ----------------------------------

# aggregate property_final to municipality x slaughterhouse x year
# aggregate to municipality x slaughterhouse x year
# including ExporterMunicipalCode and distance directly from gta

# NOTE: within a single summarise() block, dplyr allows later expressions to
# reference earlier ones. This means that once head_tot is redefined as
# sum(head_tot), all subsequent references to head_tot use the aggregated
# scalar value, not the original row-level values from property_final.
# To avoid this, all _hv_fixed and _hv_varying variables (which depend on
# the original row-level values) must be computed BEFORE the base totals
# (head_tot, head_male, etc.) are redefined.

municipal_trans <- property_final %>%
  left_join(
    gta %>%
      group_by(sellerMunCode, CompanyCnpjId, year) %>%
      summarise(
        ExporterMunicipalCode       = max(buyerMunCode),
        MunicipalCentroidDistanceKm = mean(MunicipalCentroidDistanceKm,
                                           na.rm = TRUE),
        .groups = "drop"
      ),
    by = c("sellerMunCode", "CompanyCnpjId", "year")
  ) %>%
  group_by(sellerMunCode, CompanyCnpjId, CompanyName, year, state,
           ExporterMunicipalCode, MunicipalCentroidDistanceKm) %>%
  summarise(
    # high-volume fixed: computed FIRST, before head_tot is redefined 
    # ifelse uses the original row-level head_tot from property_final
    head_tot_hv_fixed         = sum(ifelse(high_volume_fixed == 1,
                                           head_tot, 0),        na.rm = TRUE),
    head_male_hv_fixed        = sum(ifelse(high_volume_fixed == 1,
                                           head_male, 0),       na.rm = TRUE),
    head_0_12_male_hv_fixed   = sum(ifelse(high_volume_fixed == 1,
                                           head_0_12_male, 0),  na.rm = TRUE),
    head_13_24_male_hv_fixed  = sum(ifelse(high_volume_fixed == 1,
                                           head_13_24_male, 0), na.rm = TRUE),
    head_25_36_male_hv_fixed  = sum(ifelse(high_volume_fixed == 1,
                                           head_25_36_male, 0), na.rm = TRUE),
    head_36plus_male_hv_fixed = sum(ifelse(high_volume_fixed == 1,
                                           head_36plus_male, 0),na.rm = TRUE),
    head_u24_male_hv_fixed    = sum(ifelse(high_volume_fixed == 1,
                                           head_u24_male, 0),   na.rm = TRUE),
    head_u36_male_hv_fixed    = sum(ifelse(high_volume_fixed == 1,
                                           head_u36_male, 0),   na.rm = TRUE),
    
    # high-volume varying: computed FIRST, before head_tot is redefined
    head_tot_hv_varying         = sum(ifelse(high_volume_varying == 1,
                                             head_tot, 0),        na.rm = TRUE),
    head_male_hv_varying        = sum(ifelse(high_volume_varying == 1,
                                             head_male, 0),       na.rm = TRUE),
    head_0_12_male_hv_varying   = sum(ifelse(high_volume_varying == 1,
                                             head_0_12_male, 0),  na.rm = TRUE),
    head_13_24_male_hv_varying  = sum(ifelse(high_volume_varying == 1,
                                             head_13_24_male, 0), na.rm = TRUE),
    head_25_36_male_hv_varying  = sum(ifelse(high_volume_varying == 1,
                                             head_25_36_male, 0), na.rm = TRUE),
    head_36plus_male_hv_varying = sum(ifelse(high_volume_varying == 1,
                                             head_36plus_male, 0),na.rm = TRUE),
    head_u24_male_hv_varying    = sum(ifelse(high_volume_varying == 1,
                                             head_u24_male, 0),   na.rm = TRUE),
    head_u36_male_hv_varying    = sum(ifelse(high_volume_varying == 1,
                                             head_u36_male, 0),   na.rm = TRUE),
    
    # counts of high-volume sellers per municipality-slaughterhouse-year 
    n_high_volume_fixed   = sum(high_volume_fixed,   na.rm = TRUE),
    n_high_volume_varying = sum(high_volume_varying, na.rm = TRUE),
    
    # base totals: computed LAST, after all _hv_ variables are done
    # redefined here as aggregated scalars; safe because no subsequent
    # expression in this block references these as row-level values
    head_tot         = sum(head_tot,         na.rm = TRUE),
    head_male        = sum(head_male,        na.rm = TRUE),
    head_0_12_male   = sum(head_0_12_male,   na.rm = TRUE),
    head_13_24_male  = sum(head_13_24_male,  na.rm = TRUE),
    head_25_36_male  = sum(head_25_36_male,  na.rm = TRUE),
    head_36plus_male = sum(head_36plus_male, na.rm = TRUE),
    head_u24_male    = sum(head_u24_male,    na.rm = TRUE),
    head_u36_male    = sum(head_u36_male,    na.rm = TRUE),
    .groups = "drop"
  )

# verify the fix: head_tot_hv_fixed should now match the direct sum
# from property_final filtered to high_volume_fixed == 1 (should be 44,256,395)
property_final %>%
  filter(high_volume_fixed == 1) %>%
  summarise(check_sum = sum(head_tot, na.rm = TRUE))

municipal_trans %>%
  summarise(check_sum = sum(head_tot_hv_fixed, na.rm = TRUE))

# check
glimpse(municipal_trans)
nrow(municipal_trans)


# SECTION 2: EXPORT DATA -------------------------------------------------------
# - annual beef exports to China (MDIC)
# - SIF codes
# - slaughterhouse approvals for China
# - merge all export info into municipal_trans


# 2.1 Annual beef exports to China (MDIC) --------------------------------------
beef_export_annual <- read.csv(file.path(DATA_DIR, 
        "mdic/mdic_bovine_export_volume_to_china_per_product_per_year.csv"))

# remove non-meat products (leather, fat, antibodies, bovine pericardium)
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

annual_exports <- beef_export_annual %>%
  filter(!(CO_NCM %in% matches)) %>%
  group_by(CO_ANO) %>%
  summarise(export_kg = sum(kg_liquido), .groups = "drop") %>%
  rename(year = CO_ANO)

rm(beef_export_annual, matches)

# 2.2 SIF codes ----------------------------------------------------------------
municipal_trans_muni <- read.csv(file.path(DATA_DIR,
"municipal_datasets/slaughterhouse_exposure/trans_heads_per_company_per_municipality.csv"))

slaughterhouse_sif <- municipal_trans_muni %>%
  group_by(CompanyCpfCnpjId, Year) %>%
  summarise(Sif = first(SifCode), .groups = "drop") %>%
  rename(CompanyCnpjId = CompanyCpfCnpjId)

# create SIF binary indicator
slaughterhouse_sif <- slaughterhouse_sif %>%
  mutate(SIF_binary = ifelse(is.na(Sif) | Sif %in% c(-1, 0), 0, 1))

rm(municipal_trans_muni)

# 2.3 Slaughterhouse approvals for China ---------------------------------------
export_approval_list <- read_excel(file.path(DATA_DIR,
    "Relation _ slaughterhouses _ enabled_adj.xlsx")) %>%
  mutate(MunicipalCode = as.integer(MunicipalCode))

# create annual approval indicator (cumulative - once approved, stays approved)
approval_annual <- export_approval_list %>%
  crossing(year = 2015:2022) %>%
  mutate(approved = ifelse(Year_Qualification <= year, 1, 0)) %>%
  select(SIF, year, approved)

# total approved per year
approval_count <- approval_annual %>%
  group_by(year) %>%
  summarise(total_approved = sum(approved, na.rm = TRUE), .groups = "drop")

# create ever approved dummy to construct "predicted baseline exposure"
ever_approved_sif <- approval_annual %>%
  group_by(SIF) %>%
  summarise(ever_approved = as.integer(any(approved == 1)), .groups = "drop")

# merge with annual exports and calculate average volume per approved plant
approval_annual <- approval_annual %>%
  left_join(approval_count, by = "year") %>%
  left_join(annual_exports, by = "year") %>%
  left_join(ever_approved_sif, by = "SIF") %>%
  mutate(export_vol_avg = export_kg / total_approved * approved)

rm(export_approval_list, approval_count, ever_approved_sif, annual_exports)



# 2.4 Merge export info into municipal_trans -----------------------------------

# rename and merge SIF codes
municipal_trans <- municipal_trans %>%
  rename(MunicipalCode = sellerMunCode) %>%
  left_join(slaughterhouse_sif %>% rename(year = Year),
            by = c("CompanyCnpjId", "year")) %>%
  rename(SIF = Sif)

cat("NAs in SIF after first merge:", sum(is.na(municipal_trans$SIF)), "\n")


# correct inconsistent SIFs - same company may have valid SIF in some years
# and invalid in others; use ExporterMunicipalCode as additional key
valid_sif <- municipal_trans %>%
  filter(!(SIF %in% c(-1, 0)) & !is.na(SIF)) %>%
  group_by(CompanyCnpjId, ExporterMunicipalCode, CompanyName) %>%
  summarise(SIF = first(SIF), .groups = "drop")

potential_corrections <- municipal_trans %>%
  filter(CompanyCnpjId %in% valid_sif$CompanyCnpjId &
           (SIF %in% c(-1, 0) | is.na(SIF))) %>%
  left_join(valid_sif %>% select(CompanyCnpjId, ExporterMunicipalCode, SIF),
            by = c("CompanyCnpjId", "ExporterMunicipalCode"),
            suffix = c("", "_valid")) %>%
  mutate(SIF = ifelse(is.na(SIF_valid), SIF, SIF_valid)) %>%
  select(-SIF_valid)

municipal_trans <- municipal_trans %>%
  rows_update(potential_corrections,
              by = c("MunicipalCode", "CompanyCnpjId", "year", "CompanyName",
                     "ExporterMunicipalCode"))

cat("NAs in SIF after correction:", sum(is.na(municipal_trans$SIF)), "\n")

rm(valid_sif, potential_corrections)

# merge approval info
municipal_trans <- municipal_trans %>%
  left_join(approval_annual %>% select(SIF, year, approved, export_vol_avg, 
                                       ever_approved),
            by = c("SIF", "year")) %>%
  mutate(
    SIF_binary     = coalesce(SIF_binary, 0),
    approved       = coalesce(approved, 0),
    ever_approved  = coalesce(ever_approved, 0L),
    export_vol_avg = coalesce(export_vol_avg, 0)
  )

# check
cat("NAs in approved:", sum(is.na(municipal_trans$approved)), "\n")
cat("Rows with approved == 1:", sum(municipal_trans$approved == 1), "\n")
cat("Total rows:", nrow(municipal_trans), "\n")

rm(approval_annual)

# Creating variable for alternative definition of exposure
municipal_trans <- municipal_trans %>%
  mutate(
volume_estimated = ifelse(is.na(export_vol_avg), 0, export_vol_avg)
)


# 2.5 Creating indicators to municipalities very close/far to approved SIFs ----

# Step 1: Load and combine shapefiles from all three states
para_mun <- st_read("Data/shapefiles/PA_Municipios_2025/PA_Municipios_2025.shp")
mt_mun   <- st_read("Data/shapefiles/MT_Municipios_2025/MT_Municipios_2025.shp")
go_mun   <- st_read("Data/shapefiles/GO_Municipios_2025/GO_Municipios_2025.shp")

all_mun <- bind_rows(para_mun, mt_mun, go_mun)


# Step 2: Extract centroids
all_centroids <- all_mun %>%
  st_centroid() %>%
  mutate(
    lon = st_coordinates(.)[, 1],
    lat = st_coordinates(.)[, 2]
  ) %>%
  st_drop_geometry() %>%
  select(CD_MUN, lon, lat) %>%
  mutate(CD_MUN = as.numeric(CD_MUN))

# saving all centroids for maps
save(all_centroids, file = file.path(output_DIR, "all_centroids.Rdata"))

#saving shapefiles infor for maps
save(all_mun, file = file.path(output_DIR, "all_mun_shapes.Rdata"))

# Step 3: Get municipality codes for approved CNPJs

approved_sifs <- municipal_trans %>%
  filter(approved == 1) %>%
  pull(SIF) %>%
  unique()

approved_cnpjs <- slaughterhouse_sif %>%
  filter(Sif %in% approved_sifs) %>%
  pull(CompanyCnpjId) %>%
  unique()

approved_slaughter_muns <- gta %>%
  filter(CompanyCnpjId %in% approved_cnpjs) %>%
  select(buyerMunCode) %>%
  distinct() %>%
  pull(buyerMunCode)

# Step 4: Get coordinates of approved slaughterhouse municipalities
slaughter_coords <- all_centroids %>%
  filter(CD_MUN %in% approved_slaughter_muns)


sample_muns <- unique(municipal_trans$MunicipalCode)

sample_centroids <- all_centroids %>%
  filter(CD_MUN %in% sample_muns)

# Check coverage
cat("Sample municipalities found in shapefiles:",
    nrow(sample_centroids), "of", length(sample_muns), "\n")

mun_min_dist <- sample_centroids %>%
  rowwise() %>%
  mutate(
    min_dist_slaughter_km = min(
      distHaversine(
        c(lon, lat),
        as.matrix(slaughter_coords[, c("lon", "lat")])
      )
    ) / 1000
  ) %>%
  ungroup()

# Step 6: Create indicators
mun_proximity_indicators <- mun_min_dist %>%
  select(CD_MUN, min_dist_slaughter_km) %>%
  mutate(
    very_close_approved = as.integer(min_dist_slaughter_km <= 50),
    very_far_approved   = as.integer(min_dist_slaughter_km >= 300)
  )

head(mun_proximity_indicators)

# Overall counts
mun_proximity_indicators %>%
  summarise(
    very_close = sum(very_close_approved),
    very_far   = sum(very_far_approved),
    neither    = sum(very_close_approved == 0 & very_far_approved == 0)
  )

rm(para_mun, mt_mun, go_mun, all_mun, all_centroids, 
   sample_centroids, sample_muns, slaughter_coords, 
   approved_slaughter_muns, mun_min_dist, slaughterhouse_sif)

# SECTION 3: LAND USE (MapBiomas) ----------------------------------------------

# 3.1 Forest, pasture and crop cover -------------------------------------------
municipal_mapbiomas <- read.csv(file.path(DATA_DIR,
    "municipal_datasets/mapbiomas/mapbiomas_collection9_coverage_stats.csv"))

# keep only agriculture and forest categories (excluding forest plantations)
municipal_mapbiomas <- municipal_mapbiomas %>%
  filter((class_level_1 == "3. Farming" | 
            class_level_1 == "1. Forest" |
            class_level_1 == "2. Non Forest Natural Formation") &
           class_level_2 != "3.3. Forest Plantation" &
           class_level_3 != "2.4. Rocky Outcrop") %>%
  rename(MunicipalCode = geocode)

# reshape to long format
municipal_mapbiomas <- reshape(data = municipal_mapbiomas,
                               idvar = "temp",
                               varying = 13:51,
                               sep = "",
                               timevar = "year",
                               times = c(seq(1985, 2022)),
                               direction = "long")

# create separate datasets for each land use category
municipal_mapbiomas_forest <- municipal_mapbiomas %>%
  filter(class_level_1 == "1. Forest") %>%
  group_by(MunicipalCode, year) %>%
  summarise(forest = sum(X), .groups = "drop")

# native vegetation = forest + non-forest natural formation (relevant for Cerrado)
municipal_mapbiomas_native <- municipal_mapbiomas %>%
  filter(class_level_1 %in% c("1. Forest", "2. Non Forest Natural Formation")) %>%
  group_by(MunicipalCode, year) %>%
  summarise(native_veg = sum(X), .groups = "drop")

municipal_mapbiomas_pasture <- municipal_mapbiomas %>%
  filter(class_level_2 == "3.1. Pasture") %>%
  group_by(MunicipalCode, year) %>%
  summarise(pasture = sum(X), .groups = "drop")

# crop = temporary + perennial agriculture (soy cannot be separated in MapBiomas col. 9)
municipal_mapbiomas_crop <- municipal_mapbiomas %>%
  filter(class_level_2 == "3.2. Agriculture") %>%
  group_by(MunicipalCode, year) %>%
  summarise(crop = sum(X), .groups = "drop")

# 3.2 Biome data --------------------------------------------------------------
municipal_biome <- read.csv(file.path(DATA_DIR,
                          "municipal_datasets/municipality_biome_legalam.csv"), 
                            sep = ";")

municipal_biome <- reshape(data = municipal_biome,
                           idvar = "MunicipalCode",
                           v.names = c("BiomeHa", "Pct_of_Mun_in_Biome"),
                           timevar = "Biome",
                           direction = "wide")

# legal amazon dummy
municipal_biome <- municipal_biome %>%
  mutate(legal_amazon = ifelse(Pct_of_Mun_in_LegalAm > 0, 1, 0)) %>%
  select(legal_amazon, Pct_of_Mun_in_LegalAm, TotalMunicipalAreaHa, MunicipalCode)

# merge land use categories with biome data
municipal_land <- municipal_mapbiomas_forest %>%
  left_join(municipal_mapbiomas_native,  by = c("MunicipalCode", "year")) %>%
  left_join(municipal_mapbiomas_crop,    by = c("MunicipalCode", "year")) %>%
  left_join(municipal_mapbiomas_pasture, by = c("MunicipalCode", "year")) %>%
  left_join(municipal_biome,             by = "MunicipalCode")

# calculate shares
municipal_land <- municipal_land %>%
  mutate(
    pct_forest     = forest     / TotalMunicipalAreaHa,
    pct_native_veg = native_veg / TotalMunicipalAreaHa,
    pct_pasture    = pasture    / TotalMunicipalAreaHa,
    pct_crop       = crop       / TotalMunicipalAreaHa
  )

rm(municipal_mapbiomas, municipal_mapbiomas_forest, municipal_mapbiomas_native,
   municipal_mapbiomas_crop, municipal_mapbiomas_pasture, municipal_biome)

# 3.3 MapBiomas transitions (deforestation) -----------------------------------
municipal_mapbiomas_transitions <- read.csv(file.path(DATA_DIR,
    "municipal_datasets/mapbiomas/mapbiomas_collection9_transition_stats.csv"))

# keep only panel states (GO, MT, PA)
municipal_mapbiomas_transitions <- municipal_mapbiomas_transitions %>%
  filter(state %in% c("Mato Grosso", "Pará", "Goiás")) %>%
  select(state:X2022_2023) %>%
  rename(MunicipalCode = geocode)

# reshape to long format
municipal_mapbiomas_transitions <- reshape(data = municipal_mapbiomas_transitions,
                                           idvar = "temp",
                                           varying = 16:53,
                                           sep = "",
                                           timevar = "year",
                                           times = c(seq(1985, 2022)),
                                           direction = "long")

# extract start year from year variable
municipal_mapbiomas_transitions <- municipal_mapbiomas_transitions %>%
  mutate(year = as.numeric(map_chr(str_split(year, "_"), 1)))

# deforestation: conversion of forest only (Amazon-focused definition)
municipal_mapbiomas_deforest <- municipal_mapbiomas_transitions %>%
  filter(class_level_1_from == "1. Forest" & 
           class_level_1_to != "1. Forest") %>%
  group_by(MunicipalCode, year) %>%
  summarise(deforest_forest_ha = sum(X), .groups = "drop")

# deforestation: conversion of any native vegetation 
# (broader definition, relevant for Cerrado)
municipal_mapbiomas_deforest_native <- municipal_mapbiomas_transitions %>%
  filter(class_level_1_from %in% c("1. Forest", 
                                   "2. Non Forest Natural Formation") &
           class_level_1_to %in% c("3. Farming", 
                                   "4. Non vegetated area")) %>%
  group_by(MunicipalCode, year) %>%
  summarise(deforest_native_ha = sum(X), .groups = "drop")

# forest to pasture
municipal_mapbiomas_deforest_pasture <- municipal_mapbiomas_transitions %>%
  filter(class_level_1_from == "1. Forest" & 
           class_level_2_to == "3.1. Pasture") %>%
  group_by(MunicipalCode, year) %>%
  summarise(deforest_past_ha = sum(X), .groups = "drop")

# forest to crop
municipal_mapbiomas_deforest_crop <- municipal_mapbiomas_transitions %>%
  filter(class_level_1_from == "1. Forest" & 
           class_level_2_to == "3.2. Agriculture") %>%
  group_by(MunicipalCode, year) %>%
  summarise(deforest_crop_ha = sum(X), .groups = "drop")

# any land to crop (pasture to crop conversion)
municipal_mapbiomas_to_crop <- municipal_mapbiomas_transitions %>%
  filter(class_level_2_from != "3.2. Agriculture" & 
           class_level_2_to == "3.2. Agriculture") %>%
  group_by(MunicipalCode, year) %>%
  summarise(to_crop_ha = sum(X), .groups = "drop")

# pasture to crop specifically
municipal_mapbiomas_pasture_crop <- municipal_mapbiomas_transitions %>%
  filter(class_level_2_from == "3.1. Pasture" & 
           class_level_2_to == "3.2. Agriculture") %>%
  group_by(MunicipalCode, year) %>%
  summarise(pasture_crop_ha = sum(X), .groups = "drop")

# merge all transition variables
municipal_transitions <- municipal_mapbiomas_deforest %>%
  left_join(municipal_mapbiomas_deforest_native,  by = c("MunicipalCode", 
                                                         "year")) %>%
  left_join(municipal_mapbiomas_deforest_pasture, by = c("MunicipalCode", 
                                                         "year")) %>%
  left_join(municipal_mapbiomas_deforest_crop,    by = c("MunicipalCode", 
                                                         "year")) %>%
  left_join(municipal_mapbiomas_to_crop,          by = c("MunicipalCode", 
                                                         "year")) %>%
  left_join(municipal_mapbiomas_pasture_crop,     by = c("MunicipalCode", 
                                                         "year"))

rm(municipal_mapbiomas_transitions, municipal_mapbiomas_deforest,
   municipal_mapbiomas_deforest_native, municipal_mapbiomas_deforest_pasture,
   municipal_mapbiomas_deforest_crop, municipal_mapbiomas_to_crop,
   municipal_mapbiomas_pasture_crop)

# 3.4 Pasture degradation -----------------------------------------------------
municipal_pasture <- bind_rows(
  lapply(2013:2022, function(i) {
    df <- read.csv(file.path(DATA_DIR,
    paste0("municipal_datasets/ufmg_lapig/brasil_pasture_vigor_col9_s100_year=", 
           i, ".csv")))
    df$year <- i
    return(df)
  })
) %>%
  rename(MunicipalCode = geocod_mun) %>%
  mutate(
    area_intermediate = ifelse(classe == "Intermediário", area_past_ha, 0),
    area_severe       = ifelse(classe == "Severa",        area_past_ha, 0)
  ) %>%
  group_by(MunicipalCode, year) %>%
  summarise(
    area_intermediate = sum(area_intermediate),
    area_severe       = sum(area_severe),
    .groups = "drop"
  )

# filter to panel states and years
municipal_land <- municipal_land %>%
  filter(year >= 2013, year <= 2022) %>%
  filter(substr(as.character(MunicipalCode), 1, 2) %in% c("15", "51", "52"))

municipal_transitions <- municipal_transitions %>%
  filter(year >= 2013, year <= 2022)

municipal_pasture <- municipal_pasture %>%
  filter(year >= 2013, year <= 2022) %>%
  filter(substr(as.character(MunicipalCode), 1, 2) %in% c("15", "51", "52"))

# check
cat("municipal_land rows:", nrow(municipal_land), "\n")
cat("municipal_transitions rows:", nrow(municipal_transitions), "\n")
cat("municipal_pasture rows:", nrow(municipal_pasture), "\n")


# SECTION 4: IV CONSTRUCTION (shift-share) -------------------------------------

# - 4.1 company shares
# - 4.2 lagged and baseline shares
# - 4.3 multiply by shocks
# - 4.4 aggregate to municipality-year level

# 4.1: Company shares ----------------------------------------------------------
# Total heads sold by each municipality per year
municipal_head_annual <- municipal_trans %>%
  group_by(MunicipalCode, year) %>%
  summarise(head_tot_mun = sum(head_tot), .groups = "drop")

# Merge back and calculate share
municipal_trans <- municipal_trans %>%
  left_join(municipal_head_annual, by = c("MunicipalCode", "year")) %>%
  mutate(company_share = if_else(head_tot_mun == 0, 0, 
                                 head_tot / head_tot_mun))

rm(municipal_head_annual)

# Verify shares sum to 1 for each municipality-year
share_check <- municipal_trans %>%
  group_by(MunicipalCode, year) %>%
  summarise(sum_shares = sum(company_share), .groups = "drop")

summary(share_check$sum_shares)


# Creating variable for alternative exposure definition
municipal_trans <- municipal_trans %>%
  mutate(share_china_estimated_current = company_share * volume_estimated)

# 4.2 lagged and baseline shares -----------------------------------------------
# Lagged share (t-1)
municipal_trans <- municipal_trans %>%
  arrange(MunicipalCode, CompanyCnpjId, year) %>%
  group_by(MunicipalCode, CompanyCnpjId) %>%
  mutate(company_share_l1 = lag(company_share)) %>%
  ungroup() %>%
  # replace NA with 0 - municipality had no exposure to that slaughterhouse
  # in the previous year
  mutate(company_share_l1 = if_else(is.na(company_share_l1), 0, 
                                    company_share_l1))

# Baseline share fixed at 2014
baseline_share <- municipal_trans %>%
  filter(year == 2014) %>%
  select(MunicipalCode, CompanyCnpjId, baseline_share = company_share)

municipal_trans <- municipal_trans %>%
  left_join(baseline_share, by = c("MunicipalCode", "CompanyCnpjId")) %>%
  # replace NA with 0: municipality had no exposure to that slaughterhouse in 2014
  mutate(baseline_share = if_else(is.na(baseline_share), 0, baseline_share))

# check
summary(municipal_trans$company_share_l1)
summary(municipal_trans$baseline_share)


# 4.3 Construct shift-share instruments ----------------------------------------
municipal_trans <- municipal_trans %>%
  mutate(
    # lagged share IV
    SIF_china_lag      = company_share_l1 * approved,
    # baseline share IV  
    SIF_china_baseline = baseline_share   * approved,
    # treatment
    SIF_china_current = company_share * approved,
    # create predicted exposure measure to map it 
    SIF_china_baseline_ever = baseline_share * ever_approved,
  )

# check
municipal_trans %>%
  filter(approved == 1) %>%
  summarise(
    mean_lag       = mean(SIF_china_lag),
    mean_baseline  = mean(SIF_china_baseline),
    mean_treatment = mean(SIF_china_current),
    mean_ever      = mean(SIF_china_baseline_ever)
  )


# 4.4 Aggregate to municipality-year level -------------------------------------

municipal_trans_annual <- municipal_trans %>%
  group_by(MunicipalCode, year) %>%
  summarise(
    head_tot          = sum(head_tot, na.rm = TRUE),
    head_male         = sum(head_male, na.rm = TRUE),
    head_0_12_male    = sum(head_0_12_male, na.rm = TRUE),
    head_13_24_male   = sum(head_13_24_male, na.rm = TRUE),
    head_25_36_male   = sum(head_25_36_male, na.rm = TRUE),
    head_36plus_male  = sum(head_36plus_male, na.rm = TRUE),
    head_u24_male     = sum(head_u24_male, na.rm = TRUE),
    head_u36_male     = sum(head_u36_male, na.rm = TRUE),
    # high-volume fixed
    head_tot_hv_fixed        = sum(head_tot_hv_fixed, na.rm = TRUE),
    head_male_hv_fixed       = sum(head_male_hv_fixed, na.rm = TRUE),
    head_0_12_male_hv_fixed   = sum(head_0_12_male_hv_fixed, na.rm = TRUE),
    head_13_24_male_hv_fixed  = sum(head_13_24_male_hv_fixed, na.rm = TRUE),
    head_25_36_male_hv_fixed  = sum(head_25_36_male_hv_fixed, na.rm = TRUE),
    head_36plus_male_hv_fixed = sum(head_36plus_male_hv_fixed, na.rm = TRUE),
    head_u24_male_hv_fixed   = sum(head_u24_male_hv_fixed, na.rm = TRUE),
    head_u36_male_hv_fixed   = sum(head_u36_male_hv_fixed, na.rm = TRUE),
    # high-volume varying
    head_tot_hv_varying      = sum(head_tot_hv_varying, na.rm = TRUE),
    head_male_hv_varying     = sum(head_male_hv_varying, na.rm = TRUE),
    head_0_12_male_hv_varying = sum(head_0_12_male_hv_varying, na.rm = TRUE),
    head_13_24_male_hv_varying = sum(head_13_24_male_hv_varying, na.rm = TRUE),
    head_25_36_male_hv_varying = sum(head_25_36_male_hv_varying, na.rm = TRUE),
    head_36plus_male_hv_varying = sum(head_36plus_male_hv_varying, na.rm = TRUE),
    head_u24_male_hv_varying = sum(head_u24_male_hv_varying, na.rm = TRUE),
    head_u36_male_hv_varying = sum(head_u36_male_hv_varying, na.rm = TRUE),
    # instruments
    IV_lag      = sum(SIF_china_lag,      na.rm = TRUE),
    IV_baseline = sum(SIF_china_baseline, na.rm = TRUE),
    # ever-approved baseline exposure
    IV_baseline_ever = sum(SIF_china_baseline_ever, na.rm = TRUE),
    # treatment
    china_exposure_bin = sum(SIF_china_current),
    china_exposure_est = sum(share_china_estimated_current), #1st alternative treatment
    .groups = "drop"
  )

# 2nd alternative treatment
municipal_trans_annual <- municipal_trans_annual %>%
  mutate(china_binary = as.integer(china_exposure_est > 0))

# check
glimpse(municipal_trans_annual)
nrow(municipal_trans_annual)

# check IV variation
cat("Municipalities with IV_lag > 0:", 
    municipal_trans_annual %>% filter(IV_lag > 0) %>% 
      distinct(MunicipalCode) %>% nrow(), "\n")

cat("Municipalities with IV_baseline > 0:", 
    municipal_trans_annual %>% filter(IV_baseline > 0) %>% 
      distinct(MunicipalCode) %>% nrow(), "\n")

summary(municipal_trans_annual$IV_lag)
summary(municipal_trans_annual$IV_baseline)
summary(municipal_trans_annual$china_exposure_bin)


# SECTION 5: MUNICIPAL PANEL ---------------------------------------------------

# - calculate percentages at municipality level (age shares, high-volume shares)
# - merge municipal_trans_annual with land use, transitions, and pasture data
# - add baseline balance variables (dist_major_plants, major_meatpackers, 
# herd size)
# - add outcome variables (deforestation rates, pasture shares, etc.)
# - apply final filters (panel states, years, MT 2019 exclusion)
# - save municipal_main

# 5.1 Calculate percentages at municipality level ------------------------------
municipal_trans_annual <- municipal_trans_annual %>%
  mutate(
    # age shares
    pct_u24    = if_else(head_male == 0, 0, head_u24_male    / head_male),
    pct_u36    = if_else(head_male == 0, 0, head_u36_male    / head_male),
    pct_0_12   = if_else(head_male == 0, 0, head_0_12_male   / head_male),
    pct_13_24  = if_else(head_male == 0, 0, head_13_24_male  / head_male),
    pct_25_36  = if_else(head_male == 0, 0, head_25_36_male  / head_male),
    pct_36plus = if_else(head_male == 0, 0, head_36plus_male / head_male),
    # high-volume fixed
    pct_u24_hv_fixed  = if_else(head_male_hv_fixed == 0, 0, 
                                head_u24_male_hv_fixed / head_male_hv_fixed),
    pct_u36_hv_fixed  = if_else(head_male_hv_fixed == 0, 0, 
                                head_u36_male_hv_fixed / head_male_hv_fixed),
    pct_0_12_hv_fixed   = if_else(head_male_hv_fixed == 0, 0,
                              head_0_12_male_hv_fixed   / head_male_hv_fixed),
    pct_13_24_hv_fixed  = if_else(head_male_hv_fixed == 0, 0,
                              head_13_24_male_hv_fixed  / head_male_hv_fixed),
    pct_25_36_hv_fixed  = if_else(head_male_hv_fixed == 0, 0,
                              head_25_36_male_hv_fixed  / head_male_hv_fixed),
    pct_36plus_hv_fixed = if_else(head_male_hv_fixed == 0, 0,
                              head_36plus_male_hv_fixed / head_male_hv_fixed),
    # high-volume varying
    pct_u24_hv_varying = if_else(head_male_hv_varying == 0, 0, 
                              head_u24_male_hv_varying / head_male_hv_varying),
    pct_u36_hv_varying = if_else(head_male_hv_varying == 0, 0, 
                              head_u36_male_hv_varying / head_male_hv_varying),
    pct_0_12_hv_varying   = if_else(head_male_hv_varying == 0, 0,
                            head_0_12_male_hv_varying   / head_male_hv_varying),
    pct_13_24_hv_varying  = if_else(head_male_hv_varying == 0, 0,
                            head_13_24_male_hv_varying  / head_male_hv_varying),
    pct_25_36_hv_varying  = if_else(head_male_hv_varying == 0, 0,
                            head_25_36_male_hv_varying  / head_male_hv_varying),
    pct_36plus_hv_varying = if_else(head_male_hv_varying == 0, 0,
                            head_36plus_male_hv_varying / head_male_hv_varying)
  )

# check
summary(municipal_trans_annual$pct_u24)
summary(municipal_trans_annual$pct_u36)

# 5.2 Merge with land use, transitions, and pasture data -----------------------

municipal_main <- municipal_trans_annual %>%
  left_join(municipal_land,        by = c("MunicipalCode", "year")) %>%
  left_join(municipal_transitions, by = c("MunicipalCode", "year")) %>%
  left_join(municipal_pasture,     by = c("MunicipalCode", "year"))

# check
cat("Rows after merge:", nrow(municipal_main), "\n")
colSums(is.na(municipal_main)) %>% .[. > 0]

# check which municipalities have NAs in land use variables
municipal_main %>%
  filter(is.na(crop)) %>%
  distinct(MunicipalCode) %>%
  print()


# check which municipality has NA in pasture
municipal_main %>%
  filter(is.na(pasture)) %>%
  distinct(MunicipalCode) %>%
  print()


# check municipality names
municipal_main %>%
  filter(MunicipalCode %in% c(1506401, 1504901, 5208301)) %>%
  distinct(MunicipalCode) %>%
  left_join(
    gta %>% distinct(sellerMunCode, sellerMun),
    by = c("MunicipalCode" = "sellerMunCode")
  ) %>%
  print()


# remove municipalities with missing land use data
# Muana (1504901), Santa Cruz do Arari (1506401), and Divinopolis de Goias
# (5208301) are not present in MapBiomas data
municipal_main <- municipal_main %>%
  filter(!MunicipalCode %in% c(1504901, 1506401, 5208301))

# check
cat("Rows after removing municipalities with missing land use:", 
    nrow(municipal_main), "\n")
colSums(is.na(municipal_main)) %>% .[. > 0]


# check which municipalities have NAs in transition variables
municipal_main %>%
  filter(is.na(deforest_crop_ha) | is.na(pasture_crop_ha)) %>%
  distinct(MunicipalCode) %>%
  left_join(
    gta %>% distinct(sellerMunCode, sellerMun),
    by = c("MunicipalCode" = "sellerMunCode")
  ) %>%
  print()

# replace NAs in transition variables with 0
# these 7 municipalities (mostly in Marajó island, PA, and small municipalities
# in GO: Anajas, Chaves, Melgaco, Ponta de Pedras, Senador Jose Porfirio,
# Buritinopolis, Damianopolis) have no recorded land use transitions of these
# types in MapBiomas. NAs reflect absence of transitions, not missing data,
# so they are replaced with 0.
municipal_main <- municipal_main %>%
  mutate(
    deforest_crop_ha = if_else(is.na(deforest_crop_ha), 0, deforest_crop_ha),
    pasture_crop_ha  = if_else(is.na(pasture_crop_ha),  0, pasture_crop_ha)
  )

# check
colSums(is.na(municipal_main)) %>% .[. > 0]


# 5.3 Create outcome variables -------------------------------------------------
municipal_main <- municipal_main %>%
  mutate(
    # land use shares
    pct_forest          = forest              / TotalMunicipalAreaHa,
    pct_native_veg      = native_veg          / TotalMunicipalAreaHa,
    pct_pasture         = pasture             / TotalMunicipalAreaHa,
    pct_crop            = crop                / TotalMunicipalAreaHa,
    # deforestation rates (forest definition - Amazon focused)
    deforest_forest_pct = deforest_forest_ha  / TotalMunicipalAreaHa,
    deforest_past_pct   = deforest_past_ha    / TotalMunicipalAreaHa,
    deforest_crop_pct   = deforest_crop_ha    / TotalMunicipalAreaHa,
    # deforestation rates (native vegetation definition - Cerrado focused)
    deforest_native_pct = deforest_native_ha  / TotalMunicipalAreaHa,
    # land conversion
    to_crop_pct         = to_crop_ha          / TotalMunicipalAreaHa,
    pasture_crop_pct    = pasture_crop_ha     / TotalMunicipalAreaHa,
    # pasture degradation
    pct_intermediate    = area_intermediate   / TotalMunicipalAreaHa,
    pct_severe          = area_severe         / TotalMunicipalAreaHa,
    pct_degraded        = (area_intermediate + area_severe) / TotalMunicipalAreaHa
  )

# check
colSums(is.na(municipal_main)) %>% .[. > 0]


# 5.4 Add baseline balance variables -------------------------------------------

# 5.4.1 distance to nearest major plant (pre-2014 baseline)
municipal_main <- municipal_main %>%
  left_join(dist_major_plants, by = c("MunicipalCode" = "sellerMunCode"))

cat("NAs in dist_min_major_plant:", 
    sum(is.na(municipal_main$dist_min_major_plant)), "\n")

# note: 13 remote municipalities in Para (mostly Marajo island and lower Amazon)
# have NA for dist_min_major_plant because they never transacted with buyers
# located in the same municipality as a major plant. These are:
# Afua, Anajas, Bagre, Breves, Cameta, Curua, Faro, Gurupa, Jacareacanga,
# Juruti, Melgaco, Mojui dos Campos, and Obidos.
# NAs are kept as these municipalities are genuinely remote and calculating
# geometric distances would require external data sources.

# 5.4.2 Create both major meatpacker variables for baseline balance table

# municipality sold cattle to major meatpackers pre-2015 (commercial relationship)
sold_to_major_meatpacker <- gta %>%
  filter(year <= 2014,
         CompanyName %in% c("JBS", "MARFRIG", "MINERVA", "FRIGOL", "MERCURIO")) %>%
  distinct(sellerMunCode) %>%
  mutate(sold_to_major_meatpacker = 1)

# 2. municipality hosted a major meatpacker plant pre-2015 (physical presence)
host_major_meatpacker <- gta %>%
  filter(year <= 2014,
         CompanyName %in% c("JBS", "MARFRIG", "MINERVA", "FRIGOL", "MERCURIO")) %>%
  distinct(buyerMunCode) %>%
  mutate(host_major_meatpacker = 1)


# merge both into municipal_main
municipal_main <- municipal_main %>%
  left_join(sold_to_major_meatpacker, by = c("MunicipalCode" = "sellerMunCode")) %>%
  mutate(sold_to_major_meatpacker = if_else(is.na(sold_to_major_meatpacker), 
                                            0, sold_to_major_meatpacker)) %>%
  left_join(host_major_meatpacker, by = c("MunicipalCode" = "buyerMunCode")) %>%
  mutate(host_major_meatpacker = if_else(is.na(host_major_meatpacker), 
                                         0, host_major_meatpacker))

# check
cat("Municipalities that sold to major meatpackers:", 
    sum(sold_to_major_meatpacker$sold_to_major_meatpacker == 1), "\n")
cat("Municipalities that hosted major meatpackers:", 
    sum(host_major_meatpacker$host_major_meatpacker == 1), "\n")

# 5.4.3 Merge municipal_main with mun_proximity_indicators

# merge proximity indicators into municipal_main
municipal_main <- municipal_main %>%
  left_join(mun_proximity_indicators %>% 
              select(CD_MUN, very_close_approved, very_far_approved), 
            by = c("MunicipalCode" = "CD_MUN"))

# check
cat("NAs in very_close_approved:", 
    sum(is.na(municipal_main$very_close_approved)), "\n")
cat("NAs in very_far_approved:", 
    sum(is.na(municipal_main$very_far_approved)), "\n")

# 5.4.4 Creating high exposure indicator
# extreme baseline exposure: top 5% of IV_baseline_ever (time-invariant)
# municipalities in the top 5% had 60-89% of their 2014 cattle supply
# going to slaughterhouses that would eventually be approved to export to China
baseline_by_mun <- municipal_main %>%
  group_by(MunicipalCode) %>%
  summarise(IV_baseline_ever_mun = max(IV_baseline_ever, na.rm = TRUE),
            .groups = "drop")

# create extreme baseline exposure indicator (top 5% of IV_baseline)
p95 <- quantile(baseline_by_mun$IV_baseline_ever_mun, 
                probs = 0.95, na.rm = TRUE)

municipal_main <- municipal_main %>%
  left_join(baseline_by_mun, by = "MunicipalCode") %>%
  mutate(extreme_baseline_exposure = if_else(
    IV_baseline_ever_mun >= p95, 1, 0)) %>%
  select(-IV_baseline_ever_mun)

# check
municipal_main %>%
  count(extreme_baseline_exposure) %>%
  mutate(share = n / sum(n))

# create indicator for municipalities with any positive China exposure
# in at least one year
any_exposure <- municipal_main %>%
  group_by(MunicipalCode) %>%
  summarise(any_china_exposure = if_else(max(china_exposure_bin) > 0, 1, 0),
            .groups = "drop")

municipal_main <- municipal_main %>%
  left_join(any_exposure, by = "MunicipalCode")

# check
municipal_main %>%
  count(any_china_exposure) %>%
  mutate(share = n / sum(n))

rm(p95, any_exposure, baseline_by_mun)

# 5.5 Final filters ------------------------------------------------------------

# add state variable
municipal_main <- municipal_main %>%
  mutate(
    state = substr(as.character(MunicipalCode), 1, 2),
    state = case_when(
      state == "15" ~ "PA",
      state == "51" ~ "MT",
      state == "52" ~ "GO",
      TRUE ~ NA_character_
    )
  )

# check
cat("Final rows:", nrow(municipal_main), "\n")
municipal_main %>% count(state, year) %>% print(n = 30)


# note: 3 municipalities were excluded due to missing MapBiomas land use data:
# Muana (1504901), Santa Cruz do Arari (1506401) - both in Marajo island, PA
# and Divinopolis de Goias (5208301) - GO.

# check panel balance
mun_years <- municipal_main %>%
  group_by(MunicipalCode, state) %>%
  summarise(n_years = n(), .groups = "drop")

cat("Total municipalities:", n_distinct(municipal_main$MunicipalCode), "\n")

# check max years by state
mun_years %>%
  group_by(state) %>%
  summarise(
    max_years = max(n_years),
    min_years = min(n_years),
    .groups = "drop"
  )


mun_years %>%
  mutate(max_years = case_when(
    state == "MT" ~ 6,
    state == "GO" ~ 10,
    state == "PA" ~ 10
  )) %>%
  group_by(state) %>%
  summarise(
    n_balanced   = sum(n_years == max_years),
    n_unbalanced = sum(n_years < max_years),
    .groups = "drop"
  ) %>%
  print()

# create indicator for unbalanced municipalities
# (municipalities that do not appear in all years of their state's panel)
municipal_main <- municipal_main %>%
  left_join(
    mun_years %>%
      mutate(max_years = case_when(
        state == "MT" ~ 6,
        state == "GO" ~ 10,
        state == "PA" ~ 10
      )) %>%
      mutate(unbalanced = if_else(n_years < max_years, 1, 0)) %>%
      select(MunicipalCode, unbalanced),
    by = "MunicipalCode"
  )

# check
cat("Unbalanced municipalities:", sum(municipal_main$unbalanced == 1), "\n")
municipal_main %>% count(state, unbalanced)

# note on unbalanced municipalities:
# 22 municipalities have an incomplete panel (5 in GO, 17 in PA).
# MT is fully balanced (141 municipalities x 6 years).
# The variable 'unbalanced' flags these municipalities 
# (1 = unbalanced, 0 = balanced).
#
# 3. Run robustness check excluding unbalanced municipalities:
#    municipal_main %>% filter(unbalanced == 0)


# create indicator for municipalities that sell males every year
balanced_male <- municipal_main %>%
  group_by(MunicipalCode) %>%
  summarise(
    max_exposure      = max(china_exposure_bin, na.rm = TRUE),
    min_head_male     = min(head_male, na.rm = TRUE),
    always_sells_male = as.integer(min(head_male, na.rm = TRUE) > 0),
    .groups = "drop"
  )

municipal_main <- municipal_main %>%
  left_join(balanced_male %>% select(MunicipalCode, 
                                   always_sells_male),
            by = "MunicipalCode")

# 5.6 Add herd size from IBGE --------------------------------------------------
herd_ibge <- read.csv(file.path(DATA_DIR, 
                                "municipal_datasets/bovine_herd_ibge.csv"))
municipal_main <- municipal_main %>%
  left_join(herd_ibge %>% select(MunicipalCode, year, herd_size),
            by = c("MunicipalCode", "year"))

# check
cat("NAs in herd_size:", sum(is.na(municipal_main$herd_size)), "\n")
summary(municipal_main$herd_size)

# stocking rate: cattle heads per hectare of pasture
municipal_main <- municipal_main %>%
  mutate(stocking_rate = herd_size / pasture)

# check
summary(municipal_main$stocking_rate)

# check extreme outliers
municipal_main %>%
  filter(stocking_rate > 50) %>%
  distinct(MunicipalCode) %>%
  left_join(
    gta %>% distinct(sellerMunCode, sellerMun, sellerState),
    by = c("MunicipalCode" = "sellerMunCode")
  ) %>%
  print()

# stocking rate: cattle heads per hectare of pasture
# for municipalities where pasture area is unreliable (Cachoeira do Arari and 
# Ponta de Pedras, both in Marajo island), use total municipal area instead
municipal_main <- municipal_main %>%
  mutate(stocking_rate = case_when(
    MunicipalCode %in% c(1502004, 1505700) ~ herd_size / TotalMunicipalAreaHa,
    TRUE                                   ~ herd_size / pasture
  ))

# check
summary(municipal_main$stocking_rate)

municipal_main %>%
  filter(MunicipalCode %in% c(1502004, 1505700)) %>%
  select(MunicipalCode, year, herd_size, pasture, TotalMunicipalAreaHa, 
         stocking_rate) %>%
  print()


# 5.7 SAVE ALL DATASETS --------------------------------------------------------

# gta: transaction-level data. Used for:
# - geographic diagnostics (distance to approved plants)
# - robustness checks excluding municipalities close/far from approved plants
save(gta, file = file.path(output_DIR, "gta.Rdata"))

# municipal_trans: municipality x slaughterhouse x year. Used for:
# - Rotemberg weights and effective number of identifying shocks
# - identifying which slaughterhouses/approval cohorts drive the estimates
# - robustness checks dropping largest slaughterhouses or meatpacker groups
# - robustness checks dropping one state at a time
# - baseline share and lagged share instruments at slaughterhouse level
save(municipal_trans, file = file.path(output_DIR, "municipal_trans.Rdata"))

# municipal_trans_annual: municipality x year. Used for:
# - main regression analysis
# - robustness checks with extreme baseline exposure
save(municipal_trans_annual, file = file.path(output_DIR, "municipal_trans_annual.Rdata"))

# property_final: property x slaughterhouse x year. Used for:
# - high-volume supplier mechanism analysis
# - both fixed and varying high-volume definitions (high_volume_fixed, high_volume_varying)
save(property_final, file = file.path(output_DIR, "property_final.Rdata"))

# dist_major_plants: municipality-level distance to nearest major plant (pre-2014).
# Used for:
# - baseline balance table
# - robustness checks excluding municipalities very close/far from approved plants
save(dist_major_plants, file = file.path(output_DIR, "dist_major_plants.Rdata"))

# sold_to_major_meatpacker: dummy = 1 if municipality sold cattle to JBS, Marfrig,
# Minerva, Frigol or Mercurio before 2015 (commercial relationship). Used for:
# - baseline balance table
save(sold_to_major_meatpacker, file = file.path(output_DIR, "sold_to_major_meatpacker.Rdata"))

# host_major_meatpacker: dummy = 1 if municipality hosted a major meatpacker
# plant before 2015 (physical presence). Used for:
# - baseline balance table
save(host_major_meatpacker, file = file.path(output_DIR, "host_major_meatpacker.Rdata"))

# hv_table: number of high-volume suppliers by state, year and definition
# (fixed vs varying). Used for:
# - Table comparing high-volume definitions (already exported to LaTeX)
save(hv_table, file = file.path(output_DIR, "hv_table.Rdata"))

# municipal_main: final municipal panel (municipality x year). Used for:
# - all main regressions and robustness checks
# - contains all outcome variables, instruments, and baseline balance variables
save(municipal_main, file = file.path(output_DIR, "municipal_main.Rdata"))

cat("All datasets saved successfully!\n")
cat("municipal_main - Total rows:", nrow(municipal_main), "\n")
cat("municipal_main - Total columns:", ncol(municipal_main), "\n")

