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
library(sf)
library(ggplot2)
library(systemfonts)
library(geosphere)
library(scales)

# Working directory ------------------------------------------------------------
setwd("~/Code/brazil_beef_exports_to_china")
GTA_DIR <- "Data/gta_transactions"
DATA_DIR <- "Data/"
output_DIR <- "Data/output/"
IMAGES_DIR <- "Images/"
MAPS_DIR <- "Images/maps/"
EVENT_DIR <- "Images/events/"
APPROVAL_DIR <- "Images/slaughterhouse_approval/"


# Color palette
cb_palette <- c(
  "blue"    = "#0077BB",
  "cyan"    = "#33BBEE",
  "teal"    = "#009988",
  "orange"  = "#EE7733",
  "red"     = "#CC3311",
  "magenta" = "#EE3377",
  "grey"    = "#BBBBBB"
)

# Load data
load(file.path(output_DIR, "municipal_main.Rdata"))
load(file.path(output_DIR, "all_centroids.Rdata"))
load(file.path(output_DIR, "all_mun_shapes.Rdata"))
load(file.path(output_DIR, "property_final.Rdata"))
load(file.path(output_DIR, "gta.Rdata"))
load(file.path(output_DIR, "municipal_trans.Rdata"))

# load DF shapefile
df_mun <- st_read("Data/shapefiles/DF_Municipios_2025/DF_Municipios_2025.shp")
roads <- st_read(
  "Data/shapefiles/bc_250_shapefiles_2026_03_03/rod_trecho_rodoviario_l.shp")
ports <- st_read(
  "Data/shapefiles/bc_250_shapefiles_2026_03_03/hdv_complexo_portuario_p.shp")



# Restricted sample (excluding municipalities that never consistently 
# supplied male cattle for slaughter: 3 urban/peri-urban municipalities 
# in GO and 11 municipalities in PA with negligible beef cattle activity)
municipal_supplier <- municipal_main %>%
  filter(always_sells_male == 1)
municipal_supplier <- municipal_supplier %>%
  mutate(ever_exposed = as.integer(any_china_exposure == 1))

# SECTION 1: MAPS --------------------------------------------------------------

# 1.1 EXCLUDED MUNICIPALITIES MAP ----------------------------------------------

# singleton municipalities automatically removed by fixest
singleton_codes <- c(1504422, 5221858)

# get excluded municipalities (always_sells_male == 0)
excluded_muns <- municipal_main %>%
  filter(always_sells_male == 0) %>%
  distinct(MunicipalCode, state)

cat("Excluded municipalities:", nrow(excluded_muns), "\n")

# average male cattle in years they were active (head_male > 0)
excluded_stats <- municipal_main %>%
  filter(always_sells_male == 0, head_male > 0) %>%
  group_by(MunicipalCode) %>%
  summarise(
    avg_head_male_active = mean(head_male, na.rm = TRUE),
    n_years_active       = n(),
    .groups = "drop"
  )

# add Anajas (1500701) which never had head_male > 0
excluded_stats <- excluded_stats %>%
  bind_rows(data.frame(
    MunicipalCode        = 1500701,
    avg_head_male_active = 0,
    n_years_active       = 0
  )) %>%
  mutate(category = case_when(
    avg_head_male_active < 100  ~ "Excluded: negligible activity",
    avg_head_male_active >= 100 ~ "Excluded: intermittent activity"
  ))

# print descriptive table
excluded_stats %>%
  left_join(
    gta %>% distinct(sellerMunCode, sellerMun, sellerState),
    by = c("MunicipalCode" = "sellerMunCode")
  ) %>%
  arrange(category, avg_head_male_active) %>%
  print()

# municipalities in the effective regression sample
# excludes always_sells_male == 0 and singletons dropped by fixest
included_muns <- municipal_supplier %>%
  filter(!MunicipalCode %in% singleton_codes) %>%
  distinct(MunicipalCode)

cat("Included municipalities:", nrow(included_muns), "\n")

# merge with shapefile - four categories
excluded_map_data <- all_mun %>%
  mutate(CD_MUN = as.numeric(CD_MUN)) %>%
  left_join(
    excluded_stats %>% select(MunicipalCode, category),
    by = c("CD_MUN" = "MunicipalCode")
  ) %>%
  mutate(category = case_when(
    !is.na(category)                        ~ category,
    CD_MUN %in% included_muns$MunicipalCode ~ "Included",
    TRUE                                    ~ "Not in sample"
  ))

# check
excluded_map_data %>%
  st_drop_geometry() %>%
  count(category)

# create state borders by dissolving municipalities
state_borders <- all_mun %>%
  group_by(SIGLA_UF) %>%
  summarise(geometry = st_union(geometry), .groups = "drop")

# plot
ggplot(excluded_map_data) +
  geom_sf(aes(fill = category), color = "white", linewidth = 0.05) +
  geom_sf(data = df_mun, fill = "#BBBBBB", color = "white", linewidth = 0.05) +
  geom_sf(data = state_borders, fill = NA, color = "#444444", linewidth = 0.4) +
  scale_fill_manual(
    values = c(
      "Included"                        = "#EBF4FB",
      "Excluded: negligible activity"   = "#009988",
      "Excluded: intermittent activity" = "#CC3311",
      "Not in sample"                   = "#BBBBBB"
    ),
    name = NULL
  ) +
  labs(title = NULL, subtitle = NULL, caption = NULL) +
  theme_void(base_family = "Helvetica") +
  theme(
    legend.position = "right",
    legend.text     = element_text(size = 14),
    plot.margin     = margin(15, 15, 15, 15)
  )

ggsave(file.path(MAPS_DIR, "map_excluded_municipalities.pdf"),
       width = 12, height = 9)
ggsave(file.path(MAPS_DIR, "map_excluded_municipalities.png"),
       width = 12, height = 9, dpi = 300)

# 1.2 HIGH-VOLUME SUPPLIERS ----------------------------------------------------

# number of high-volume suppliers (fixed definition) per municipality
# fixed definition: sellers in the top 5% of the 2013 sales distribution
# classification does not change over time, so we use 2013 only
hv_by_mun <- property_final %>%
  filter(high_volume_fixed == 1, year == 2013) %>%
  distinct(seller_key, sellerMunCode) %>%
  group_by(sellerMunCode) %>%
  summarise(n_hv_fixed = n(), .groups = "drop")

# use included_muns (defined in Section 1.1) to define sample municipalities
# municipalities in sample with no high-volume suppliers get 0
# municipalities not in sample stay as NA in the shapefile merge
hv_by_mun_sample <- included_muns %>%
  rename(sellerMunCode = MunicipalCode) %>%
  left_join(hv_by_mun, by = "sellerMunCode") %>%
  mutate(n_hv_fixed = if_else(is.na(n_hv_fixed), 0, n_hv_fixed))

# check
summary(hv_by_mun_sample$n_hv_fixed)
cat("Municipalities with at least one high-volume supplier:", 
    sum(hv_by_mun_sample$n_hv_fixed > 0), "\n")

# merge with shapefile - municipalities not in sample stay as NA
hv_map_data <- all_mun %>%
  mutate(CD_MUN = as.numeric(CD_MUN)) %>%
  left_join(hv_by_mun_sample, by = c("CD_MUN" = "sellerMunCode"))

# check
cat("Municipalities in shapefile with data:", 
    sum(!is.na(hv_map_data$n_hv_fixed)), "\n")
cat("NAs in hv_map_data:", sum(is.na(hv_map_data$n_hv_fixed)), "\n")

# plot
ggplot(hv_map_data) +
  geom_sf(aes(fill = n_hv_fixed), color = "grey90", linewidth = 0.05) +
  geom_sf(data = df_mun, fill = "#BBBBBB", color = "#444444", linewidth = 0.2) +
  geom_sf(data = state_borders, fill = NA, color = "#444444", linewidth = 0.4) +
  scale_fill_gradientn(
    colors   = c("#EBF4FB", "#AED6F1", "#5DADE2", "#2E86C1", "#1B4F72"),
    name     = "Number of high-volume\nsuppliers",
    trans    = "log1p",
    breaks   = c(0, 1, 5, 10, 25, 50, 100),
    labels   = c("0", "1", "5", "10", "25", "50", "100"),
    na.value = "#BBBBBB",
    guide    = guide_colorbar(
      frame.colour    = "black",
      frame.linewidth = 0.5,
      ticks.colour    = "black"
    )
  ) +
  annotate("rect", 
           xmin = -61.5, xmax = -60.2, 
           ymin = -20.2, ymax = -19.6,
           fill = "#BBBBBB", color = "black", linewidth = 0.3) +
  annotate("text", 
           x = -60.0, y = -19.9,
           label = "Municipality not in sample",
           family = "Helvetica", size = 5, hjust = 0) +
  labs(title = NULL, subtitle = NULL, caption = NULL) +
  theme_void(base_family = "Helvetica") +
  theme(
    legend.position = "right",
    legend.title    = element_text(size = 14),
    legend.text     = element_text(size = 14),
    plot.margin     = margin(15, 15, 15, 15)
  )

ggsave(file.path(MAPS_DIR, "map_hv_suppliers_fixed_2013.pdf"),
       width = 12, height = 9)
ggsave(file.path(MAPS_DIR, "map_hv_suppliers_fixed_2013.png"),
       width = 12, height = 9, dpi = 300)


# 1.3: PREDICTED BASELINE EXPOSURE MAP -----------------------------------------

# IV_baseline_ever is time-invariant - take max across all years
# to ensure all municipalities are included regardless of which years
# they appear in the panel
baseline_exposure <- municipal_supplier %>%
  group_by(MunicipalCode) %>%
  summarise(IV_baseline_ever = max(IV_baseline_ever, na.rm = TRUE),
            .groups = "drop")

# check distribution
summary(baseline_exposure$IV_baseline_ever)
cat("Municipalities with positive exposure:", 
    sum(baseline_exposure$IV_baseline_ever > 0), "\n")

# merge with shapefile
exposure_map_data <- all_mun %>%
  mutate(CD_MUN = as.numeric(CD_MUN)) %>%
  left_join(baseline_exposure, by = c("CD_MUN" = "MunicipalCode"))


# plot
ggplot(exposure_map_data) +
  geom_sf(aes(fill = IV_baseline_ever), color = "white", linewidth = 0.05) +
  geom_sf(data = df_mun, fill = "#BBBBBB", color = "#444444", linewidth = 0.2) +
  geom_sf(data = state_borders, fill = NA, color = "#444444", linewidth = 0.4) +
  scale_fill_gradientn(
    colors   = c("#E1F5EE", "#9FE1CB", "#5DCAA5", "#1D9E75", "#085041"),
    name     = "Baseline exposure to\neventually-approved\nslaughterhouses",
    na.value = "#BBBBBB",
    guide    = guide_colorbar(
      frame.colour    = "black",
      frame.linewidth = 0.5,
      ticks.colour    = "black"
    )
  ) +
  annotate("rect", 
           xmin = -61.5, xmax = -60.2, 
           ymin = -20.2, ymax = -19.6,
           fill = "#BBBBBB", color = "black", linewidth = 0.3) +
  annotate("text", 
           x = -60.0, y = -19.9,
           label = "Municipality not in sample",
           family = "Helvetica", size = 5, hjust = 0) +
  theme_void(base_family = "Helvetica") +
  theme(
    legend.position = "right",
    legend.title    = element_text(size = 14),
    legend.text     = element_text(size = 14),
    plot.margin     = margin(15, 15, 15, 15)
  )

ggsave(file.path(MAPS_DIR, "map_predicted_baseline_exposure.pdf"),
       width = 12, height = 9)
ggsave(file.path(MAPS_DIR, "map_predicted_baseline_exposure.png"),
       width = 12, height = 9, dpi = 300)


# SECTION 2: TABLES ------------------------------------------------------------

# 2.1: EXCLUDED MUNICIPALITIES TABLE -------------------------------------------
excluded_table <- excluded_stats %>%
  left_join(
    gta %>% distinct(sellerMunCode, sellerMun, sellerState),
    by = c("MunicipalCode" = "sellerMunCode")
  ) %>%
  left_join(
    municipal_main %>%
      filter(always_sells_male == 0, year >= 2016, year <= 2022) %>%
      group_by(MunicipalCode) %>%
      summarise(max_herd = max(herd_size, na.rm = TRUE), .groups = "drop"),
    by = "MunicipalCode"
  ) %>%
  mutate(max_herd = if_else(is.infinite(max_herd), NA_real_, max_herd)) %>%
  select(sellerMun, sellerState, category, 
         avg_head_male_active, n_years_active, max_herd) %>%
  arrange(category, avg_head_male_active)

print(excluded_table)


# 2.2: BASELINE BALANCE TABLE (pre-2015) ---------------------------------------

# 2.2.1: Distance to federal roads and ports -----------------------------------

# Step 1: filter federal roads and sample points along them
federal_roads <- roads %>%
  filter(jurisdicao == "Federal")

# sample points along federal roads (every ~10km)
road_points <- st_sample(federal_roads, size = 10000, type = "regular") %>%
  st_coordinates() %>%
  as.data.frame() %>%
  rename(lon = X, lat = Y)

cat("Road points sampled:", nrow(road_points), "\n")

# Step 2: extract port coordinates
port_coords <- ports %>%
  st_coordinates() %>%
  as.data.frame() %>%
  rename(lon = X, lat = Y)

cat("Ports:", nrow(port_coords), "\n")

# Step 3: get municipality centroids for panel
sample_muns <- unique(municipal_main$MunicipalCode)
sample_centroids <- all_centroids %>%
  filter(CD_MUN %in% sample_muns)

# Step 4: calculate minimum distance to federal roads
cat("Calculating distance to federal roads...\n")
dist_infrastructure <- sample_centroids %>%
  rowwise() %>%
  mutate(
    dist_min_federal_road_km = min(
      distHaversine(
        c(lon, lat),
        as.matrix(road_points[, c("lon", "lat")])
      )
    ) / 1000,
    dist_min_port_km = min(
      distHaversine(
        c(lon, lat),
        as.matrix(port_coords[, c("lon", "lat")])
      )
    ) / 1000
  ) %>%
  ungroup()

# check
summary(dist_infrastructure$dist_min_federal_road_km)
summary(dist_infrastructure$dist_min_port_km)

# save distance variables
dist_infrastructure_final <- dist_infrastructure %>%
  select(CD_MUN, dist_min_federal_road_km, dist_min_port_km)

save(dist_infrastructure_final, 
     file = file.path(output_DIR, "dist_infrastructure.Rdata"))

# merge into municipal_main
municipal_supplier <- municipal_supplier %>%
  left_join(dist_infrastructure_final, 
            by = c("MunicipalCode" = "CD_MUN"))

# check NAs
cat("NAs in dist_min_federal_road_km:", 
    sum(is.na(municipal_supplier$dist_min_federal_road_km)), "\n")
cat("NAs in dist_min_port_km:", 
    sum(is.na(municipal_supplier$dist_min_port_km)), "\n")


# 2.2.2: Construct the table ---------------------------------------------------
baseline_vars <- c(
  "pct_u24", "pct_u36",
  "pct_0_12",
  "pct_13_24",
  "pct_25_36",
  "pct_36plus",
  "herd_size",
  "head_tot",
  "pct_pasture",
  "pct_crop",
  "pct_degraded",
  "pct_forest",
  "deforest_forest_pct",
  "dist_min_major_plant",
  "dist_min_federal_road_km",
  "dist_min_port_km",
  "host_major_meatpacker"
)


# Step 1: compute 2013 means by municipality
pre2015_means <- municipal_supplier %>%
  filter(year == 2013,
         !MunicipalCode %in% singleton_codes) %>%
  group_by(MunicipalCode) %>%
  summarise(across(all_of(baseline_vars),
                   ~mean(., na.rm = TRUE)),
            .groups = "drop")

# Step 2: get ever_exposed from full panel and define exposure groups
pre2015_balance <- municipal_supplier %>%
  filter(!MunicipalCode %in% singleton_codes) %>%
  distinct(MunicipalCode, ever_exposed) %>%
  left_join(pre2015_means, by = "MunicipalCode") %>%
  mutate(exposure_group = if_else(
    ever_exposed == 1, "Ever exposed", "Never exposed"
  ))

# check
pre2015_balance %>% count(exposure_group)


# Step 3: t-test for each variable
# t-test for each variable
ttest_results <- baseline_vars %>%
  purrr::map_dfr(function(v) {
    t <- t.test(
      pre2015_balance[[v]][pre2015_balance$exposure_group == "Ever exposed"],
      pre2015_balance[[v]][pre2015_balance$exposure_group == "Never exposed"]
    )
    data.frame(
      variable   = v,
      mean_ever  = t$estimate[1],
      mean_never = t$estimate[2],
      diff       = t$estimate[1] - t$estimate[2],
      pvalue     = t$p.value
    )
  })

print(ttest_results)

# Step 4: format and generate LaTeX
balance_latex <- ttest_results %>%
  mutate(
    variable = case_when(
      variable == "pct_u24"             ~ "Share slaughtered under 24 months",
      variable == "pct_u36"            ~ "Share slaughtered under 36 months",
      variable == "pct_0_12"           ~ "Share slaughtered 0--12 months",
      variable == "pct_13_24"           ~ "Share slaughtered 13--24 months",
      variable == "pct_25_36"            ~ "Share slaughtered 25--36 months",
      variable == "pct_36plus"           ~ "Share slaughtered above 36 months",
      variable == "herd_size"                ~ "Herd size",
      variable == "head_tot"                 ~ "Total slaughter (head)",
      variable == "pct_pasture"              ~ "Pasture share",
      variable == "pct_crop"                 ~ "Crop share",
      variable == "pct_degraded"             ~ "Degraded pasture share",
      variable == "pct_forest"               ~ "Forest share",
      variable == "deforest_forest_pct"      ~ "Deforestation rate (forest)",
      variable == "dist_min_major_plant"     ~ "Distance to major plant (km)",
      variable == "dist_min_federal_road_km" ~ "Distance to federal road (km)",
      variable == "dist_min_port_km"         ~ "Distance to port (km)",
      variable == "host_major_meatpacker"    ~ "Hosts major meatpacker (0/1)"
    ),
    stars = case_when(
      pvalue < 0.01 ~ "***",
      pvalue < 0.05 ~ "**",
      pvalue < 0.1  ~ "*",
      TRUE          ~ ""
    ),
    mean_ever_fmt  = formatC(mean_ever,  format = "f", digits = 3,
                             big.mark = ","),
    mean_never_fmt = formatC(mean_never, format = "f", digits = 3,
                             big.mark = ","),
    diff_fmt       = paste0(formatC(diff, format = "f", digits = 3,
                                    big.mark = ","),
                            if_else(stars != "", paste0("$^{", stars,
                                                        "}$"), ""))
  ) %>%
  select(variable, mean_ever_fmt, mean_never_fmt, diff_fmt)


# Step 5: generate LaTeX
for (i in 1:nrow(balance_latex)) {
  cat(paste0(balance_latex$variable[i], " & ",
             balance_latex$mean_ever_fmt[i], " & ",
             balance_latex$mean_never_fmt[i], " & ",
             balance_latex$diff_fmt[i], " \\\\\n"))
}



# SECTION 3: EVENT STUDIES -----------------------------------------------------

# 3.1 MUNICIPAL EVENT STUDY ----------------------------------------------------

es_vars_all <- list(
  # Supply - cum (head)
  head_tot      = list(label = "Total head",    share = FALSE),
  head_male     = list(label = "Male head",    share = FALSE),
  # Supply - bins (head)
  head_0_12_male  = list(label = "Head slaughtered 0--12 months",   
                         share = FALSE),
  head_13_24_male = list(label = "Head slaughtered 13--24 months",   
                         share = FALSE),
  head_25_36_male = list(label = "Head slaughtered 25--36 months",   
                         share = FALSE),
  head_36plus_male = list(label = "Head slaughtered above 36 months", 
                          share = FALSE),
  stocking_rate   = list(label = "Stocking rate (head/ha)",          
                         share = TRUE),
  # Supply - bins (share)
  pct_0_12      = list(label = "Share slaughtered 0--12 months",    
                       share = TRUE),
  pct_13_24     = list(label = "Share slaughtered 13--24 months",   
                       share = TRUE),
  pct_25_36     = list(label = "Share slaughtered 25--36 months",   
                       share = TRUE),
  pct_36plus    = list(label = "Share slaughtered above 36 months", 
                       share = TRUE),
  # Land use
  pct_pasture         = list(label = "Pasture share",                
                             share = TRUE),
  pct_crop            = list(label = "Crop share",                   
                             share = TRUE),
  to_crop_pct         = list(label = "To crop",                      
                             share = TRUE),
  deforest_forest_pct = list(label = "Deforestation (forest)",       
                             share = TRUE),
  deforest_native_pct = list(label = "Deforestation (native veg.)",  
                             share = TRUE),
  pct_severe          = list(label = "Severe degradation share",     
                             share = TRUE),
  pct_degraded        = list(label = "Degraded pasture share",       
                             share = TRUE)
)

# 3.1.1 Municipal Event Study: Ever exposed ------------------------------------

# We compare ever- and never-exposed municipalities interacting the binary 
# ever-exposed with a series of year dummies (2013 - 2014 and 2016 - 2022).

# function to plot event study
plot_es <- function(model, title, share = FALSE) {
  coef_df <- broom::tidy(model, conf.int = TRUE) %>%
    filter(str_detect(term, "year::")) %>%
    mutate(year = as.integer(str_extract(term, "\\d{4}"))) %>%
    bind_rows(data.frame(
      term      = "ref",
      year      = 2015,
      estimate  = 0,
      conf.low  = 0,
      conf.high = 0,
      std.error = NA, statistic = NA, p.value = NA
    ))
  
  p <- ggplot(coef_df, aes(x = year, y = estimate)) +
    geom_hline(yintercept = 0, linetype = "dashed", 
               color = cb_palette["grey"]) +
    geom_vline(xintercept = 2015, linetype = "dashed", 
               color = cb_palette["red"]) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                  width = 0.2, color = cb_palette["teal"], linewidth = 0.7) +
    geom_point(color = cb_palette["teal"], size = 3) +
    scale_x_continuous(breaks = seq(2013, 2022, by = 1)) +
    scale_y_continuous(labels = comma_format(accuracy = 1)) +
    labs(title = NULL, x = NULL, 
         y = NULL) +
    theme_classic(base_family = "Helvetica") +
    theme(
      axis.title.y     = element_text(size = 14),
      axis.text        = element_text(size = 14),
      axis.text.x      = element_text(angle = 45, hjust = 1),
      panel.grid       = element_blank(),
      plot.margin      = margin(10, 10, 10, 10)
    )
  
  if (share) {
    p <- p + scale_y_continuous(labels = number_format(accuracy = 0.001))
  }
  
  return(p)
}

# run and save one image per outcome
for (var_name in names(es_vars_all)) {
  label   <- es_vars_all[[var_name]]$label
  shr <- es_vars_all[[var_name]]$share
  
  # run model
  formula <- as.formula(paste0(var_name,
          " ~ i(year, ever_exposed, ref = 2015) | MunicipalCode + state^year"))
  model <- feols(formula, data = municipal_supplier, vcov = ~MunicipalCode)
  
  # plot
  p   <- plot_es(model, label, share = shr)
  
  # save
  filename <- file.path(EVENT_DIR, paste0("es_", var_name, ".pdf"))
  ggsave(filename, p, width = 6, height = 4, device = "pdf")
  
  cat("Saved:", filename, "\n")
}


# 3.1.2 Municipal Event Study: Exposure-intensity ------------------------------
# We use IV_baseline_ever as continuous interaction instead of binary 
# ever_exposed. This is a "dynamic reduced-form" because each year coefficient 
# captures the effect of a one-unit increase in predicted baseline exposure
# (IV_baseline_ever) on the outcome.

municipal_supplier <- municipal_supplier %>%
  group_by(MunicipalCode) %>%
  mutate(IV_baseline_ever = max(IV_baseline_ever, na.rm = TRUE)) %>%
  ungroup()

# # We could also standardize IV_baseline_ever so coefficients are more 
# interpretable
# # (1 SD increase in baseline predicted exposure)
# municipal_supplier <- municipal_supplier %>%
#   mutate(IV_baseline_ever_std = as.numeric(scale(IV_baseline_ever)))

# function to plot exposure-intensity event study
plot_es_intensity <- function(model, title, share = FALSE) {
  coef_df <- broom::tidy(model, conf.int = TRUE) %>%
    filter(str_detect(term, "year::")) %>%
    mutate(year = as.integer(str_extract(term, "\\d{4}"))) %>%
    bind_rows(data.frame(
      term      = "ref",
      year      = 2015,
      estimate  = 0,
      conf.low  = 0,
      conf.high = 0,
      std.error = NA, statistic = NA, p.value = NA
    ))
  
  p <- ggplot(coef_df, aes(x = year, y = estimate)) +
    geom_hline(yintercept = 0, linetype = "dashed", 
               color = cb_palette["grey"]) +
    geom_vline(xintercept = 2015, linetype = "dashed", 
               color = cb_palette["red"]) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                  width = 0.2, color = cb_palette["teal"], linewidth = 0.7) +
    geom_point(color = cb_palette["teal"], size = 3) +
    scale_x_continuous(breaks = seq(2013, 2022, by = 1)) +
    scale_y_continuous(labels = comma_format(accuracy = 1)) +
    labs(title = NULL, x = NULL, y = NULL) +
    theme_classic(base_family = "Helvetica") +
    theme(
      axis.title.y  = element_text(size = 14),
      axis.text     = element_text(size = 14),
      axis.text.x   = element_text(angle = 45, hjust = 1),
      panel.grid    = element_blank(),
      plot.margin   = margin(10, 10, 10, 10)
    )
  
  if (share) {
    p <- p + scale_y_continuous(labels = number_format(accuracy = 0.001))
  }
  
  return(p)
}

# save directory for intensity event studies
INTENSITY_DIR <- file.path(EVENT_DIR, "intensity")
dir.create(INTENSITY_DIR, showWarnings = FALSE)

# run and save the same outcome list as the binary event studies
for (var_name in names(es_vars_all)) {
  label <- es_vars_all[[var_name]]$label
  shr   <- es_vars_all[[var_name]]$share
  
  # exposure-intensity: i(year, IV_baseline_ever, ref = 2015)
  formula <- as.formula(paste0(
    var_name,
    " ~ i(year, IV_baseline_ever, ref = 2015) | MunicipalCode + state^year"
  ))
  model <- feols(formula, data = municipal_supplier, vcov = ~MunicipalCode)
  
  # plot
  p <- plot_es_intensity(model, label, share = shr)
  
  # save
  filename <- file.path(INTENSITY_DIR, paste0("es_intensity_", 
                                              var_name, ".pdf"))
  ggsave(filename, p, width = 6, height = 4, device = "pdf")
  
  cat("Saved:", filename, "\n")
}

# 3.2 SLAUGHTERHOUSE EVENT STUDY -----------------------------------------------

# For each year company calculate:
# 1) the number of sellers with high_volume == 1 and high_volume == 0,
# 2) the sum of head_tot, head_male, head_0_12_male, head_13_24_male,
#    head_25_36_male, head_36plus_male, and the same variables  
#    considering only high_volume == 1 sellers.

municipal_trans %>%
  filter(ever_approved == 1) %>%
  distinct(CompanyCnpjId) %>%
  nrow()

company_exposure <- municipal_trans %>%
  filter(!is.na(CompanyCnpjId), CompanyCnpjId != -1) %>%
  group_by(year, CompanyCnpjId) %>%
  summarise(
    #Approved variables
    approved      = max(approved,      na.rm = TRUE),
    # number of seller municipalities
    n_hv_fixed    = sum(n_high_volume_fixed > 0,   na.rm = TRUE),
    n_not_hv_fixed = sum(n_high_volume_fixed == 0, na.rm = TRUE),
    n_hv_varying    = sum(n_high_volume_varying > 0,   na.rm = TRUE),
    n_not_hv_varying = sum(n_high_volume_varying == 0, na.rm = TRUE),
    
    # totals — all sellers
    head_tot      = sum(head_tot,      na.rm = TRUE),
    head_male     = sum(head_male,     na.rm = TRUE),
    head_0_12_male   = sum(head_0_12_male,   na.rm = TRUE),
    head_13_24_male  = sum(head_13_24_male,  na.rm = TRUE),
    head_25_36_male  = sum(head_25_36_male,  na.rm = TRUE),
    head_36plus_male = sum(head_36plus_male, na.rm = TRUE),
    head_u24_male    = sum(head_u24_male,    na.rm = TRUE),
    head_u36_male    = sum(head_u36_male,    na.rm = TRUE),
    
    # totals — high-volume fixed sellers only
    head_tot_hv_fixed        = sum(head_tot_hv_fixed,        na.rm = TRUE),
    head_male_hv_fixed       = sum(head_male_hv_fixed,       na.rm = TRUE),
    head_0_12_male_hv_fixed  = sum(head_0_12_male_hv_fixed,  na.rm = TRUE),
    head_13_24_male_hv_fixed = sum(head_13_24_male_hv_fixed, na.rm = TRUE),
    head_25_36_male_hv_fixed = sum(head_25_36_male_hv_fixed, na.rm = TRUE),
    head_36plus_male_hv_fixed = sum(head_36plus_male_hv_fixed, na.rm = TRUE),
    head_u24_male_hv_fixed   = sum(head_u24_male_hv_fixed,   na.rm = TRUE),
    head_u36_male_hv_fixed   = sum(head_u36_male_hv_fixed,   na.rm = TRUE),
    
    # totals — high-volume varying sellers only
    head_tot_hv_varying        = sum(head_tot_hv_varying,        na.rm = TRUE),
    head_male_hv_varying       = sum(head_male_hv_varying,       na.rm = TRUE),
    head_0_12_male_hv_varying  = sum(head_0_12_male_hv_varying,  na.rm = TRUE),
    head_13_24_male_hv_varying = sum(head_13_24_male_hv_varying, na.rm = TRUE),
    head_25_36_male_hv_varying = sum(head_25_36_male_hv_varying, na.rm = TRUE),
    head_36plus_male_hv_varying = sum(head_36plus_male_hv_varying, na.rm = TRUE),
    head_u24_male_hv_varying   = sum(head_u24_male_hv_varying,   na.rm = TRUE),
    head_u36_male_hv_varying   = sum(head_u36_male_hv_varying,   na.rm = TRUE),
    
    .groups = "drop"
  )

company_exposure <- company_exposure %>%
  mutate(
    # age shares — all sellers
    pct_0_12   = if_else(head_male == 0, 0, head_0_12_male   / head_male),
    pct_13_24  = if_else(head_male == 0, 0, head_13_24_male  / head_male),
    pct_25_36  = if_else(head_male == 0, 0, head_25_36_male  / head_male),
    pct_36plus = if_else(head_male == 0, 0, head_36plus_male / head_male),
    # age shares — high-volume fixed sellers
    pct_0_12_hv_fixed   = if_else(head_male_hv_fixed == 0, 0,
                              head_0_12_male_hv_fixed   / head_male_hv_fixed),
    pct_13_24_hv_fixed  = if_else(head_male_hv_fixed == 0, 0,
                              head_13_24_male_hv_fixed  / head_male_hv_fixed),
    pct_25_36_hv_fixed  = if_else(head_male_hv_fixed == 0, 0,
                              head_25_36_male_hv_fixed  / head_male_hv_fixed),
    pct_36plus_hv_fixed = if_else(head_male_hv_fixed == 0, 0,
                              head_36plus_male_hv_fixed / head_male_hv_fixed),
    # age shares — high-volume varying sellers
    pct_0_12_hv_varying   = if_else(head_male_hv_varying == 0, 0,
                            head_0_12_male_hv_varying   / head_male_hv_varying),
    pct_13_24_hv_varying  = if_else(head_male_hv_varying == 0, 0,
                            head_13_24_male_hv_varying  / head_male_hv_varying),
    pct_25_36_hv_varying  = if_else(head_male_hv_varying == 0, 0,
                            head_25_36_male_hv_varying  / head_male_hv_varying),
    pct_36plus_hv_varying = if_else(head_male_hv_varying == 0, 0,
                            head_36plus_male_hv_varying / head_male_hv_varying)
  )

es_vars_slaughter <- list(
  # number of high-volume sellers
  n_hv_fixed         = list(label = "Number of high-volume sellers (fixed)",    
                            share = FALSE),
  n_hv_varying       = list(label = "Number of high-volume sellers (varying)",    
                            share = FALSE),
  # totals — all sellers
  head_tot           = list(label = "Total head", share = FALSE),
  head_male          = list(label = "Male head",  share = FALSE),
  head_13_24_male    = list(label = "Head 13--24 months",   share = FALSE),
  head_25_36_male    = list(label = "Head 25--36 months",   share = FALSE),
  head_36plus_male   = list(label = "Head above 36 months", share = FALSE),
  # totals — high-volume fixed sellers only
  head_tot_hv_fixed        = list(label = "Total head (high-volume)",
                                  share = FALSE),
  head_male_hv_fixed       = list(label = "Male head (high-volume)",
                                  share = FALSE),
  head_13_24_male_hv_fixed = list(label = "Head 13--24 months (high-volume)",
                                  share = FALSE),
  head_25_36_male_hv_fixed = list(label = "Head 25--36 months (high-volume)",
                                  share = FALSE),
  head_36plus_male_hv_fixed = list(label = "Head above 36 months (high-volume)",
                                   share = FALSE),
  # age shares — all sellers
  pct_13_24          = list(label = "Share 13--24 months",
                            share = TRUE),
  pct_25_36          = list(label = "Share 25--36 months",
                            share = TRUE),
  pct_36plus         = list(label = "Share above 36 months",
                            share = TRUE),
  # age shares — high-volume fixed sellers
  pct_13_24_hv_fixed  = list(label = "Share 13--24 months (high-volume)",
                             share = TRUE),
  pct_25_36_hv_fixed  = list(label = "Share 25--36 months (high-volume)",
                             share = TRUE),
  pct_36plus_hv_fixed = list(label = "Share above 36 months (high-volume)",
                             share = TRUE)
)

# 3.2.1 Event Study: t_0 is approval year --------------------------------------
# 1. first year approved
approval_year <- company_exposure %>%
  filter(approved == 1) %>%
  group_by(CompanyCnpjId) %>%
  summarise(approval_year = min(year), .groups = "drop")

# 2. merge and create time-to-treatment
company_exposure <- company_exposure %>%
  left_join(approval_year, by = "CompanyCnpjId") %>%
  mutate(
    ever_approved = if_else(is.na(approval_year), 0L, 1L),
    time_to_treat = if_else(is.na(approval_year), -999L, 
                            as.integer(year - approval_year))
  )

# 3. Bin time-to-treatment: cap pre-treatment at -6 and post-treatment at 3

company_exposure <- company_exposure %>%
  mutate(time_to_treat_binned = case_when(
    time_to_treat == -999 ~ -999L,
    time_to_treat <= -6   ~ -6L,
    time_to_treat >= 3    ~ 3L,
    TRUE                  ~ time_to_treat
  ))

# function to plot event study — staggered adoption (time_to_treat)
plot_es_slaughter <- function(model, share = FALSE) {
  coef_df <- broom::tidy(model, conf.int = TRUE) %>%
    filter(str_detect(term, "time_to_treat_binned::")) %>%
    mutate(rel_year = as.integer(str_extract(term, "-?\\d+"))) %>%
    bind_rows(data.frame(
      term      = "ref",
      rel_year  = -1,
      estimate  = 0,
      conf.low  = 0,
      conf.high = 0,
      std.error = NA, statistic = NA, p.value = NA
    ))
  
  p <- ggplot(coef_df, aes(x = rel_year, y = estimate)) +
    geom_hline(yintercept = 0, linetype = "dashed", 
               color = cb_palette["grey"]) +
    geom_vline(xintercept    = -1, linetype = "dashed", 
               color = cb_palette["red"]) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                  width = 0.2, color = cb_palette["teal"], linewidth = 0.7) +
    geom_point(color = cb_palette["teal"], size = 3) +
    scale_x_continuous(breaks = sort(unique(coef_df$rel_year))) +
    scale_y_continuous(labels = comma_format(accuracy = 1)) +
    labs(title = NULL, x = "Years relative to approval", y = NULL) +
    theme_classic(base_family = "Helvetica") +
    theme(
      axis.title.x     = element_text(size = 14),
      axis.text        = element_text(size = 14),
      axis.text.x      = element_text(angle = 45, hjust = 1),
      panel.grid       = element_blank(),
      plot.margin      = margin(10, 10, 10, 10)
    )
  
  if (share) {
    p <- p + scale_y_continuous(labels = number_format(accuracy = 0.001))
  }
  
  return(p)
}

# 4. run and save one image per outcome
for (var_name in names(es_vars_slaughter)) {
  label <- es_vars_slaughter[[var_name]]$label
  shr <- es_vars_slaughter[[var_name]]$share
  
  # run model
  formula <- as.formula(paste0(
    var_name,
    " ~ i(time_to_treat_binned, ref = c(-1, -999)) | CompanyCnpjId + year"
  ))
  model <- feols(formula, data = company_exposure, cluster = ~CompanyCnpjId)
  
  # plot
  p   <- plot_es_slaughter(model, share = shr)
  
  # save
  filename <- file.path(EVENT_DIR, paste0("SLAUGHTER_ES_t0_approval_year_", 
                                          var_name, ".pdf"))
  ggsave(filename, p, width = 6, height = 4, device = "pdf")
  
  cat("Saved:", filename, "\n")
}

company_exposure %>%
  filter(ever_approved == 1) %>%
  count(time_to_treat) %>%
  arrange(time_to_treat)


# 3.2.2 Event Study: t_0 = 2015 for all ----------------------------------------
# 1. create time-to-treatment
company_exposure <- company_exposure %>%
  mutate(time_to_treat_2015 = year - 2015)

plot_es_slaughter_2015 <- function(model, share = FALSE) {
  coef_df <- broom::tidy(model, conf.int = TRUE) %>%
    filter(str_detect(term, "year::")) %>%
    mutate(plot_year = as.integer(str_extract(term, "\\d{4}"))) %>%
    bind_rows(data.frame(
      term      = "ref",
      plot_year = 2015,
      estimate  = 0,
      conf.low  = 0,
      conf.high = 0,
      std.error = NA, statistic = NA, p.value = NA
    ))
  
  p <- ggplot(coef_df, aes(x = plot_year, y = estimate)) +
    geom_hline(yintercept = 0, linetype = "dashed",
               color = cb_palette["grey"]) +
    geom_vline(xintercept = 2015, linetype = "dashed",
               color = cb_palette["red"]) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                  width = 0.2, color = cb_palette["teal"], linewidth = 0.7) +
    geom_point(color = cb_palette["teal"], size = 3) +
    scale_x_continuous(breaks = seq(2013, 2022, by = 1)) +
    scale_y_continuous(labels = comma_format(accuracy = 1)) +
    labs(x = NULL, y = NULL) +
    theme_classic(base_family = "Helvetica") +
    theme(
      axis.text      = element_text(size = 14),
      axis.text.x    = element_text(angle = 45, hjust = 1),
      panel.grid     = element_blank(),
      plot.margin    = margin(10, 10, 10, 10)
    )
  
  if (share) {
    p <- p + scale_y_continuous(labels = number_format(accuracy = 0.001))
  }
  
  return(p)
}

# 2. run and save one image per outcome
for (var_name in names(es_vars_slaughter)) {
  label <- es_vars_slaughter[[var_name]]$label
  shr <- es_vars_slaughter[[var_name]]$share
  
  # run model
  formula <- as.formula(paste0(
    var_name,
    " ~ i(year, ever_approved, ref = 2015) | CompanyCnpjId + year"
  ))
  model <- feols(formula, data = company_exposure, cluster = ~CompanyCnpjId)
  
  # plot
  p <- plot_es_slaughter_2015(model, share = shr)
  
  # save
  filename <- file.path(EVENT_DIR, paste0("SLAUGHTER_ES_t0_2015_",
                                          var_name, ".pdf"))
  ggsave(filename, p, width = 6, height = 4, device = "pdf")
  
  cat("Saved:", filename, "\n")
}


# SECTION 4: SLAUGHTERHOUSE APPROVAL TRENDS ------------------------------------

state_palette <- c(
  "PA" = unname(cb_palette["magenta"]),
  "MT" = unname(cb_palette["orange"]),
  "GO" = unname(cb_palette["blue"])
)
# 4.1 PURCHASES BY CHINA-APPROVED SLAUGHTERHOUSES (BY YEAR AND STATE) ----------

# identify slaughterhouses that have ever been approved for export
ever_approved <- municipal_trans %>%
  group_by(SIF) %>%
  summarise(ever_approved = any(approved == 1)) %>%
  filter(ever_approved) %>%
  pull(SIF)

# total purchases by state and year, restricted to ever-approved slaughterhouses
purchases_approval <- municipal_trans %>%
  select(ExporterMunicipalCode, CompanyCnpjId, year, SIF, head_tot, 
         approved) %>%
  filter(year > 2012, SIF %in% ever_approved) %>%
  mutate(
    tot_purchased = head_tot * approved,
    state         = substr(ExporterMunicipalCode, 1, 2)
  ) %>%
  filter(state %in% c('15', '51', '52'), year < 2023) %>%
  mutate(
    state = recode_factor(state, `15` = "PA", `51` = "MT", `52` = "GO")
  ) %>%
  filter(!(state == "MT" & year > 2018))

purchases_approval2 <- purchases_approval %>%
  mutate(tot_purchased = replace(tot_purchased, is.na(tot_purchased), 0)) %>%
  group_by(year, state) %>%
  summarise(total_purchased = sum(tot_purchased), .groups = "drop") %>%
  mutate(state = factor(state, levels = c("PA", "MT", "GO")))

purchases_plot <- ggplot(purchases_approval2,
                         aes(x = year, y = total_purchased,
                             color = state, shape = state,
                             linetype = state, group = state)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = cb_palette["grey"]) +
  #geom_vline(xintercept = 2014, linetype = "dashed", color = cb_palette["red"]) +
  #geom_vline(xintercept = 2015, linetype = "dashed", color = cb_palette["red"]) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_color_manual(values = state_palette, na.value = "black") +
  scale_shape_manual(values = c("PA" = 15, "MT" = 17, "GO" = 16)) +
  scale_linetype_manual(values = c("PA" = "dotted", "MT" = "dashed", 
                                   "GO" = "solid")) +
  scale_y_continuous(labels = comma_format(accuracy = 1)) +
  scale_x_continuous(breaks = seq(min(purchases_approval2$year),
                                  max(purchases_approval2$year), by = 1)) +
  labs(x = NULL, y = NULL) + #"Cattle Purchased by\nChina-Approved Slaughterhouses"
  theme_classic(base_family = "Helvetica") +
  theme(
    #axis.title.y  = element_text(size = 14),
    axis.text     = element_text(size = 14),
    axis.text.x   = element_text(angle = 45, hjust = 1),
    panel.grid    = element_blank(),
    legend.title  = element_blank(),
    legend.text   = element_text(size = 14),
    plot.margin   = margin(10, 10, 10, 10)
  )

ggsave(file.path(APPROVAL_DIR, "purchases_by_approved_slaughterhouses.pdf"),
       purchases_plot, width = 6, height = 4, device = "pdf")
ggsave(file.path(APPROVAL_DIR, "purchases_by_approved_slaughterhouses.png"),
       purchases_plot, width = 6, height = 4, dpi = 300)

cat("Saved:", file.path(APPROVAL_DIR, 
                        "purchases_by_approved_slaughterhouses.pdf"), "\n")

# 4.2 APPROVED SLAUGHTERHOUSES BY YEAR (CUMULATIVE) ----------------------------

expor_slaughterhouses_mapa <- read_excel(
  file.path(DATA_DIR, "Relation _ slaughterhouses _ enabled_adj.xlsx")
) %>%
  mutate(MunicipalCode = as.integer(MunicipalCode)) %>%
  filter(State %in% c("PA", "GO", "MT")) %>%
  select(State, Municipality, MunicipalCode, Establishment, SIF, 
         Year_Qualification)

years <- 2013:2022

cumulative_df <- expor_slaughterhouses_mapa %>%
  select(State, SIF, Year_Qualification) %>%
  mutate(Year_Qualification = ifelse(Year_Qualification < 2015, 2015,
                                     Year_Qualification)) %>%
  group_by(State) %>%
  summarise(SIFs = list(SIF), Years = list(Year_Qualification),
            .groups = "drop") %>%
  rowwise() %>%
  mutate(cum_counts = list(sapply(years,
                                  function(y) sum(unlist(Years) <= y)))) %>%
  unnest(cols = c(cum_counts)) %>%
  ungroup() %>%
  mutate(Year = rep(years, times = n_distinct(State)),
         Approved = cum_counts) %>%
  select(State, Year, Approved) %>%
  mutate(State = factor(State, levels = c("PA", "MT", "GO")))

slaughterhouse_plot <- ggplot(cumulative_df,
                              aes(x = Year, y = Approved,
                                  color = State, shape = State,
                                  linetype = State)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = cb_palette["grey"]) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = years) +
  scale_y_continuous(labels = comma_format(accuracy = 1)) +
  scale_color_manual(values = state_palette, na.value = "black") +
  scale_shape_manual(values = c("PA" = 15, "MT" = 17, "GO" = 16)) +
  scale_linetype_manual(values = c("PA" = "dotted", "MT" = "dashed", 
                                   "GO" = "solid")) +
  labs(x = NULL, y = NULL) + #"Approved Slaughterhouses"
  theme_classic(base_family = "Helvetica") +
  theme(
    #axis.title.y  = element_text(size = 14),
    axis.text     = element_text(size = 14),
    axis.text.x   = element_text(angle = 45, hjust = 1),
    panel.grid    = element_blank(),
    legend.title  = element_blank(),
    legend.text   = element_text(size = 14),
    plot.margin   = margin(10, 10, 10, 10)
  )

ggsave(file.path(APPROVAL_DIR, "approved_slaughterhouses_cumulative.pdf"),
       slaughterhouse_plot, width = 6, height = 4, device = "pdf")
ggsave(file.path(APPROVAL_DIR, "approved_slaughterhouses_cumulative.png"),
       slaughterhouse_plot, width = 6, height = 4, dpi = 300)

cat("Saved:", file.path(APPROVAL_DIR, 
                        "approved_slaughterhouses_cumulative.pdf"), "\n")



# SECTION 5: IMPORTS BY COUNTRY GRAPH ------------------------------------------

# 1. Load the imports data
df_exports_raw <- read.csv(
  file.path(DATA_DIR, "V_EXPORTACAO_GERAL_2002-01_2022-12_DT20260702.csv"),
  sep = ";",
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
)

# 2. Clean country names and aggregate by year-country
df_country_year <- df_exports_raw %>%
  mutate(
    country = str_trim(str_remove_all(Países, "\n"))
  ) %>%
  group_by(Ano, country) %>%
  summarise(
    kg_net = sum(Quilograma.Líquido, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(tons = kg_net / 1000) %>%
  rename(year = Ano)

n_distinct(df_country_year$country)
range(df_country_year$year)

# 3. Define EU member countries
# Note: using Portuguese names as they appear in the raw data.
# United Kingdom is intentionally excluded (Brexit) and grouped separately
# under "Others" instead of EU.
eu_countries <- c(
  "Alemanha", "Áustria", "Bélgica", "Bulgária", "Chipre", "Croácia",
  "Dinamarca", "Eslováquia", "Eslovênia", "Espanha", "Estônia", "Finlândia",
  "França", "Grécia", "Hungria", "Irlanda", "Itália", "Letônia", "Lituânia",
  "Luxemburgo", "Malta", "Países Baixos (Holanda)", "Polônia", "Portugal",
  "República Tcheca", "Romênia", "Suécia"
)

# 4. Assign each country to its final group
df_plot <- df_country_year %>%
  mutate(
    country_group_en = case_when(
      country == "China"            ~ "China",
      country == "Egito"            ~ "Egypt",
      country == "Hong Kong"        ~ "Hong Kong",
      country == "Estados Unidos"   ~ "United States",
      country == "Rússia"           ~ "Russia",
      country %in% eu_countries     ~ "European Union",
      TRUE                          ~ "Others"
    )
  ) %>%
  group_by(year, country_group_en) %>%
  summarise(tons = sum(tons), .groups = "drop")

unique(df_plot$country_group_en)

# 5. Set stacking order (China at the base)
group_order <- c(
  "China", "Others", "United States", "Egypt", "Hong Kong", "European Union", 
  "Russia"
)

df_plot <- df_plot %>%
  mutate(country_group_en = factor(country_group_en, levels = group_order))

# Sanity check: totals should match df_country_year overall total
sum(df_plot$tons)
sum(df_country_year$tons)

# 6. Define color palette for the 7 groups
imports_palette <- c(
  "China"           = unname(cb_palette["red"]),
  "Others"          = unname(cb_palette["grey"]),
  "United States"   = unname(cb_palette["blue"]),
  "Egypt"           = unname(cb_palette["orange"]),
  "Hong Kong"       = unname(cb_palette["teal"]),
  "European Union"  = unname(cb_palette["magenta"]),
  "Russia"          = unname(cb_palette["cyan"])
)

# 7. Plot: stacked bar chart of imports by country
imports_plot <- ggplot(df_plot, aes(x = year, y = tons, 
                                    fill = country_group_en)) +
  geom_col(position = "stack", width = 0.7, color = NA, linewidth = 0) +
  scale_fill_manual(values = imports_palette, na.value = "black") +
  scale_x_continuous(breaks = seq(2002, 2022, by = 2)) +
  scale_y_continuous(labels = comma_format(accuracy = 1)) +
  labs(x = NULL, y = "Brazilian beef exports (metric tons)") +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_classic(base_family = "Helvetica") +
  theme(
    axis.title.y     = element_text(size = 14, margin = margin(r = 12)),
    axis.text        = element_text(size = 14),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    panel.grid       = element_blank(),
    legend.position  = "bottom",
    legend.title     = element_blank(),
    legend.text      = element_text(size = 12),
    legend.margin    = margin(t = 10, b = 5),
    legend.box.margin = margin(t = 5, r = 10, b = 5, l = 10),
    plot.margin      = margin(t = 15, r = 20, b = 10, l = 15)
  )

# 8. Save
ggsave(file.path(APPROVAL_DIR, "imports_by_country.pdf"),
       imports_plot, width = 9, height = 6, device = "pdf")
ggsave(file.path(APPROVAL_DIR, "imports_by_country.png"),
       imports_plot, width = 9, height = 6, dpi = 300)

cat("Saved:", file.path(APPROVAL_DIR, "imports_by_country.pdf"), "\n")


# 9. China's share of total Brazilian beef exports: 2012 vs 2022 
china_share <- df_country_year %>%
  filter(year %in% c(2012, 2022)) %>%
  group_by(year) %>%
  summarise(
    china_tons = sum(tons[country == "China"]),
    total_tons = sum(tons),
    china_share_pct = 100 * china_tons / total_tons,
    .groups = "drop"
  )

print(china_share)

# SECTION 6: DOMESTIC CONSUMPTION VS EXPORTS (USDA PSD) ------------------------
# Data source: USDA FAS PSD Online (Production, Supply and Distribution).
# Commodity: Meat, Beef and Veal. Country: Brazil.
# Original units: 1,000 metric tons, carcass weight equivalent (CWE).
# Converted to metric tons (CWE) by multiplying by 1,000.
# Downloaded from https://apps.fas.usda.gov/psdonline/app/index.html

# 1. Load data
df_psd_raw <- read.csv(file.path(DATA_DIR, 
                                 "usda_psd_beef_veal_brazil_2002_2022.csv"))

# 2. Convert from 1,000 metric tons to metric tons
df_psd_raw <- df_psd_raw %>%
  mutate(across(c(Production, Imports, Total.Supply, Exports,
                  Domestic.Consumption), ~ .x * 1000))

# 3. Reshape to long format for stacking
df_psd_plot <- df_psd_raw %>%
  select(Year, Exports, Domestic.Consumption) %>%
  rename(
    year = Year,
    `Domestic Consumption` = Domestic.Consumption
  ) %>%
  pivot_longer(
    cols      = c(Exports, `Domestic Consumption`),
    names_to  = "category",
    values_to = "value_mt"
  )

# 4. Set stacking order (Domestic Consumption at the base)
psd_order <- c("Domestic Consumption", "Exports")

df_psd_plot <- df_psd_plot %>%
  mutate(category = factor(category, levels = psd_order))

# Sanity check: stacked total should match Total Supply 
check_totals <- df_psd_plot %>%
  group_by(year) %>%
  summarise(stacked_total = sum(value_mt), .groups = "drop") %>%
  left_join(df_psd_raw %>% select(Year, Total.Supply), by = c("year" = "Year"))

print(check_totals)

# 5. Define color palette
psd_palette <- c(
  "Domestic Consumption" = unname(cb_palette["grey"]),
  "Exports"               = unname(cb_palette["red"])
)

# 6. Plots
# 6.1: stacked bar chart of supply use
psd_plot <- ggplot(df_psd_plot, aes(x = year, y = value_mt, fill = category)) +
  geom_col(position = "stack", width = 0.7, color = NA, linewidth = 0) +
  scale_fill_manual(values = psd_palette, na.value = "black") +
  scale_x_continuous(breaks = seq(2002, 2022, by = 2)) +
  scale_y_continuous(labels = comma_format(accuracy = 1)) +
  labs(x = NULL, y = "Brazilian beef supply (metric tons, CWE)") +
  guides(fill = guide_legend(nrow = 1, byrow = TRUE)) +
  theme_classic(base_family = "Helvetica") +
  theme(
    axis.title.y      = element_text(size = 14, margin = margin(r = 12)),
    axis.text         = element_text(size = 14),
    axis.text.x       = element_text(angle = 45, hjust = 1),
    panel.grid        = element_blank(),
    legend.position   = "bottom",
    legend.title      = element_blank(),
    legend.text       = element_text(size = 12),
    legend.margin     = margin(t = 10, b = 5),
    legend.box.margin = margin(t = 5, r = 10, b = 5, l = 10),
    plot.margin       = margin(t = 15, r = 20, b = 10, l = 15)
  )



# 6.2: 100% stacked bar chart of supply use share
psd_plot_pct <- ggplot(df_psd_plot, aes(x = year, y = value_mt, 
                                        fill = category)) +
  geom_col(position = "fill", width = 0.7, color = NA, linewidth = 0) +
  scale_fill_manual(values = psd_palette, na.value = "black") +
  scale_x_continuous(breaks = seq(2002, 2022, by = 2)) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(x = NULL, y = "Share of Brazilian beef supply") +
  guides(fill = guide_legend(nrow = 1, byrow = TRUE)) +
  theme_classic(base_family = "Helvetica") +
  theme(
    axis.title.y      = element_text(size = 14, margin = margin(r = 12)),
    axis.text         = element_text(size = 14),
    axis.text.x       = element_text(angle = 45, hjust = 1),
    panel.grid        = element_blank(),
    legend.position   = "bottom",
    legend.title      = element_blank(),
    legend.text       = element_text(size = 12),
    legend.margin     = margin(t = 10, b = 5),
    legend.box.margin = margin(t = 5, r = 10, b = 5, l = 10),
    plot.margin       = margin(t = 15, r = 20, b = 10, l = 15)
  )


# 7. Save
ggsave(file.path(APPROVAL_DIR, "domestic_consumption_vs_exports.pdf"),
       psd_plot, width = 9, height = 6, device = "pdf")
ggsave(file.path(APPROVAL_DIR, "domestic_consumption_vs_exports.png"),
       psd_plot, width = 9, height = 6, dpi = 300)

cat("Saved:", file.path(APPROVAL_DIR, "domestic_consumption_vs_exports.pdf"),
    "\n")

ggsave(file.path(APPROVAL_DIR, "domestic_consumption_vs_exports_pct.pdf"),
       psd_plot_pct, width = 9, height = 6, device = "pdf")
ggsave(file.path(APPROVAL_DIR, "domestic_consumption_vs_exports_pct.png"),
       psd_plot_pct, width = 9, height = 6, dpi = 300)

cat("Saved:", file.path(APPROVAL_DIR, 
                        "domestic_consumption_vs_exports_pct.pdf"), "\n")

# Table: share of Domestic Consumption vs Exports, 2012-2022
psd_share_table <- df_psd_plot %>%
  filter(year >= 2012, year <= 2022) %>%
  group_by(year) %>%
  mutate(share = value_mt / sum(value_mt)) %>%
  ungroup() %>%
  select(year, category, share) %>%
  pivot_wider(names_from = category, values_from = share)

psd_share_table_fmt <- psd_share_table %>%
  mutate(across(c(`Domestic Consumption`, Exports), ~percent(.x, 
                                                             accuracy = 1)))

print(psd_share_table_fmt, n = Inf)

# Growth in total Brazilian beef export volume, 2014 to 2022
# 1. Quantify how much total export volume (all destination countries)
# grew between 2014 (the year China lifted its import ban) and 2022 (end of
# our sample period).

export_volume_growth <- df_country_year %>%
  filter(year %in% c(2014, 2022)) %>%        
  group_by(year) %>%
  summarise(total_tons = sum(tons), .groups = "drop") 

print(export_volume_growth)

# Compute the percentage growth between the two years
export_growth_pct <- export_volume_growth %>%
  summarise(
    tons_2014 = total_tons[year == 2014],
    tons_2022 = total_tons[year == 2022],
    growth_pct = 100 * (tons_2022 - tons_2014) / tons_2014
  )

print(export_growth_pct)

# Shares of Russia, Hong Kong, and Egypt in total Brazilian beef exports, 2012
shares_2012 <- df_country_year %>%
  filter(year == 2012, country %in% c("Rússia", "Hong Kong", "Egito", 
                                      "China")) %>%
  mutate(total_2012 = 
           sum(df_country_year$tons[df_country_year$year == 2012])) %>%
  mutate(share_pct = 100 * tons / total_2012) %>%
  select(country, tons, share_pct) %>%
  arrange(desc(tons))

print(shares_2012)

# Compare: China's 2022 export volume vs. Brazil's TOTAL export volume in 2012
china_2022_vs_total_2012 <- tibble(
  china_2022_tons = df_country_year %>% filter(year == 2022, 
                                        country == "China") %>% pull(tons),
  brazil_total_2012_tons = df_country_year %>% filter(year == 2012) %>%
    summarise(sum(tons)) %>% pull()
)

print(china_2022_vs_total_2012)
