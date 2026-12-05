library(fixest)
library(dplyr)
library(tidyr)
library(ggplot2)
library(readxl)
library(ssBartik)
library(knitr)
library(kableExtra)
library(sf)

# Working directory ------------------------------------------------------------
setwd("~/Code/brazil_beef_exports_to_china")
output_DIR <- "Data/output/"
DATA_DIR <- "Data/"
RESULTS_ROBU <- "Results/mun_robustness/"
WEIGHTS_DIR <- "Images/rotemberg_weights/"
MAPS_DIR <- "Images/maps/"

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


# SECTION 1: LOAD DATA ---------------------------------------------------------

load(file.path(output_DIR, "municipal_trans.Rdata"))# municipality x SIF x year
load(file.path(output_DIR, "municipal_main.Rdata")) # municipality outcomes

export_approval_list <- read_excel(file.path(DATA_DIR,
                        "Relation _ slaughterhouses _ enabled_adj.xlsx")) %>%
  mutate(MunicipalCode = as.integer(MunicipalCode))
load(file.path(output_DIR, "all_mun_shapes.Rdata"))
# load DF shapefile
df_mun <- st_read("Data/shapefiles/DF_Municipios_2025/DF_Municipios_2025.shp")

# SECTION 2: PREPARE SHIFT-SHARE INPUTS ----------------------------------------

# The shift-share IV is:
# IV_baseline_it = sum_k ( baseline_share_ik * approved_kt )
# where:
#   baseline_share_ik = share of municipality i's 2014 cattle supply to SIF k
#   approved_kt       = 1 if SIF k was approved to export to China by year t
#
# For Rotemberg weights we need:
#   shares : municipality x SIF, fixed at 2014 (time-invariant)
#   shocks : SIF x year (approved varies over time)
#   data   : municipality x year outcomes

# 2.1 Shares -------------------------------------------------------------------
# baseline_share was constructed at municipality x CNPJ level. So we need to sum
# within municipality x SIF to get SIF-level shares
shares_long <- municipal_trans %>%
  filter(SIF > 0, !is.na(SIF), year == 2014) %>%
  group_by(MunicipalCode, SIF) %>%
  summarise(share = sum(baseline_share, na.rm = TRUE), .groups = "drop") %>%
  # add residual "sector" (SIF = 0) for non-SIFs slaughterhouses
  # these plants have no SIF registration and cannot export.
  # So their shock is always 0
  bind_rows(
    municipal_trans %>%
      filter(SIF > 0, !is.na(SIF), year == 2014) %>%
      group_by(MunicipalCode) %>%
      summarise(share = 1 - sum(baseline_share, na.rm = TRUE),
                .groups = "drop") %>%
      mutate(SIF = 0L)
  ) %>%
  rename(location = MunicipalCode, sector = SIF)

# check shares sum to 1
shares_long %>%
  group_by(location) %>%
  summarise(sum_share = sum(share)) %>%
  summary()

# 2.2 Shocks -------------------------------------------------------------------
# A shock is defined as an indicator equal to one if SIF j was approved to
# export beef to China by year t (cumulative: once approved, always approved).
# The shock panel covers all SIFs present in the 2014 baseline shares,
# crossed with all years in the panel (2013-2022).
years_in_panel <- 2013:2022

# All SIFs with a positive baseline share (excludes the non-SIFs slaughterhouses)
all_sifs <- shares_long %>% filter(sector > 0) %>% distinct(sector)

shocks_panel <- all_sifs %>%
  rename(SIF = sector) %>%
  # Step 1: create a balanced SIF x year grid (all SIFs x all years)
  crossing(time = years_in_panel) %>%
  # Step 2: merge approval status from municipal_trans
  # SIFs absent in a given year (e.g. MT SIFs after 2018) get NA here
  left_join(
    municipal_trans %>%
      filter(SIF > 0, !is.na(SIF)) %>%
      distinct(SIF, year, approved) %>%
      rename(time = year),
    by = c("SIF", "time")
  ) %>%
  # Step 3: replace NA with 0 (treats missing years as not yet approved)
  mutate(shock = coalesce(approved, 0L)) %>%
  select(sector = SIF, time, shock) %>%
  # Step 4: add the non-SIF residual sector (SIF = 0), always shock = 0
  bind_rows(
    data.frame(sector = 0L, time = years_in_panel, shock = 0)
  ) %>%
  # Step 5: apply cummax to enforce cumulativeness — once a SIF is approved,
  # shock stays 1 in all subsequent years even if it exits the panel
  group_by(sector) %>%
  mutate(shock = cummax(shock)) %>%
  ungroup()

# check
cat("SIFs with at least one approval shock:", 
    shocks_panel %>% filter(shock == 1) %>% distinct(sector) %>% nrow(), "\n")
cat("SIF-year combinations in shocks:", nrow(shocks_panel), "\n")
cat("Approved SIF-years:", sum(shocks_panel$shock), "\n")


# 2.3 Outcome panel ------------------------------------------------------------
data_panel <- municipal_main %>%
  select(MunicipalCode, year, state,
         china_exposure_bin, IV_baseline,
         pct_36plus) %>%
  rename(location = MunicipalCode, time = year) %>%
  filter(location %in% unique(shares_long$location))


cat("Municipalities:", n_distinct(data_panel$location), "\n")
cat("Years:",          n_distinct(data_panel$time),     "\n")

# 2.4 Panel shares -------------------------------------------------------------
# Replicate time-invariant shares to each location x year in data_panel
years_by_mun <- data_panel %>% distinct(location, time)
shares_long_panel <- shares_long %>%
  inner_join(years_by_mun, by = "location", relationship = "many-to-many")


# SECTION 3: BUILD SHIFT-SHARE DESIGNS -----------------------------------------
#   municipality FE (absorbed by within-location demeaning in ssb_design)
#   state x year FE (passed as factor controls)
# exogenous = "share": Goldsmith-Pinkham route -> Rotemberg weight diagnostics

# outcomes <- c("pct_36plus")
# 
# designs <- lapply(outcomes, function(y_var) {
#   ssb_design(
#     data      = data_panel %>%
#       mutate(state_year = factor(paste(state, time, sep = "_"))) %>%
#       rename(y = !!y_var, x = china_exposure_bin),
#     shares    = shares_long_panel,
#     shocks    = shocks_panel,
#     time      = "time",
#     controls  = "state_year",
#     cluster   = "location",
#     exogenous = "share"
#   )
# })
# names(designs) <- outcomes
# 
# lapply(designs, print)

design_36 <- ssb_design(
  data      = data_panel %>%
    mutate(state_year = factor(paste(state, time, sep = "_"))) %>%
    rename(y = pct_36plus, x = china_exposure_bin),
  shares    = shares_long_panel,
  shocks    = shocks_panel,
  time      = "time",
  controls  = "state_year",
  cluster   = "location",
  exogenous = "share"
)

print(design_36)

# SECTION 4: ROTEMBERG WEIGHTS -------------------------------------------------

# 4.1 Compute weights (SIF x year level) ---------------------------------------
rot_36 <- ssb_rotemberg(design_36)
print(rot_36)
ssb_shock_summary(design_36)
ssb_weight_summary(design_36)

# 4.2 Enrich with slaughterhouse metadata (SIF x year level) ------------------
rot_df <- as.data.frame(rot_36) %>%
  separate(sector, into = c("SIF_num", "year"), sep = " @ ", convert = TRUE) %>%
  left_join(
    export_approval_list %>%
      select(SIF, Establishment, State, Municipality, MunicipalCode) %>%
      distinct(SIF, .keep_all = TRUE),
    by = c("SIF_num" = "SIF")
  )

# 4.3 Aggregate by SIF (sum alpha, weighted mean beta and F across years) ------
rot_by_sif <- rot_df %>%
  group_by(SIF_num) %>%
  summarise(
    alpha_total = sum(alpha),
    beta_mean   = weighted.mean(beta, w = abs(alpha)),
    F_mean      = weighted.mean(F,    w = abs(alpha)),
    n_years     = n(),
    .groups     = "drop"
  ) %>%
  left_join(
    export_approval_list %>%
      select(SIF, Establishment, State, Municipality, MunicipalCode) %>%
      distinct(SIF, .keep_all = TRUE),
    by = c("SIF_num" = "SIF")
  ) %>%
  arrange(desc(alpha_total))



# SECTION 5: 2SLS BETA FOR REFERENCE LINE --------------------------------------
# Run the main IV regression and extract the 2SLS coefficient.
# This is used as the dashed reference line in Figure B.
# (ssBartik's internal beta_hat is numerically unstable with high-dim FEs.)

municipal_supplier <- municipal_main %>%
  filter(always_sells_male == 1)

iv_result <- feols(
  pct_36plus ~ 1 | MunicipalCode + 
    state^year | china_exposure_bin ~ IV_baseline,
  data  = municipal_supplier,
  vcov  = ~MunicipalCode
)

beta_2sls <- coef(iv_result)["fit_china_exposure_bin"]
cat("2SLS beta:", beta_2sls, "\n")


# SECTION 6: ROTEMBERG DIAGNOSTICS TABLE ---------------------------------------

# 6.1 Weights by sign ----------------------------------------------------------
panel_weights <- rot_df %>%
  mutate(sign = ifelse(alpha >= 0, "Positive", "Negative")) %>%
  group_by(sign) %>%
  summarise(
    sum_alpha  = sum(alpha),
    mean_alpha = mean(alpha),
    share_cells = n() / nrow(rot_df),
    .groups    = "drop"
  )

# Share of beta (F >= 5 only)
rot_f5 <- rot_df %>% filter(!is.na(beta), F >= 5)
total_weighted <- sum(rot_f5$alpha * rot_f5$beta)

panel_weights <- panel_weights %>%
  left_join(
    rot_f5 %>%
      mutate(sign = ifelse(alpha >= 0, "Positive", "Negative")) %>%
      group_by(sign) %>%
      summarise(share_beta = sum(alpha * beta) / total_weighted,
                .groups = "drop"),
    by = "sign"
  )

cat("\n=== TABLE 1: Weights by sign ===\n")
print(panel_weights)

# 6.2 Shock summary (from ssBartik output) -------------------------------------

ssb_shock_summary(design_36)

# 6.3 g_k and Var(z_k) for correlations ----------------------------------------
g_k <- shocks_panel %>%
  filter(sector > 0) %>%
  group_by(SIF_num = sector) %>%
  summarise(g_k = mean(shock), .groups = "drop")

var_zk <- shares_long %>%
  filter(sector > 0) %>%
  group_by(SIF_num = sector) %>%
  summarise(var_zk = var(share), .groups = "drop")

panel_corr <- rot_by_sif %>%
  left_join(g_k,                          by = "SIF_num") %>%
  left_join(var_zk %>% select(SIF_num, var_zk), by = "SIF_num") %>%
  filter(!is.na(alpha_total), !is.na(g_k),
         !is.na(beta_mean), !is.na(F_mean), !is.na(var_zk)) %>%
  select(alpha = alpha_total, g_k, beta = beta_mean,
         F = F_mean, var_zk)

cat("\n=== TABLE 3: Correlations ===\n")
print(round(cor(panel_corr), 3))

# 6.4 Top 10 SIF x year --------------------------------------------------------
ind_share_k <- shares_long %>%
  filter(sector > 0) %>%
  group_by(SIF_num = sector) %>%
  summarise(ind_share = mean(share), .groups = "drop")

panel_top <- rot_df %>%
  filter(!is.na(F), F >= 5) %>%
  arrange(desc(alpha)) %>%
  slice_head(n = 10) %>%
  left_join(g_k,         by = "SIF_num") %>%
  left_join(ind_share_k, by = "SIF_num") %>%
  select(SIF_num, year, alpha, g_k, beta, F, ind_share)

cat("\n=== TABLE 4: Top 10 SIF x year ===\n")
print(panel_top)


# SECTION 7: FIGURES -----------------------------------------------------------

# Figure A: Barplot of alpha by SIF (top 5 positive, approved SIFs only) -------
# Shows which slaughterhouses concentrate the most IV identification weight.
# Restricted to approved SIFs (with Establishment name) for interpretability.

rot_by_sif %>%
  filter(alpha_total > 0, !is.na(Establishment)) %>%
  slice_head(n = 5) %>%
  mutate(
    label = paste0(Establishment, " (", State, ", SIF ", SIF_num, ")"),
    label = factor(label, levels = rev(label))
  ) %>%
  ggplot(aes(x = label, y = alpha_total)) +
  geom_col(fill = cb_palette["teal"], width = 0.7) +
  coord_flip() +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = expression(hat(alpha)[j])) +
  theme_classic(base_family = "Helvetica") +
  theme(
    axis.text   = element_text(size = 11),
    axis.title  = element_text(size = 13),
    plot.margin = margin(10, 15, 10, 10)
  )

ggsave(file.path(WEIGHTS_DIR, "rotemberg_barplot_head36plus.pdf"),
       width = 8, height = 5, device = "pdf")
ggsave(file.path(WEIGHTS_DIR, "rotemberg_barplot_head36plus.png"),
       width = 8, height = 5, dpi = 300)
cat("Saved: rotemberg_barplot_head36plus\n")


# Figure B: beta_k vs First-stage F-statistic (SIF x year level) ---------------
# Following GPSS (2020): each point is one SIF x year observation
# Excludes observations with F < 5
# Circles = positive alpha, diamonds = negative
# Size proportional to |alpha|. Dashed horizontal line = 2SLS beta

# Figure B: beta_k vs First-stage F-statistic (SIF x year level)
plot_df_b <- rot_df %>%
  filter(F >= 5) %>%
  mutate(
    weight_sign = factor(
      ifelse(alpha >= 0, "Positive weights", "Negative weights"),
      levels = c("Positive weights", "Negative weights")
    ),
    beta_wins = pmax(pmin(beta,
                          quantile(beta, 0.90, na.rm = TRUE)),
                     quantile(beta, 0.10, na.rm = TRUE))
  ) %>%
  arrange(weight_sign)  # so negative weights can appear


ggplot(plot_df_b, aes(x = F, y = beta_wins,
                      shape = weight_sign, color = weight_sign,
                      size = abs(alpha))) +
  # geom_hline(yintercept = 0,         linetype = "solid",  color = "red",
  #            linewidth = 0.4) +
  geom_hline(yintercept = beta_2sls, linetype = "dashed", color = "#BBBBBB") +
  annotate("text", x = Inf, y = beta_2sls, 
           label = expression(hat(beta)["2SLS"]),
           hjust = 1.1, vjust = 1, color = "#BBBBBB", size = 4,
           family = "Helvetica") +
  geom_point(alpha = 0.8) +
  scale_shape_manual(name = NULL,
                     values = c("Positive weights" = 16, 
                                "Negative weights" = 18)) +
  scale_color_manual(name = NULL,
                     values = c("Positive weights" = "#0077BB",
                                "Negative weights" = "#EE7733")) +
  scale_size_continuous(range = c(1, 6), guide = "none") +
  scale_x_continuous(name = "First-stage F-statistic") +
  scale_y_continuous(name = expression(hat(beta)[jt]), labels = scales::comma) +
  theme_classic(base_family = "Helvetica") +
  theme(
    axis.text       = element_text(size = 13),
    axis.title      = element_text(size = 13),
    legend.text     = element_text(size = 11),
    legend.position = "bottom",
    plot.margin     = margin(10, 80, 10, 10)
  )

ggsave(file.path(WEIGHTS_DIR, "rotemberg_scatter_head36plus.pdf"),
       width = 8, height = 5, device = "pdf")
ggsave(file.path(WEIGHTS_DIR, "rotemberg_scatter_head36plus.png"),
       width = 8, height = 5, dpi = 300)
cat("Saved: rotemberg_scatter_head36plus\n")


# Figure C: alpha vs First-stage F-statistic (SIF level, aggregated) -----------
# Following GPSS (2020): instruments aggregated across time periods.
# Dashed vertical line at F = 10. Labels for top 3 SIFs by alpha_total.

top3_c <- rot_by_sif %>%
  filter(!is.na(F_mean), !is.na(alpha_total)) %>%
  arrange(desc(alpha_total)) %>%
  slice_head(n = 3) %>%
  mutate(label = paste0(
    ifelse(!is.na(Establishment), Establishment, paste0("SIF ", SIF_num)),
    ifelse(!is.na(State), paste0(" (", State, ")"), "")
  ))

rot_by_sif %>%
  filter(!is.na(F_mean), !is.na(alpha_total)) %>%
  ggplot(aes(x = F_mean, y = alpha_total)) +
  geom_hline(yintercept = 0, linetype = "solid",
             color = cb_palette["grey"], linewidth = 0.4) +
  geom_vline(xintercept = 10, linetype = "dashed",
             color = cb_palette["grey"]) +
  geom_point(color = cb_palette["blue"], size = 2.5, alpha = 0.8) +
  geom_text(data = top3_c, aes(label = label),
            size = 3, hjust = -0.15, vjust = 0.5,
            family = "Helvetica") +
  scale_x_continuous(name = "First-stage F-statistic",
                     expand = expansion(mult = c(0.02, 0.15))) +
  scale_y_continuous(name = expression(hat(alpha)[j])) +
  theme_classic(base_family = "Helvetica") +
  theme(
    axis.text   = element_text(size = 13),
    axis.title  = element_text(size = 13),
    plot.margin = margin(10, 120, 10, 10)
  )

ggsave(file.path(WEIGHTS_DIR, "rotemberg_alpha_F_head36plus.pdf"),
       width = 8, height = 5, device = "pdf")
ggsave(file.path(WEIGHTS_DIR, "rotemberg_alpha_F_head36plus.png"),
       width = 8, height = 5, dpi = 300)
cat("Saved: rotemberg_alpha_F_head36plus\n")


# SECTION 8: MAP — Rotemberg weights by municipality ---------------------------

# 8.1 Municipality-level alpha: weighted by baseline share
# For each municipality i: alpha_i = Σ_k (alpha_k × share_ik)
mun_alpha <- municipal_supplier %>%
  distinct(MunicipalCode) %>%
  left_join(
    shares_long %>%
      filter(sector > 0) %>%
      rename(SIF_num = sector) %>%
      left_join(rot_by_sif %>% select(SIF_num, alpha_total), by = "SIF_num") %>%
      filter(!is.na(alpha_total)) %>%
      group_by(location) %>%
      summarise(alpha_weighted = sum(alpha_total * share, na.rm = TRUE), 
                .groups = "drop"),
    by = c("MunicipalCode" = "location")
  ) %>%
  mutate(
    alpha_weighted = replace_na(alpha_weighted, 0)
  )

# 8.2 SIF locations (centroid of their municipality)
sif_locations <- export_approval_list %>%
  distinct(SIF, MunicipalCode) %>%
  left_join(rot_by_sif %>% select(SIF_num, alpha_total), 
            by = c("SIF" = "SIF_num")) %>%
  filter(!is.na(alpha_total)) %>%
  left_join(
    all_mun %>% mutate(CD_MUN = as.numeric(CD_MUN)) %>%
      st_centroid() %>% 
      mutate(lon = st_coordinates(.)[,1], lat = st_coordinates(.)[,2]) %>%
      st_drop_geometry() %>%
      select(CD_MUN, lon, lat),
    by = c("MunicipalCode" = "CD_MUN")
  ) %>%
  filter(!is.na(lon))

# 8.3 Merge alpha_weighted into shapefile
alpha_map_data <- all_mun %>%
  mutate(CD_MUN = as.numeric(CD_MUN)) %>%
  left_join(mun_alpha, by = c("CD_MUN" = "MunicipalCode"))

# 8.4 Create state borders by dissolving municipalities
state_borders <- all_mun %>%
  group_by(SIGLA_UF) %>%
  summarise(geometry = st_union(geometry), .groups = "drop")

# 8.5 Plot
map_in_sample   <- alpha_map_data %>% filter(!is.na(alpha_weighted))
map_out_sample  <- alpha_map_data %>% filter(is.na(alpha_weighted))

ggplot() +
  geom_sf(data = map_out_sample, fill = "#BBBBBB", color = "white", 
          linewidth = 0.05) +
  geom_sf(data = map_in_sample,  fill = "white",   color = "white", 
          linewidth = 0.05) +
  geom_sf(data = map_in_sample %>% filter(alpha_weighted > 0),
          aes(fill = alpha_weighted), color = "white", linewidth = 0.05) +
  geom_sf(data = df_mun, fill = "#BBBBBB", color = "white", linewidth = 0.05) +
  geom_sf(data = state_borders, fill = NA, color = "#444444", linewidth = 0.4) +
  geom_point(data = sif_locations %>% filter(alpha_total >= 0.01),
             aes(x = lon, y = lat, size = alpha_total),
             shape = 21, fill = "#CC3311", color = "white",
             stroke = 0.4, alpha = 0.85) +
  scale_fill_gradientn(
    colors   = c("#E1F5EE", "#9FE1CB", "#5DCAA5", "#1D9E75", "#085041"),
    name     = "Baseline share weighted\nby Rotemberg weight",
    guide    = guide_colorbar(frame.colour = "black", frame.linewidth = 0.5,
                              ticks.colour = "black")
  ) +
  scale_size_continuous(
    name   = expression(hat(alpha)[j]),
    range  = c(1, 6),
    breaks = c(0.1, 0.2, 0.3),
    guide  = guide_legend(override.aes = list(fill = "#CC3311", 
                                              color = "white"))
  ) +
  annotate("rect",  xmin = -61.5, xmax = -60.2, ymin = -20.2, ymax = -19.6,
           fill = "#BBBBBB", color = "black", linewidth = 0.3) +
  annotate("text",  x = -60.0, y = -19.9, label = "Municipality not in sample",
           family = "Helvetica", size = 5, hjust = 0) +
  labs(title = NULL, subtitle = NULL, caption = NULL) +
  theme_void(base_family = "Helvetica") +
  theme(legend.position = "right", 
        legend.title    = element_text(size = 13),
        legend.text     = element_text(size = 13),
        legend.spacing  = unit(1, "cm"),
        plot.margin     = margin(15, 15, 15, 15))

ggsave(file.path(MAPS_DIR, "map_rotemberg_weights.pdf"),  
       width = 12, height = 9)
ggsave(file.path(MAPS_DIR, "map_rotemberg_weights.png"),  
       width = 12, height = 9, dpi = 300)
