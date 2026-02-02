library(ggplot2)
library(dplyr)
library(scales)
library(readxl)
library(writexl)
library(gridExtra)
library(ggthemes)
library(tidyverse)
library(fixest)

# --- Set working directory ----------------------------------------------------
setwd("/home/mpotto/Code/Flavia/brazil_beef_exports_to_china/Data")

# --- Load data ---------------------------------------------------------------
load("municipal_main.Rdata")
load("municipal_trans.Rdata")
load("company_exposure.Rdata")

# Define academic plotting style and color palette -----------------------------

cb_palette <- c(
  "blue"   = "#0077BB",
  "cyan"   = "#33BBEE",
  "teal"   = "#009988",
  "orange" = "#EE7733",
  "red"    = "#CC3311",
  "magenta" = "#EE3377",
  "grey"   = "#BBBBBB"
)

theme_academic <- function(base_size = 11, base_family = "serif") {
  theme_classic(base_size = base_size, base_family = base_family) %+replace%
    theme(
      plot.title = element_text(size = base_size + 2, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = base_size, hjust = 0.5, color = "gray30"),
      plot.caption = element_text(size = base_size - 2, color = "gray40", hjust = 1),
      axis.title = element_text(size = base_size + 1, face = "bold"),
      axis.text = element_text(size = base_size - 1, color = "gray20"),
      axis.line = element_line(linewidth = 0.4),
      axis.ticks = element_line(linewidth = 0.3),
      legend.position = "bottom",
      legend.title = element_blank(),
      legend.text = element_text(size = base_size - 1),
      legend.key.size = unit(0.5, "cm"),
      panel.grid.major.y = element_line(color = "gray90", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      panel.border = element_blank()
    )
}

scale_color_academic <- function(...) scale_color_manual(values = cb_palette, ...)
scale_fill_academic  <- function(...) scale_fill_manual(values = cb_palette, ...)

save_academic_plot <- function(plot, filename, width = 5.4, height = 3.5) {
  ggsave(filename, plot = plot, width = width, height = height, units = "in", dpi = 300)
}

# Graph 1: Purchases by China-Approved Slaughterhouses (by Year and State) -----

# Identify slaughterhouses that have ever been approved for export
ever_approved <- municipal_trans %>%
  group_by(CompanyCnpjId) %>%
  summarise(ever_approved = any(approved == 1)) %>%
  filter(ever_approved) %>%
  pull(CompanyCnpjId)

# Create dataset with total purchases by state and year
purchases_approval <- municipal_trans %>%
  select(ExporterMunicipalCode, CompanyCnpjId, year, Company, SIF, head_tot, approved) %>%
  filter(year > 2012, CompanyCnpjId %in% ever_approved) %>%
  mutate(
    tot_purchased = head_tot * approved,
    state = substr(ExporterMunicipalCode, 1, 2)
  ) %>%
  filter(state %in% c('11', '15', '51', '52'), year < 2022) %>%
  mutate(
    state = recode_factor(state,
                          `11` = "RO",
                          `15` = "PA",
                          `51` = "MT",
                          `52` = "GO")
  ) %>%
  filter(!(state == "MT" & year > 2019))

purchases_approval2 <- purchases_approval %>%
  mutate(tot_purchased = replace(tot_purchased, is.na(tot_purchased), 0)) %>%
  group_by(year,state) %>%
  summarise(total_purchased = sum(tot_purchased), .groups = "drop")

purchases_approval2 <- purchases_approval2 %>%
  mutate(state = factor(state, levels = c("RO", "PA", "MT", "GO")))

state_palette <- c(
  "PA" =  "#0077BB",
  "MT" = "#EE7733",  
  "GO" = "#EE3377" #,
  #"RO" = "#009988"
)

# Plot: Purchases over time
purchases_plot <- ggplot(purchases_approval2, aes(x = year, y = total_purchased, color = state, group = state)) +
  geom_vline(xintercept = 2014, linetype = "dashed", color = "#CC3311", linewidth = 0.7) +
  geom_vline(xintercept = 2015, linetype = "dashed", color = "#CC3311", linewidth = 0.7) +
  geom_line(size = 1.1) +
  geom_point(size = 2.5) +
  # annotate("text", x = 2014.1, y = max(purchases_approval2$total_purchased, na.rm = TRUE),
  #          label = "Ban Lifted", color = "#CC3311", size = 3, vjust = 1, hjust = 0) +
  # annotate("text", x = 2015.1, y = max(purchases_approval2$total_purchased, na.rm = TRUE),
  #          label = "Age requirement", color = "#CC3311", size = 3, vjust = 1, hjust = 0) +
  scale_color_manual(values = state_palette, na.value = "black") +
  scale_y_continuous(labels = scales::comma) +
  scale_x_continuous(breaks = seq(min(purchases_approval2$year), max(purchases_approval2$year), by = 1)) +
  labs(
    x = "Year",
    y = "Total Cattle Purchased",
    title = "",
    color = "State"
  ) +
  theme_academic()

save_academic_plot(purchases_plot, "../Images/Trend_in_Purchases_years_academic.pdf")

# Given that RO does not show in our graph, let us investigate why 
RO <- municipal_trans %>%
  mutate(
    state = substr(ExporterMunicipalCode, 1, 2)
  )  %>%
  filter(state == "11" & CompanyCnpjId %in% ever_approved)

#This indicates that we dont have GTA data for the purchases that 
# the slaughterhouses in RO had before being approved


# Graph 2: Approved Slaughterhouses by Year (Cumulative) -----------------------

state_palette <- c(
  "PA" =  "#0077BB",
  "MT" = "#EE7733",  
  "GO" = "#EE3377",
  "RO" = "#009988"
)

expor_slaughterhouses_mapa <- read_excel("Relation _ slaughterhouses _ enabled_adj.xlsx") %>%
  mutate(MunicipalCode = as.integer(MunicipalCode)) %>%
  filter(State %in% c("PA", "RO", "GO", "MT")) %>%
  select(State, Municipality, MunicipalCode, Establishment, SIF, Year_Qualification)

years <- 2013:2021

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
  select(State, Year, Approved)

slaughterhouse_plot <- ggplot(cumulative_df, aes(x = Year, 
                                                 y = Approved, color = State)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = years) +
  scale_y_continuous(labels = comma) +
  labs(
    x = "Year",
    y = "Approved Slaughterhouses",
    title = ""
  ) +
  scale_color_manual(values = state_palette, na.value = "black")+
  theme_academic()

save_academic_plot(slaughterhouse_plot, "../Images/Approved_slaughterhouses_by_state_year.pdf")


# Graphs 3–6: Event Study (Share of High-Volume Sellers and Heads)--------------

agreg_CNPJ_hv <- company_exposure %>%
  group_by(year, CompanyCnpjId) %>%                  
  summarise(
    n_high_volume = sum(n_high_volume, na.rm = TRUE),
    n_low_volume = sum(n_low_volume, na.rm = TRUE),
    head_tot_hv = sum(head_tot_hv, na.rm = TRUE),
    head_male_hv = sum(head_male_hv, na.rm = TRUE),
    head_u36_male_hv = sum(head_u36_male_hv, na.rm = TRUE),
    head_u24_male_hv = sum(head_u24_male_hv, na.rm = TRUE),
    .groups = "drop"
  )

municipal_trans_unique <- municipal_trans %>%
  distinct(year, CompanyCnpjId, approved)

agreg_CNPJ_hv <- left_join(agreg_CNPJ_hv, municipal_trans_unique, 
                           by = c("year", "CompanyCnpjId"))

approval_years <- municipal_trans_unique %>%
  group_by(CompanyCnpjId) %>%
  filter(any(approved == 1)) %>%
  summarise(approval_year = min(year[approved == 1]), .groups = "drop")

event_data <- agreg_CNPJ_hv %>%
  inner_join(approval_years, by = "CompanyCnpjId") %>%
  mutate(rel_year = year - approval_year) %>%
  filter(year < 2023)

total_slaughterhouse_year <- municipal_trans %>%
  group_by(CompanyCnpjId, year) %>%
  summarise(head_tot = sum(head_tot), head_u24_male = sum(head_u24_male),
            head_u36_male = sum(head_u36_male), .groups = "drop")

event_data <- left_join(event_data, total_slaughterhouse_year,
                        by = c("year", "CompanyCnpjId"))

avg_event <- event_data %>%
  group_by(rel_year) %>%
  summarise(
    percent_high = sum(n_high_volume) / (sum(n_high_volume) + sum(n_low_volume)),
    percent_head_high = sum(head_tot_hv) / sum(head_tot),
    percent_u24_high = sum(head_u24_male_hv) / sum(head_u24_male),
    percent_u36_high = sum(head_u36_male_hv) / sum(head_u36_male),
    .groups = "drop"
  ) %>%
  filter(rel_year > -7 & rel_year < 4)

plot_event <- function(data, yvar, title, filename) {
  p <- ggplot(data, aes(x = rel_year, y = !!sym(yvar))) +
    geom_line(color = cb_palette["teal"], size = 1) +
    geom_point(color = cb_palette["teal"], size = 2) +
    geom_vline(xintercept = 0, linetype = "dashed", color = cb_palette["red"]) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    labs(x = "Years relative to approval", y = "Percent", title = title) +
    theme_academic()
  save_academic_plot(p, filename)
}

plot_event(avg_event, "percent_high", 
           "",#Share of High-Volume Sellers to Approved Slaughterhouses
           "../Images/Event1.pdf")
plot_event(avg_event, "percent_head_high", 
           "",#Share of Heads from High-Volume Producers
           "../Images/Event2.pdf")
plot_event(avg_event, "percent_u24_high", 
           "",#Share of Heads under 24 Months (High-Volume Producers)
           "../Images/Event3.pdf")
plot_event(avg_event, "percent_u36_high", 
           "",#Share of Heads under 36 Months (High-Volume Producers)
           "../Images/Event4.pdf")


# Graphs 3–6: Event Study 2 (Share of High-Volume Sellers and Heads)------------

agreg_CNPJ_hv <- company_exposure %>%
  group_by(year, CompanyCnpjId) %>%                  
  summarise(
    n_high_volume = sum(n_high_volume, na.rm = TRUE),
    n_low_volume = sum(n_low_volume, na.rm = TRUE),
    head_tot_hv = sum(head_tot_hv, na.rm = TRUE),
    head_male_hv = sum(head_male_hv, na.rm = TRUE),
    head_u36_male_hv = sum(head_u36_male_hv, na.rm = TRUE),
    head_u24_male_hv = sum(head_u24_male_hv, na.rm = TRUE),
    .groups = "drop"
  )

municipal_trans_unique <- municipal_trans %>%
  distinct(year, CompanyCnpjId, approved)

agreg_CNPJ_hv <- left_join(agreg_CNPJ_hv, municipal_trans_unique, 
                           by = c("year", "CompanyCnpjId"))

approval_years <- municipal_trans_unique %>%
  group_by(CompanyCnpjId) %>%
  summarise(approval_year = ifelse(any(approved == 1), 
                                   min(year[approved == 1]), NA), 
            .groups = "drop")


event_data <- agreg_CNPJ_hv %>%
  left_join(approval_years, by = "CompanyCnpjId") %>%
  mutate(
    year = as.numeric(year),
    treated_i = ifelse(!is.na(approval_year), 1, 0),
    treated_it = ifelse(!is.na(approval_year) & year >= approval_year, 1, 0),
    event = year - approval_year,
    event = ifelse(is.na(event), 0, event)
  ) %>%
  filter(year < 2023) 

total_slaughterhouse_year <- municipal_trans %>%
  group_by(CompanyCnpjId, year) %>%
  summarise(head_tot = sum(head_tot), head_u24_male = sum(head_u24_male),
            head_u36_male = sum(head_u36_male), .groups = "drop")

event_data <- left_join(event_data, total_slaughterhouse_year,
                        by = c("year", "CompanyCnpjId"))

event_data <- event_data %>%
  mutate(
    percent_high = ifelse((n_high_volume + n_low_volume) > 0,
                          n_high_volume / (n_high_volume + n_low_volume), 0),
    percent_head_high = ifelse(head_tot > 0,
                               head_tot_hv / head_tot, 0),
    percent_u24_high = ifelse(head_u24_male > 0, 
                              head_u24_male_hv / head_u24_male, 0),
    percent_u36_high = ifelse(head_u36_male > 0, 
                              head_u36_male_hv / head_u36_male, 0)
  )


# Define the outcomes
outcomes <- c("percent_high", "percent_head_high", 
              "percent_u24_high", "percent_u36_high")

# Estimate one event study per outcome
event_models <- lapply(outcomes, function(dep_var) {
  feols(
    as.formula(paste0(dep_var, " ~ i(event, treated_i, ref = -1) | year + CompanyCnpjId")),
    cluster = ~CompanyCnpjId,
    data = event_data
  )
})

# Plotting
names(event_models) <- outcomes
# for (v in outcomes) {
#   iplot(event_models[[v]],
#         main = paste("Event Study:", v),
#         xlab = "Years relative to approval",
#         ylab = paste("Effect on", v))
# }

for (v in outcomes) {
  pdf(file = paste0("../Images/EventStudy_", v, ".pdf"), width = 7, height = 5)
  
  iplot(event_models[[v]],
        main = paste("Event Study:", v),
        xlab = "Years relative to approval",
        ylab = paste("Effect on", v))
  
  dev.off()
}
