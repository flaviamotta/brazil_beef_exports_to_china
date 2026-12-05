library(ggplot2)
library(dplyr)
library(scales)
library(readxl)
library(writexl)
library(gridExtra)
library(ggthemes)
library(tidyverse)
library(fixest)
library(purrr)
library(knitr)
library(stargazer)

#install.packages("MatchIt")
library(MatchIt)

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
  filter(state %in% c('15', '51', '52'), year < 2023) %>%
  mutate(
    state = recode_factor(state,
                          `15` = "PA",
                          `51` = "MT",
                          `52` = "GO")
  ) %>%
  filter(!(state == "MT" & year > 2018))

purchases_approval2 <- purchases_approval %>%
  mutate(tot_purchased = replace(tot_purchased, is.na(tot_purchased), 0)) %>%
  group_by(year,state) %>%
  summarise(total_purchased = sum(tot_purchased), .groups = "drop")

purchases_approval2 <- purchases_approval2 %>%
  mutate(state = factor(state, levels = c("RO", "PA", "MT", "GO")))

state_palette <- c(
  "PA" =  "#EE3377",
  "MT" = "#EE7733",  
  "GO" = "#0077BB"
)
# Plot: Purchases over time
purchases_plot <- ggplot(purchases_approval2, 
                         aes(x = year, 
                             y = total_purchased, 
                             color = state, 
                             shape = state, 
                             linetype = state, 
                             group = state)) +
  geom_vline(xintercept = 2014, linetype = "dashed", color = "#CC3311", linewidth = 0.7) +
  geom_vline(xintercept = 2015, linetype = "dashed", color = "#CC3311", linewidth = 0.7) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_color_manual(values = state_palette, na.value = "black") +
  scale_shape_manual(values = c("GO" = 16,  # circle
                                "MT" = 17,  # triangle
                                "PA" = 15)) + # square
  scale_linetype_manual(values = c("GO" = "solid",
                                   "MT" = "dashed",
                                   "PA" = "dotted")) +
  scale_y_continuous(labels = comma) +
  scale_x_continuous(breaks = seq(min(purchases_approval2$year), 
                                  max(purchases_approval2$year), 
                                  by = 1)) +
  labs(
    x = "Year",
    y = "Total Cattle Purchased",
    title = "",
    color = "State",
    shape = "State",
    linetype = "State"
  ) +
  theme_academic() +
  theme(legend.title = element_blank())

save_academic_plot(purchases_plot, "../Images/Trend_in_Purchases_years_academic.pdf")

# Graph 2: Approved Slaughterhouses by Year (Cumulative) -----------------------

expor_slaughterhouses_mapa <- read_excel("Relation _ slaughterhouses _ enabled_adj.xlsx") %>%
  mutate(MunicipalCode = as.integer(MunicipalCode)) %>%
  filter(State %in% c("PA", "GO", "MT")) %>%
  select(State, Municipality, MunicipalCode, Establishment, SIF, Year_Qualification)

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
  select(State, Year, Approved)

slaughterhouse_plot <- ggplot(cumulative_df, 
                              aes(x = Year, 
                                  y = Approved, 
                                  color = State, 
                                  shape = State, 
                                  linetype = State)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = years) +
  scale_y_continuous(labels = comma) +
  labs(
    x = "Year",
    y = "Approved Slaughterhouses",
    title = ""
  ) +
  scale_color_manual(values = state_palette, na.value = "black") +
  scale_shape_manual(values = c("GO" = 16, "MT" = 17, "PA" = 15)) +  # circle, triangle, square
  scale_linetype_manual(values = c("GO" = "solid", "MT" = "dashed", "PA" = "dotted")) +
  theme_academic() +
  theme(legend.title = element_blank())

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
  distinct(year, ExporterMunicipalCode, CompanyCnpjId, approved)

agreg_CNPJ_hv <- left_join(agreg_CNPJ_hv, municipal_trans_unique, 
                           by = c("year", "CompanyCnpjId"))

approval_years <- municipal_trans_unique %>%
  group_by(CompanyCnpjId) %>%
  filter(any(approved == 1)) %>%
  summarise(approval_year = min(year[approved == 1]), .groups = "drop")

event_data <- agreg_CNPJ_hv %>%
  inner_join(approval_years, by = "CompanyCnpjId") %>%
  mutate(
    rel_year = year - approval_year,
    state_slaughterhouse = substr(ExporterMunicipalCode, 1, 2)
  ) %>%
  filter(state_slaughterhouse %in% c("15", "51", "52")) %>% #"11", 
  filter(
    #!(state_slaughterhouse == 11 & year == 2018),    # exclude state 11 (RO) in 2018
    !(state_slaughterhouse == 51 & year == 2019)   # exclude state 51 (MT) in 2019
  )  %>%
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
    geom_vline(xintercept = -1, linetype = "dashed", color = cb_palette["red"]) +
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


# Graphs 7–10: Event Study 2 (Share of High-Volume Sellers and Heads)-----------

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
  distinct(year, ExporterMunicipalCode, CompanyCnpjId, approved)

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
    event = ifelse(is.na(event), 0, event),
    state_slaughterhouse = substr(ExporterMunicipalCode, 1, 2)
  ) %>%
  filter(state_slaughterhouse %in% c("15", "51", "52")) %>% #"11", 
  filter(
    #!(state_slaughterhouse == 11 & year == 2018),    # exclude state 11 (RO) in 2018
    !(state_slaughterhouse == 51 & year == 2019)   # exclude state 51 (MT) in 2019
  )  %>%
  filter(year < 2023)

total_slaughterhouse_year <- municipal_trans %>%
  group_by(CompanyCnpjId, year) %>%
  summarise(head_tot = sum(head_tot), 
            head_male = sum(head_male),
            head_u24_male = sum(head_u24_male),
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
outcomes <- c("head_tot", "head_male", "head_u24_male", "head_u36_male", 
               "percent_high", "percent_head_high", 
              "percent_u24_high", "percent_u36_high", 
              "n_high_volume", "head_tot_hv", 
              "head_u24_male_hv", "head_u36_male_hv")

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
for (v in outcomes) {
  iplot(event_models[[v]],
        main = paste("Event Study:", v),
        xlab = "Years relative to approval",
        ylab = paste("Effect on", v))
}

event_data %>%
  filter(treated_i == 1) %>%
  count(event) %>%
  arrange(event)


# Saving the plots

pretty_labels <- c(
  head_tot          = "Total Heads",
  head_male         = "Male Heads",
  head_u24_male     = "Heads Under 24 Months",
  head_u36_male     = "Heads Under 36 Months",
  
  percent_high       = "Share of High-Volume Sellers",
  percent_head_high  = "Share of Heads from High-Volume",
  percent_u24_high   = "Share of U24 Heads from High-Volume",
  percent_u36_high   = "Share of U36 Heads from High-Volume",
  
  n_high_volume     = "Number of High-Volume Suppliers",
  head_tot_hv       = "Total Heads (HV)",
  head_u24_male_hv  = "Heads Under 24 Months (HV)",
  head_u36_male_hv  = "Heads Under 36 Months (HV)"
)

plot_event_study <- function(model, outcome, filename) {
  
  es_raw <- iplot(model, plot = FALSE)
  df <- es_raw$prms
  
  df2 <- data.frame(
    rel_year = df$x,
    estimate = df$estimate,
    ci_low   = df$ci_low,
    ci_high  = df$ci_high
  ) %>% 
    dplyr::filter(rel_year >= -6, rel_year <= 3)
  
  pretty_name <- pretty_labels[[outcome]]
  
  p <- ggplot(df2, aes(x = rel_year, y = estimate)) +
    
    # Vertical confidence bars
    geom_errorbar(aes(ymin = ci_low, ymax = ci_high),
                  color = cb_palette["teal"],
                  linewidth = 0.6,
                  width = 0.15) +
    
    # Points
    geom_point(color = cb_palette["teal"], size = 0.9) +
    
    # Reference lines
    geom_vline(xintercept = -1, linetype = "dashed",
               color = cb_palette["red"], linewidth = 0.5) +
    geom_hline(yintercept = 0, color = cb_palette["grey"], linewidth = 0.5) +
    scale_y_continuous(labels = scales::comma) +
    labs(
      x = "Years relative to approval",
      y = paste("Effect on", pretty_name),
      title = "" #title = paste("Event Study:", pretty_name)
    ) +
    theme_academic()
  
  save_academic_plot(p, filename)
}


for (v in outcomes) {
  filename <- paste0("../Images/ES_", v, ".pdf")
  plot_event_study(event_models[[v]], v, filename)
}


# Estimate one event study per outcome using Sun & Abraham
event_models2 <- lapply(outcomes, function(dep_var) {
  feols(
    as.formula(paste0(dep_var, " ~ sunab(approval_year, year) | CompanyCnpjId + year")),
    cluster = ~CompanyCnpjId,
    data = event_data
  )
})
names(event_models2) <- outcomes

# Plotting each event-study
for (v in outcomes) {
  iplot(
    event_models2[[v]],
    main = paste("Event Study:", v),
    xlab = "Years relative to approval",
    ylab = paste("Effect on", v)
  )
}


# Chacking the Balance Table ---------------------------------------------------

# Variables to test
balance_vars <- c("head_tot", "head_u24_male", "head_u36_male",
                  "n_high_volume", "head_tot_hv",
                  "head_u36_male_hv", "head_u24_male_hv")

# Filter baseline year 2014
baseline_data <- event_data %>%
  filter(year == 2014)

# Run two-sample t-tests (never treated vs. treated)
balance_results <- map_dfr(balance_vars, function(var) {
  test <- t.test(baseline_data[[var]] ~ baseline_data$treated_i)
  tibble(
    Variable = var,
    Control_Before = round(unname(test$estimate[1]), 3),
    Treated_Before = round(unname(test$estimate[2]), 3),
    P_Before = round(test$p.value, 3)
  )
})

# Renaming the variables
balance_results <- balance_results %>%
  mutate(Variable = c("Total head",
                      "Head under 24 months (male)",
                      "Head under 36 months (male)",
                      "Number of high-volume sellers",
                      "Total head from high-volume producers",
                      "Head male under 36 months (high-volume)",
                      "Head male under 24 months (high-volume)"))

# LaTeX table 
kable(balance_results,
      format = "latex",
      booktabs = TRUE,
      align = "lrrr",
      caption = "Balance Table -- Two-Sample t-Test for Mean Differences.") %>%
  gsub("\\toprule", "\\hline\\hline", .) %>%
  gsub("\\midrule", "\\hline", .) %>%
  gsub("\\bottomrule", "\\hline", .) %>%
  cat()


ggplot(event_data %>% filter(year == 2014),
       aes(x = factor(treated_i), y = head_tot,
           fill = factor(treated_i))) +
  geom_boxplot(outlier.colour = "black", outlier.alpha = 0.3) +
  scale_fill_manual(values = c("#006CD1", "#994F00"),
                    labels = c("Never treated", "Treated")) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Distribution of Total Head (2014 baseline)",
    y = "Total head",
    x = "Treatment status",
    fill = "Group"
  ) +
  theme_classic(base_size = 13)

# Matching ---------------------------------------------------------------------

# Baseline year for matching
baseline_data <- event_data %>%
  filter(year == 2014) %>%
  mutate(treated_i = as.factor(treated_i))


# Estimate propensity scores and perform nearest-neighbor matching
match_formula <- treated_i ~ head_tot + head_u24_male + head_u36_male +
  n_high_volume + head_tot_hv

match_model <- matchit(
  formula = match_formula,
  data = baseline_data,
  method = "nearest",   # nearest neighbor
  ratio = 1,            # 1 control per treated
  distance = "logit"
)

summary(match_model)

matched_data <- match.data(match_model)

matched_panel <- event_data %>%
  filter(CompanyCnpjId %in% matched_data$CompanyCnpjId)


# Run two-sample t-tests (never treated vs. treated) again
balance_matched <- map_dfr(balance_vars, function(var) {
  test <- t.test(matched_data[[var]] ~ matched_data$treated_i)
  tibble(
    Variable = var,
    Control_After = round(unname(test$estimate[1]), 3),
    Treated_After = round(unname(test$estimate[2]), 3),
    P_After = round(test$p.value, 3)
  )
})

# Renaming the variables
balance_matched <- balance_matched %>%
  mutate(Variable = c("Total head",
                      "Head under 24 months (male)",
                      "Head under 36 months (male)",
                      "Number of high-volume sellers",
                      "Total head from high-volume producers",
                      "Head male under 36 months (high-volume)",
                      "Head male under 24 months (high-volume)"))

# LaTeX table 
kable(balance_matched,
      format = "latex",
      booktabs = TRUE,
      align = "lrrr",
      caption = "Balance Table -- Two-Sample t-Test for Mean Differences.") %>%
  gsub("\\toprule", "\\hline\\hline", .) %>%
  gsub("\\midrule", "\\hline", .) %>%
  gsub("\\bottomrule", "\\hline", .) %>%
  cat()

#balance_matched
matched_panel <- event_data %>%
  left_join(
    matched_data %>% select(CompanyCnpjId, weights),
    by = "CompanyCnpjId"
  )


# Generating the combined table
balance_combined <- balance_results %>%
  left_join(
    balance_matched,
    by = "Variable"
  )

balance_combined <- balance_combined %>%
  mutate(
    across(
      c(Control_Before, Treated_Before, Control_After, Treated_After),
      ~ format(.x, big.mark = ",", scientific = FALSE)
    )
  )

stargazer(
  balance_combined,
  type = "latex",
  summary = FALSE,
  rownames = FALSE,
  digits = 3,
  title = "Balance Table: Before and After Matching",
  label = "tab:balance",
  column.labels = c("Before", "Before", "Before",
                    "After", "After", "After"),
  column.separate = c(3, 3),
  out = "../Results/Balance_table.tex"
)

# Graphs matching --------------------------------------------------------------

event_models3 <- lapply(outcomes, function(dep_var) {
  feols(
    as.formula(paste0(dep_var, " ~ i(event, treated_i, ref = -1) | year + CompanyCnpjId")),
    cluster = ~CompanyCnpjId,
    weights = ~weights,
    data = matched_panel
  )
})

matched_panel %>%
  filter(treated_i == 1) %>%
  count(event) %>%
  arrange(event)

# Plotting
names(event_models3) <- outcomes
for (v in outcomes) {
  iplot(event_models3[[v]],
        main = paste("Event Study:", v),
        xlab = "Years relative to approval",
        ylab = paste("Effect on", v),
  xlim = c(-6, 3))        # limit the displayed years
}

for (v in outcomes) {
  filename <- paste0("../Images/ES_Matching_", v, ".pdf")
  plot_event_study(event_models3[[v]], v, filename)
}
