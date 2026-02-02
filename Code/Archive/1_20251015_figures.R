library(ggplot2)
library(gridExtra)
library(scales)
library(ggthemes)
library(dplyr)
library(writexl)
library(readxl)

# setwd("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Data")
setwd("C:/Users/marins/Box/brazil_beef_exports_to_china/Data")
setwd("/home/mpotto/Code/Flavia/brazil_beef_exports_to_china/Data")

load("municipal_main.Rdata")


state_tot <- municipal_main %>% 
  group_by(state, year) %>% 
  summarise(head_tot = sum(head_tot))

# Function to generate histograms with colorblind-friendly colors
plot_histograms <- function(data, vars) {
  plots <- list()  
  
  # Create a color palette with the same number of variables
  colorblind_colors <- colorblind_pal()(max(8, length(vars)))
  
  for (i in seq_along(vars)) {
    var_name <- vars[i]  
    plot_name <- paste0("hist_", var_name)
    
    # Filter out NA values
    clean_data <- data[!is.na(data[[var_name]]), ]  
    
    # Create histogram
    plot_object <- ggplot(clean_data, aes_string(var_name)) + 
      geom_histogram(fill = colorblind_colors[i + 1], color = "black", bins = 30) + 
      labs(x = var_name, y = "Count", title = paste("Histogram of", var_name))+
      scale_x_continuous(labels = scales::label_comma()) +
      theme_classic()
    
    # Store the plot in the list
    plots[[plot_name]] <- plot_object
    print(plot_object)
  }
  
  return(plots)  # Returns a list of plots if needed
}

variables <- c("head_tot", "share_SIF", "china_exposure_bin", 
               "china_exposure_trase", "china_exposure_est")
histograms <- plot_histograms(municipal_main, variables)

grid.arrange(histograms$hist_head_tot, histograms$hist_share_SIF, 
             histograms$hist_china_exposure_bin, 
             histograms$hist_china_exposure_est, ncol = 2)

grid.arrange(histograms$hist_china_exposure_est, 
             histograms$hist_china_exposure_trase)

municipal_av <- municipal_main %>%
  group_by(year) %>%
  summarise(Heads_tot = mean(head_tot, na.rm = TRUE),
            Heads_SIF = mean(Heads_SIF, na.rm = TRUE),
            china_exposure_est = mean(china_exposure_est, na.rm = TRUE),
            china_exposure_trase = mean(china_exposure_trase, na.rm = TRUE),
            china_exposure_bin = mean(china_exposure_bin, na.rm = TRUE),
            share_SIF = mean(share_SIF, na.rm = TRUE),
            pct_forest = mean(pct_forest),
            pct_crop = mean(pct_crop),
            deforest_tot_pct = mean(deforest_tot_pct),
            deforest_past_pct = mean(deforest_past_pct),
            to_crop_pct = mean(to_crop_pct))


# scale_collor_colorblind7 = function(.ColorList = 2L:8L, ...){
#   scale_color_discrete(..., type = colorblind_pal()(8)[.ColorList])
# }

plot_multiple_variables <- function(data, y_vars, x_var = "year") {
  # Loop over each variable in y_vars
  for (i in seq_along(y_vars)) {
    y_var <- y_vars[i]  # Get the variable name
    plot_name <- paste0("plot_", y_var)  # Name the plot
    
    # Create the plot
      plot_object <- ggplot(data, aes_string(x = x_var, y = y_var)) +  
      geom_line(size = 1, color = colorblind_pal()(8)[i + 1]) + 
      labs(x = x_var, y = y_var, title = paste("Plot of", y_var,
                                               "over", x_var)) +
      scale_y_continuous(labels = scales::label_comma()) +
      theme_classic()
    
    # Assign the plot object to a variable in the global environment
    assign(plot_name, plot_object, envir = .GlobalEnv)
    
    # Print the plot
    print(plot_object)  
  }
}

# Example usage:
# Assuming 'municipal_main' is your dataset and you want to plot columns 
#like 'population', 'employment_rate', 'gdp'
y_variables <- c("Heads_tot", "china_exposure_est", 
                 "china_exposure_trase",  "china_exposure_bin", "share_SIF")
plot_multiple_variables(municipal_av, y_vars = y_variables)

grid.arrange(plot_Heads_tot, plot_share_SIF, plot_china_exposure_est, 
             plot_china_exposure_bin, ncol = 2)

grid.arrange(plot_china_exposure_est, 
             plot_china_exposure_trase)


#MAPS 2: Tracking pctu24 and pctu36 over the years

# Check unique years available in the dataset
unique(municipal_main$year)

# Function to count how many distinct municipalities appear in each year
count_unique_municipalities <- function(df) {
  df %>%
    group_by(year) %>%
    summarise(n_municipalities = n_distinct(MunicipalCode)) %>%
    arrange(year)
}

# Apply the function and print the result
count_by_year <- count_unique_municipalities(municipal_main)
print(count_by_year)

# Select data for pct_u24 and filter to specific years of interest
municipalcode_pct_u24 <- municipal_main  %>%
  select(year, state, MunicipalCode, pct_u24) %>%
  filter(year %in% c("2012","2014","2016","2018"))

# Plot histogram of pct_u24 by year
ggplot(municipalcode_pct_u24, aes(x = pct_u24)) +
  geom_histogram(bins = 30, fill = "#13294B", color = "white") +
  facet_wrap(~ year) +
  labs(title = "Distribution of Slaughter Under 24 Months (%), by Year",
       x = "Percentage of Slaughter Under 24 Months",
       y = "Number of Municipalities") +
  theme_classic()

# Select data for pct_u36 and filter to the same years
municipalcode_pct_u36 <- municipal_main  %>%
  select(year, state, MunicipalCode, pct_u36) %>%
  filter(year %in% c("2012","2014","2016","2018")) 

# Plot histogram of pct_u36 by year
ggplot(municipalcode_pct_u36, aes(x = pct_u36)) +
  geom_histogram(bins = 30, fill = "#FF5F05", color = "white") +
  facet_wrap(~ year) +
  labs(title = "Distribution of Slaughter Under 36 Months (%), by Year",
       x = "Percentage of Slaughter Under 36 Months",
       y = "Number of Municipalities") +
  theme_classic()

# Create dummies for pct_u24 in 20% bins
municipalcode_pct_u24 <- municipalcode_pct_u24 %>%
  arrange(year) %>%
  mutate(pct_u24_0_20pct = ifelse(pct_u24 < 0.2, 1, 0),
         pct_u24_20_40pct = ifelse(pct_u24 >= 0.2 & pct_u24 < 0.4, 1, 0),
         pct_u24_40_60pct = ifelse(pct_u24 >= 0.4 & pct_u24 < 0.6, 1, 0),
         pct_u24_60_80pct = ifelse(pct_u24 >= 0.6 & pct_u24 < 0.8, 1, 0),
         pct_u24_80_100pct = ifelse(pct_u24 >= 0.8 & pct_u24 <= 1, 1, 0)
         )

# Summarize how many municipalities fall in each bin per year
checking_u24 <- municipalcode_pct_u24 %>%
  group_by(year) %>%
  summarise(across(starts_with("pct_u24_"), ~ sum(. == 1)))

view(checking_u24)

# Save dataset for mapping purposes: one map per year (4 total),
# where each municipality will be colored according to its slaughter category
# (based on the dummy variables created from pct_u24)
write_xlsx(municipalcode_pct_u24, "C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Maps/municipalcodes_year_u24.xlsx")


# Create dummies for pct_u36 in 20% bins
municipalcode_pct_u36 <- municipalcode_pct_u36 %>%
  arrange(year) %>%
  mutate(pct_u36_0_20pct = ifelse(pct_u36 < 0.2, 1, 0),
         pct_u36_20_40pct = ifelse(pct_u36 >= 0.2 & pct_u36 < 0.4, 1, 0),
         pct_u36_40_60pct = ifelse(pct_u36 >= 0.4 & pct_u36 < 0.6, 1, 0),
         pct_u36_60_80pct = ifelse(pct_u36 >= 0.6 & pct_u36 < 0.8, 1, 0),
         pct_u36_80_100pct = ifelse(pct_u36 >= 0.8 & pct_u36 <= 1, 1, 0)
  )

# Summarize how many municipalities fall in each bin per year
checking_u36 <- municipalcode_pct_u36 %>%
  group_by(year) %>%
  summarise(across(starts_with("pct_u36_"), ~ sum(. == 1)))

view(checking_u36)

# Save dataset for mapping purposes: one map per year (4 total),
# where each municipality will be colored according to its slaughter category
# (based on the dummy variables created from pct_u36)
write_xlsx(municipalcode_pct_u36, "C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Maps/municipalcodes_year_u36.xlsx")

#-------------------------------------------------------------------------------
#MAPS 3: Tracking Municipal land cover over the years

# List of variable names to loop through
variables_maps <- c("deforest_tot_pct", "to_crop_pct", "pct_crop", 
                    "pct_pasture", "pct_forest")

# Create an empty list to store the datasets and summaries
datasets_list <- list()

# for (X in variables_maps) {
#   
#   # Create filtered dataset and store in list
#   datasets_list[[X]] <- municipal_main %>%
#     select(year, state, MunicipalCode, china_exposure_bin, !!sym(X)) %>%
#     filter(year>2014)%>%
#     mutate(state = recode(state,
#                           `11` = "RO",
#                           `15` = "PA",
#                           `51` = "MT",
#                           `52` = "GO"))%>%
#     # mutate(
#     #   exposure_category_bin = ntile(china_exposure_bin, 3)  # splits into 3 groups
#     # ) %>% mutate(
#     #   exposure_category_bin = case_when(
#     #     exposure_category_bin == 1 ~ "Low exposure",
#     #     exposure_category_bin == 2 ~ "Mid exposure",
#     #     exposure_category_bin == 3 ~ "High exposure"
#     #   ))
#   mutate(
#     exposure_category_bin = china_exposure_bin
#   ) %>%
#     group_by(state) %>%  
#     mutate(
#       exposure_category_bin = ntile(exposure_category_bin, 3), # splits into 3 groups
#       exposure_category_bin = case_when(
#         exposure_category_bin == 1 ~ "Low exposure",
#         exposure_category_bin == 2 ~ "Mid exposure",
#         exposure_category_bin == 3 ~ "High exposure"
#       )
#     ) %>%
#     ungroup()
#   
#   # Plot histogram
#   p <- ggplot(datasets_list[[X]], aes(x = year, y = .data[[X]], 
#                                     color = exposure_category_bin)) +
#     stat_summary(fun = mean, geom = "line", size = 1.2) +
#     scale_color_manual(
#       values = c(
#         "Low exposure" = "#13294B",  # dark blue
#         "Mid exposure" = "grey",    # black
#         "High exposure" = "#FF5F05"  # orange
#       )
#     ) +
#     labs(
#       x = "Year",
#       y = paste(X, "(%) by Year"),
#       color = "Exposure level",
#       title = paste("Trend in", X, "by Exposure to China Shock")
#     ) +
#     facet_wrap(~ state) +
#     theme_classic()
#   
#   print(p)
#   name <- paste0("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Images/", X, ".pdf")
#   ggsave(name, 
#          width=5.4, height=3.5, units="in")
# }

# Computing the average exposure per municipality
exposure_avg <- municipal_main %>%
  filter(year > 2014) %>%
  group_by(MunicipalCode) %>%
  summarize(avg_exposure = mean(china_exposure_bin, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(
    exposure_category_bin = ntile(avg_exposure, 3),
    exposure_category_bin = case_when(
      exposure_category_bin == 1 ~ "Low exposure",
      exposure_category_bin == 2 ~ "Mid exposure",
      exposure_category_bin == 3 ~ "High exposure"
    )
  ) %>%
  select(MunicipalCode, exposure_category_bin)



for (X in variables_maps) {
  
  # Create filtered dataset and store in list
  datasets_list[[X]] <- municipal_main %>%
    select(year, state, MunicipalCode, china_exposure_bin, !!sym(X)) %>%
    filter(year>2014)%>%
    left_join(exposure_avg, by = "MunicipalCode") %>%
    mutate(state = recode(state,
                          `11` = "RO",
                          `15` = "PA",
                          `51` = "MT",
                          `52` = "GO"))
  
  # Plot histogram
  p <- ggplot(datasets_list[[X]], aes(x = year, y = .data[[X]], 
                                      color = exposure_category_bin)) +
    stat_summary(fun = mean, geom = "line", size = 1.2) +
    scale_color_manual(
      values = c(
        "Low exposure" = "#13294B",  # dark blue
        "Mid exposure" = "grey",    # black
        "High exposure" = "#FF5F05"  # orange
      )
    ) +
    labs(
      x = "Year",
      y = paste(X, "(%) by Year"),
      color = "Exposure level",
      title = paste("Trend in", X, "by Average Exposure to China Shock")
    ) +
    facet_wrap(~ state) +
    theme_classic()
  
  print(p)
  name <- paste0("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Images/", X, ".pdf")
  ggsave(name, 
         width=5.4, height=3.5, units="in")
}


view(datasets_list$pct_forest)

#Graph 4: Trend in Slaughter Age Pre/Post Shock --------------------------------

#China_exposure_bin
# Select data for china_exposure and pct_u24
municipalcode_pct_u24 <- municipal_main  %>%
  select(year, state, MunicipalCode, pct_u24, china_exposure_bin, 
         china_exposure_trase, china_exposure_est)%>%
  filter(year>2014)%>%
  mutate(state = recode(state,
                        `11` = "RO",
                        `15` = "PA",
                        `51` = "MT",
                        `52` = "GO"))%>%
  left_join(exposure_avg, by = "MunicipalCode")
  # mutate(
  #   exposure_category_bin = china_exposure_bin #china_exposure_trase or china_exposure_est
  # ) %>%
  # group_by(state) %>%  
  # mutate(
  #   exposure_category_bin = ntile(exposure_category_bin, 3), # splits into 3 groups
  #   exposure_category_bin = case_when(
  #     exposure_category_bin == 1 ~ "Low exposure",
  #     exposure_category_bin == 2 ~ "Mid exposure",
  #     exposure_category_bin == 3 ~ "High exposure"
  #   )
  # ) %>%
  # ungroup()

# Select data for china_exposure_bin and pct_u36
municipalcode_pct_u36 <- municipal_main  %>%
  select(year, state, MunicipalCode, pct_u36, china_exposure_bin, 
         china_exposure_trase, china_exposure_est)%>%
  filter(year>2014)%>%
  mutate(state = recode(state,
                        `11` = "RO",
                        `15` = "PA",
                        `51` = "MT",
                        `52` = "GO"))%>%
  left_join(exposure_avg, by = "MunicipalCode")
  # mutate(
  #   exposure_category_bin = china_exposure_bin #china_exposure_trase or china_exposure_est
  # ) %>%
  # group_by(state) %>%  
  # mutate(
  #   exposure_category_bin = ntile(exposure_category_bin, 3), # splits into 3 groups
  #   exposure_category_bin = case_when(
  #     exposure_category_bin == 1 ~ "Low exposure",
  #     exposure_category_bin == 2 ~ "Mid exposure",
  #     exposure_category_bin == 3 ~ "High exposure"
  #   )
  # ) %>%
  # ungroup()



ggplot(municipalcode_pct_u24, aes(x = year, y = pct_u24, 
                                  color = exposure_category_bin)) +
  stat_summary(fun = mean, geom = "line", size = 1.2) +
  scale_color_manual(
    values = c(
      "Low exposure" = "#13294B",  # dark blue
      "Mid exposure" = "grey",    # grey
      "High exposure" = "#FF5F05"  # orange
    )
  ) +
  labs(
    x = "Year",
    y = "Percent of cattle slaughtered under 24 months",
    color = "Exposure level",
    title = "Trend in Slaughter Age by Exposure to China Shock"
  ) +
  facet_wrap(~ state) +
  theme_classic()

ggsave("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Images/pct_u24_over_years.pdf", 
       width=5.4, height=3.5, units="in")

ggplot(municipalcode_pct_u36, aes(x = year, y = pct_u36, 
                                  color = exposure_category_bin)) +
  stat_summary(fun = mean, geom = "line", size = 1.2) +
  scale_color_manual(
    values = c(
      "Low exposure" = "#13294B",  # dark blue
      "Mid exposure" = "grey",    # grey
      "High exposure" = "#FF5F05"  # orange
    )
  ) +
  labs(
    x = "Year",
    y = "Percent of cattle slaughtered under 36 months",
    color = "Exposure level",
    title = "Trend in Slaughter Age by Exposure to China Shock"
  ) +
  facet_wrap(~ state) +
  theme_classic()

ggsave("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Images/pct_u36_over_years.pdf", 
       width=5.4, height=3.5, units="in")


#Graph 5: Purchases by slaughterhouse with approval by year --------------------

load("municipal_trans.Rdata")

ever_approved <- municipal_trans %>%
  group_by(CompanyCnpjId) %>%
  summarise(ever_approved = any(approved == 1)) %>%
  filter(ever_approved) %>%
  pull(CompanyCnpjId)

purchases_approval <- municipal_trans %>%
  select(ExporterMunicipalCode, CompanyCnpjId, year, 
         Company, SIF, head_u24_male, head_tot, approved) %>%
  filter(year > 2012) %>%
  filter(CompanyCnpjId %in% ever_approved) %>%
  mutate(tot_purchased = head_tot*approved, #head_tot
         state = substr(ExporterMunicipalCode, 1, 2))
  
unique(purchases_approval$year)

purchases_approval <- purchases_approval %>%
  filter(state %in% c('11', '15', '51', '52')) %>%
  filter(year < 2021) %>%
  mutate(state = recode(state,
                        `11` = "RO",
                        `15` = "PA",
                        `51` = "MT",
                        `52` = "GO")) 

purchases_approval2 <- purchases_approval %>%
  mutate(tot_purchased = replace(tot_purchased, is.na(tot_purchased), 0)) %>%
  group_by(year,state) %>%
  summarise(total_purchased = sum(tot_purchased), .groups = "drop")


ggplot(purchases_approval2, aes(x = year, y = total_purchased)) +
  geom_line(color = "#FF5F05", size = 1.2) +
  labs(x = "Year",
       y = "Total Cattle Purchased",
       title = "Purchases by China-Exporting Slaughterhouses"
  ) +
  facet_wrap(~ state) +
  scale_y_continuous(labels = comma) +
  scale_x_continuous(breaks = unique(purchases_approval2$year)) +
  theme_classic() +
  theme(
    axis.text = element_text(size = 12), # Larger text for poster
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 16, hjust = 0.5)
  )


ggplot(purchases_approval2, aes(x = year, y = total_purchased)) +
  geom_vline(xintercept = 2014, linetype = "dashed", color = "#FF5F05", size = 0.8) + 
  geom_vline(xintercept = 2015, linetype = "dashed", color = "#FF5F05", size = 0.8) + 
  geom_line(color = "#13294B", size = 1.2) + 
  geom_point(color = "#13294B", size = 3) +
  annotate("text", x = 2014.1, y = max(purchases_approval2$total_purchased, na.rm = TRUE) , 
           label = "Ban Lifted", color = "#FF5F05", size = 2, vjust = 1, hjust = 0) + 
  annotate("text", x = 2015.1, y = max(purchases_approval2$total_purchased, na.rm = TRUE), 
           label = "Age requirement", color = "#FF5F05", size = 2, vjust = 1, hjust = 0) + 
  labs(
    x = "Year",
    y = "Total Cattle Purchased",
    title = "Purchases by China-Exporting Slaughterhouses"
  ) +
  facet_wrap(~ state, scales = "free_y", ncol = 2) +
  scale_y_continuous(labels = comma) +
  scale_x_continuous(breaks = seq(min(purchases_approval2$year, na.rm = TRUE), 
                                  max(purchases_approval2$year, na.rm = TRUE), by = 1)) +
  theme_classic() +
  theme(
    plot.title = element_text(size = 14, hjust = 0.5), 
    axis.title = element_text(size = 14), 
    axis.text = element_text(size = 12), 
    panel.grid.major.y = element_line(color = "grey80", size = 0.2) 
  )

ggplot(purchases_approval2, aes(x = year, y = total_purchased, color = state)) +
  geom_vline(xintercept = 2014, linetype = "dashed", color = "#FF5F05", size = 0.8) + 
  geom_vline(xintercept = 2015, linetype = "dashed", color = "#FF5F05", size = 0.8) + 
  geom_line(size = 1.2) + 
  geom_point(size = 3) +
  annotate("text", x = 2014.1, y = max(purchases_approval2$total_purchased, na.rm = TRUE), 
           label = "Ban Lifted", color = "#FF5F05", size = 3, vjust = 1, hjust = 0) + 
  annotate("text", x = 2015.1, y = max(purchases_approval2$total_purchased, na.rm = TRUE), 
           label = "Age requirement", color = "#FF5F05", size = 3, vjust = 1, hjust = 0) + 
  labs(
    x = "Year",
    y = "Total Cattle Purchased",
    title = "Purchases by China-Exporting Slaughterhouses",
    color = "State"
  ) +
  scale_y_continuous(labels = comma) +
  scale_x_continuous(breaks = seq(min(purchases_approval2$year, na.rm = TRUE), 
                                  max(purchases_approval2$year, na.rm = TRUE), by = 1)) +
  theme_classic() +
  theme(
    plot.title = element_text(size = 14, hjust = 0.5), 
    axis.title = element_text(size = 14), 
    axis.text = element_text(size = 12), 
    panel.grid.major.y = element_line(color = "grey80", size = 0.2),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 11)
  )

ggsave("/home/mpotto/Code/Flavia/brazil_beef_exports_to_china/Images/Trend_in_Purchases_years_version_3.pdf", 
       width=5.4, height=3.5, units="in")

#MAPS 1: Count of slaughterhouses certified for export by year ----------------- 

#Dataset to create map (4 maps in total: 2011, 2019, 2023, 2024) with cities
#in RO, PA, MT, and GO that have approved slaugheterhouses
expor_slaughterhouses_mapa <- read_excel("Relation _ slaughterhouses _ enabled_adj.xlsx") %>%
  mutate(MunicipalCode = as.integer(MunicipalCode)) %>%
  filter(State %in% c("PA", "RO", "GO", "MT")) %>%
  select(State, Municipality, MunicipalCode, Establishment, SIF, 
         Year_Qualification)

years <- 2013:2020

cumulative_df <- expor_slaughterhouses_mapa %>%
  select(State, SIF, Year_Qualification) %>%
  # Set all qualifications before 2014 to 2015 so they start counting after the ban was lifted
  mutate(Year_Qualification = ifelse(Year_Qualification < 2015, 2015, Year_Qualification)) %>%
  group_by(State) %>%
  summarise(SIFs = list(SIF), Years = list(Year_Qualification)) %>%
  rowwise() %>%
  mutate(
    cum_counts = list(sapply(years, function(y) sum(!is.na(unlist(Years)) & unlist(Years) <= y)))
  ) %>%
  unnest(cols = c(cum_counts)) %>%
  ungroup() %>%
  mutate(
    Year = rep(years, times = n_distinct(State)),
    Approved = cum_counts
  ) %>%
  select(State, Year, Approved)

# Plot
ggplot(cumulative_df, aes(x = Year, y = Approved, color = State)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = years) +
  scale_y_continuous(labels = comma) +
  labs(
    x = "Year",
    y = "Approved Slaughterhouses",
    title = "Approved Slaughterhouses by Year in Each State",
    color = "State"
  ) +
  theme_classic() +
  theme(
    plot.title = element_text(size = 14, hjust = 0.5),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 11)
  )

ggsave("/home/mpotto/Code/Flavia/brazil_beef_exports_to_china/Images/Approved_slaughterhouses_by_state_year.pdf", 
       width=5.4, height=3.5, units="in")

#Investigating PA in 2023

# Let us first check if a few companies account for most of the purchases
# and whether their activity changed in 2023.

purchases_PA <- purchases_approval %>%
  filter(state == "PA", approved == 1) %>%
  group_by(year, Company) %>%
  summarise(total = sum(tot_purchased), .groups = "drop")

ggplot(purchases_PA, aes(x = year, y = total, color = Company)) +
  geom_line(size = 1.1) +
  labs(title = "Purchases by Company in PA", y = "Total purchased", x = "Year") +
  theme_classic() +
  theme(legend.position = "bottom")

ggsave("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Images/Trend_in_Purchases_PA_years.pdf", 
       width=5.4, height=3.5, units="in")

purchases_approval %>%
  filter(state == "PA") %>%
  distinct(year)

purchases_PA%>%
  distinct(year)

purchases_approval %>%
  filter(state == "PA", year == 2023) %>%
  count(approved)

# In 2023, all purchases recorded in PA were from non-approved 
#slaughterhouses (approved == 0)

# Investigatin MT in 2019

municipalcode_pct_u24 %>%
  filter(state == "MT", year %in% c("2016","2017","2018","2019")) %>%
  ggplot(aes(x = pct_u24)) +
  geom_histogram(bins = 30, fill = "#FF5F05", color = "white") +
  facet_wrap(~ year) +
  labs(title = "Distribution of pct_u24 in MT by year",
       x = "% under 24", y = "Number of Municipalities") +
  theme_classic()

ggsave("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Images/Distribution_pct_u24_MT_years.pdf", 
       width=5.4, height=3.5, units="in")

municipalcode_pct_u24 %>%
  filter(state == "MT", year %in% c(2016, 2017, 2018, 2019)) %>%
  ggplot(aes(x = factor(year), y = pct_u24)) +
  geom_boxplot(fill = "#FF5F05", alpha = 0.7) +
  labs(title = "Distribution of pct_u24 in MT (2016-2019)",
       x = "Year", y = "% under 24") +
  theme_classic()

ggsave("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Images/Boxplot_pct_u24_MT_years.pdf", 
       width=5.4, height=3.5, units="in")




# New code =====================================================================

load("property_highvol.Rdata")
setwd("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Images")

evolution_state <- property_highvol %>%
  group_by(Year, state) %>%
  summarise(
    total_props = n(),
    high_props = sum(high_volume == 1, na.rm = TRUE),
    perc_high = high_props / total_props * 100,
    .groups = "drop"
  )

ggplot(evolution_state, aes(x = Year, y = perc_high, color = state)) +
  geom_line(size = 1) +
  geom_point() +
  labs(
    x = "Year",
    y = "% High-volume properties",
    title = "Evolution of high-volume properties by state"
  ) +
  theme_classic()


ggsave("evolution_by_state.pdf", 
       width=5.4, height=3.5, units="in")

# filter only high volume
highvol_subset <- property_highvol %>%
  filter(high_volume == 1)

# compute mean by state
state_means <- highvol_subset %>%
  group_by(state) %>%
  summarise(mean_u24_male = mean(head_u24_male, na.rm = TRUE), .groups = "drop")

# density plot with mean lines
ggplot(highvol_subset, aes(x = state, y = head_u24_male, fill = state)) +
  geom_boxplot(outlier.alpha = 0.2) +
  labs(
    title = "Distribution of head_u24_male by State (High Volume Properties Only)",
    x = "State",
    y = "head_u24_male"
  ) +
  theme_classic() +
  theme(legend.position = "none")+ 
  stat_summary(fun = mean, geom = "point", shape = 20, size = 3, color = "red")

ggsave("distribution_u24_by_state.pdf", 
       width=5.4, height=3.5, units="in")

#Let us see how disbalanced is our panel
# First, let us create a variable that indicates if we have data for every state
#in every year
panel_balance <- property_highvol %>%
  filter(!is.na(state)) %>%
  group_by(Year, state) %>%
  summarise(n = n(), .groups = "drop") %>%
  # ensure complete grid so absent combos appear
  complete(
    Year = sort(unique(property_highvol$Year)),
    state = sort(unique(property_highvol$state)),
    fill = list(n = 0)
  ) %>%
  mutate(
    present = if_else(n > 0, "Present", "Absent"),
    Year = as.factor(Year),        
    state = as.factor(state),
    present = factor(present, levels = c("Absent", "Present"))
  )

# tile plot
ggplot(panel_balance, aes(x = Year, y = state, fill = present)) +
  geom_tile(color = "white") +
  scale_fill_manual(values = c("Absent" = "pink", "Present" = "steelblue"),
                    name = "State presence") +
  labs(
    title = "Panel Balance: Presence of States by Year",
    x = "Year",
    y = "State"
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

ggsave("panel_balance.pdf", 
       width=5.4, height=3.5, units="in")

# Lets us calculate the aggregate average head_tot per state per year
state_year_avg <- property_highvol %>%
  group_by(Year, state) %>%
  summarise(avg_head_tot = mean(head_tot, na.rm = TRUE), .groups = "drop")

# Next, let us do a time series plot
ggplot(state_year_avg, aes(x = Year, y = avg_head_tot, color = state, group = state)) +
  geom_line(size = 1) +
  geom_point() +
  labs(
    title = "Average head_tot per Year by State",
    x = "Year",
    y = "Average head_tot",
    color = "State"
  ) +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("Average_head_tot_per_Year_by_State.pdf", 
       width=5.4, height=3.5, units="in")


# compute statistics for head_u24_male
highvol_stats_u24 <- property_highvol %>%
  filter(high_volume == 1) %>%
  group_by(Year) %>%
  summarise(
    head_u24_mean = mean(head_u24_male, na.rm = TRUE),
    head_u24_sd   = sd(head_u24_male, na.rm = TRUE),
    head_u24_median = median(head_u24_male, na.rm = TRUE),
    threshold = first(threshold),   # keep the national threshold
    .groups = "drop"
  ) %>%
  arrange(Year)


# Plot the evolution
ggplot(highvol_stats_u24, aes(x = factor(Year))) +
  # mean line
  geom_line(aes(y = head_u24_mean, group = 1), color = "#FF5F05", size = 1) +
  # median line
  geom_line(aes(y = head_u24_median, group = 1), color = "#13294B", size = 1, 
            linetype = "dashed") +
  # threshold line
  geom_line(aes(y = threshold, group = 1), color = "red", size = 1, 
            linetype = "dotted") +
  labs(
    title = "High-Volume Properties: Evolution of head_u24_male",
    x = "Year",
    y = "head_u24_male",
    caption = "Solid = mean; dashed = median; dotted = threshold"
  ) +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("Evolution_head_u24_male_high_volume.pdf", 
       width=5.4, height=3.5, units="in")


# Event Study graph-------------------------------------------------------------

setwd("/home/mpotto/Code/Flavia/brazil_beef_exports_to_china/Data")
load("company_exposure.Rdata")
load("municipal_trans.Rdata")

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

# Because the company buys from multiple sellers in a year, the dataset 
# may contain multiple rows for the same (year, CompanyCnpjId) pair.  
# We use distinct() to keep only unique combinations of (year, CompanyCnpjId, approved),  
# ensuring no duplicates remain before joining.
municipal_trans_unique <- municipal_trans %>%
  distinct(year, CompanyCnpjId, approved)

agreg_CNPJ_hv <- left_join(
  agreg_CNPJ_hv,
  municipal_trans_unique,
  by = c("year", "CompanyCnpjId")
)

approval_years <- municipal_trans_unique %>%
  group_by(CompanyCnpjId) %>%
  filter(any(approved == 1)) %>%   # only companies that have been approved
  summarise(
    approval_year = min(year[approved == 1]),
    .groups = "drop"
  )

event_data <- agreg_CNPJ_hv %>%
  inner_join(approval_years, by = "CompanyCnpjId") %>%  #keeping only companies that are approved
  mutate(
    rel_year = year - approval_year
  )

event_data <- event_data %>%
  filter(
    !(year == 2023),   # exclude year 2023
  )


total_slaughterhouse_year <- municipal_trans %>%
  group_by(CompanyCnpjId, year) %>%
  summarise(
    head_tot = sum(head_tot),
    head_male = sum(head_male),
    head_u24_male = sum(head_u24_male),
    head_u36_male = sum(head_u36_male),
    .groups = "drop"
  )

event_data <- left_join(
    event_data,
    total_slaughterhouse_year,
    by = c("year", "CompanyCnpjId")
  )

avg_event <- event_data %>%
  group_by(rel_year) %>%
  summarise(
    percent_high = ifelse(
      sum(n_high_volume, na.rm = TRUE) + sum(n_low_volume, na.rm = TRUE) == 0,
      0,
      sum(n_high_volume, na.rm = TRUE) /
        (sum(n_high_volume, na.rm = TRUE) + sum(n_low_volume, na.rm = TRUE))
    ),
    percent_head_high = ifelse(
      sum(head_tot, na.rm = TRUE) == 0,
      0,
      sum(head_tot_hv, na.rm = TRUE) / sum(head_tot, na.rm = TRUE)
    ),
    percent_u24_high = ifelse(
      sum(head_u24_male, na.rm = TRUE) == 0,
      0,
      sum(head_u24_male_hv, na.rm = TRUE) / sum(head_u24_male, na.rm = TRUE)
    ),
    percent_u36_high = ifelse(
      sum(head_u36_male, na.rm = TRUE) == 0,
      0,
      sum(head_u36_male_hv, na.rm = TRUE) / sum(head_u36_male, na.rm = TRUE)
    ),
    n_firms = n(),
    .groups = "drop"
  )

#avg_event <- subset(avg_event, rel_year > -7 & rel_year < 4)

# Plot 1: share of sellers that are high volume
ggplot(avg_event, aes(x = rel_year, y = percent_high)) +
  geom_line(color = "#13294B", size = 1) +
  geom_point(color = "#13294B", size = 2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Share of High-Volume Sellers to Approved Slaughterhouses",
    x = "Years relative to approval (0 = approval year)",
    y = "Percent of sellers (high volume)"
  ) +
  theme_classic()


ggsave("/home/mpotto/Code/Flavia/brazil_beef_exports_to_china/Images/Event1.pdf", 
       width=5.4, height=3.5, units="in")

# Plot 2: share of heads sold by high-volume producers
ggplot(avg_event, aes(x = rel_year, y = percent_head_high)) +
  geom_line(color = "#13294B", size = 1) +
  geom_point(color = "#13294B", size = 2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Share of Heads from High-Volume Producers to Approved Slaughterhouses",
    x = "Years relative to approval (0 = approval year)",
    y = "Percent of heads (high volume)"
  ) +
  theme_classic()

ggsave("/home/mpotto/Code/Flavia/brazil_beef_exports_to_china/Images/Event2.pdf", 
       width=5.4, height=3.5, units="in")


# Plot 3: share of heads under 24 sold by high-volume producers
ggplot(avg_event, aes(x = rel_year, y = percent_u24_high)) +
  geom_line(color = "#13294B", size = 1) +
  geom_point(color = "#13294B", size = 2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Share of Heads under 24 Months from High-Volume Producers to Approved Slaughterhouses",
    x = "Years relative to approval (0 = approval year)",
    y = "Percent of heads (high volume)"
  ) +
  theme_classic()

ggsave("/home/mpotto/Code/Flavia/brazil_beef_exports_to_china/Images/Event3.pdf", 
       width=5.4, height=3.5, units="in")

# Plot 4: share of heads under 36 sold by high-volume producers
ggplot(avg_event, aes(x = rel_year, y = percent_u36_high)) +
  geom_line(color = "#13294B", size = 1) +
  geom_point(color = "#13294B", size = 2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Share of Heads under 36 Months from High-Volume Producers to Approved Slaughterhouses",
    x = "Years relative to approval (0 = approval year)",
    y = "Percent of heads (high volume)"
  ) +
  theme_classic()

ggsave("/home/mpotto/Code/Flavia/brazil_beef_exports_to_china/Images/Event4.pdf", 
       width=5.4, height=3.5, units="in")

# Checking the municipal_main data set -----------------------------------------

colnames(municipal_main)

#Create a state variable
municipal_main <- municipal_main %>%
  mutate(
    state = recode(state,
                   `11` = "RO",
                   `15` = "PA",
                   `51` = "MT",
                   `52` = "GO"
    )
  )

# Check panel balance for municipal_main
panel_balance <- municipal_main %>%
  filter(!is.na(state)) %>%
  group_by(year, state) %>%
  summarise(n = n(), .groups = "drop") %>%
  # ensure complete grid so absent combos appear
  complete(
    year = sort(unique(municipal_main$year)),
    state = sort(unique(municipal_main$state)),
    fill = list(n = 0)
  ) %>%
  mutate(
    present = if_else(n > 0, "Present", "Absent"),
    year = as.factor(year),        
    state = as.factor(state),
    present = factor(present, levels = c("Absent", "Present"))
  )

# Tile plot
ggplot(panel_balance, aes(x = year, y = state, fill = present)) +
  geom_tile(color = "white") +
  scale_fill_manual(values = c("Absent" = "pink", "Present" = "steelblue"),
                    name = "State presence") +
  labs(
    title = "Panel Balance: Presence of States by Year",
    x = "Year",
    y = "State"
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )
