library(ggplot2)
library(gridExtra)
library(scales)
library(ggthemes)
library(dplyr)
library(writexl)

setwd("C:/Users/lacas/OneDrive/FLÁVIA/PhD/Research/brazil_beef_exports_to_china/Data")
setwd("C:/Users/marins/Box/brazil_beef_exports_to_china/Data")

load("municipal_main.Rdata")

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

#-------------------------------------------------------------------------------
#MAPS 1: Count of slaughterhouses in our study region certified for export 
#by year

#Dataset to create map (4 maps in total: 2011, 2019, 2023, 2024) with cities
#in RO, PA, MT, and GO that have approved slaugheterhouses
expor_slaughterhouses_mapa <- read_excel("Relation _ slaughterhouses _ enabled_adj.xlsx") %>%
  mutate(MunicipalCode = as.integer(MunicipalCode)) %>%
  filter(State %in% c("PA", "RO", "GO", "MT")) %>%
  select(State, Municipality, MunicipalCode, Establishment, SIF, 
         Year_Qualification) %>%
  mutate(Year_2011 = ifelse(Year_Qualification <= 2011, 1, 0),
         Year_2019 = ifelse(Year_Qualification <= 2019, 1, 0),
         Year_2023 = ifelse(Year_Qualification <= 2023, 1, 0),
         Year_2024 = ifelse(Year_Qualification <= 2024, 1, 0))

write_xlsx(expor_slaughterhouses_mapa, "C:/Users/lacas/OneDrive/FLÁVIA/PhD/Research/brazil_beef_exports_to_china/Maps/slaughterhouses_approve_year.xlsx")

#-------------------------------------------------------------------------------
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
write_xlsx(municipalcode_pct_u24, "C:/Users/lacas/OneDrive/FLÁVIA/PhD/Research/brazil_beef_exports_to_china/Maps/municipalcodes_year_u24.xlsx")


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
write_xlsx(municipalcode_pct_u36, "C:/Users/lacas/OneDrive/FLÁVIA/PhD/Research/brazil_beef_exports_to_china/Maps/municipalcodes_year_u36.xlsx")

#-------------------------------------------------------------------------------
#MAPS 3: Tracking Municipal land cover over the years

# List of variable names to loop through
variables_maps <- c("deforest_tot_pct", "to_crop_pct", "pct_crop", 
                    "pct_pasture", "pct_forest", "china_exposure_bin")

# Create an empty list to store the datasets and summaries
datasets_list <- list()
checking_list <- list()

for (X in variables_maps) {
  
  # Create filtered dataset and store in list
  datasets_list[[X]] <- municipal_main %>%
    select(year, state, MunicipalCode, !!sym(X)) %>%
    filter(year %in% c("2012", "2014", "2016", "2018"))
  
  # Plot histogram
  p <- ggplot(datasets_list[[X]], aes(x = .data[[X]])) +
    geom_histogram(bins = 50, fill = "#13294B", color = "white") +
    facet_wrap(~ year) +
    labs(title = paste("Distribution of", X, "(%), by Year"),
         x = X,
         y = "Number of Municipalities") +
    theme_classic()
  
  print(p)
  
  # Create binned dummies (assign back!)
  df_binned <- datasets_list[[X]] %>%
    arrange(year) %>%
    mutate(pct_0_20   = ifelse(.data[[X]] < 0.2, 1, 0),
           pct_20_40  = ifelse(.data[[X]] >= 0.2 & .data[[X]] < 0.4, 1, 0),
           pct_40_60  = ifelse(.data[[X]] >= 0.4 & .data[[X]] < 0.6, 1, 0),
           pct_60_80  = ifelse(.data[[X]] >= 0.6 & .data[[X]] < 0.8, 1, 0),
           pct_80_100 = ifelse(.data[[X]] >= 0.8 & .data[[X]] <= 1, 1, 0))
  
  # Store updated dataset
  datasets_list[[X]] <- df_binned
  
  # Summarize how many municipalities fall in each bin per year
  checking_list[[X]] <- df_binned %>%
    group_by(year) %>%
    summarise(across(starts_with("pct_"), ~ sum(. == 1)))
}

view(checking_list)
view(datasets_list$pct_forest)


#-------------------------------------------------------------------------------
#Graph 4: Trend in Slaughter Age Pre/Post Shock

#China_exposure_bin
# Select data for china_exposure and pct_u24
municipalcode_pct_u24 <- municipal_main  %>%
  select(year, state, MunicipalCode, pct_u24, china_exposure_bin, 
         china_exposure_trase, china_exposure_est)%>%
  mutate(state = recode(state,
                        `11` = "RO",
                        `15` = "PA",
                        `51` = "MT",
                        `52` = "GO"))%>%
  mutate(
    exposure_category_bin = ntile(china_exposure_bin, 3)  # splits into 3 groups
  ) %>% mutate(
    exposure_category_bin = case_when(
      exposure_category_bin == 1 ~ "Low exposure",
      exposure_category_bin == 2 ~ "Mid exposure",
      exposure_category_bin == 3 ~ "High exposure"
    ))%>%
  mutate(
    exposure_category_trase = ntile(china_exposure_trase, 3)  # splits into 3 groups
  ) %>% mutate(
    exposure_category_trase = case_when(
      exposure_category_trase == 1 ~ "Low exposure",
      exposure_category_trase == 2 ~ "Mid exposure",
      exposure_category_trase == 3 ~ "High exposure"
    ))%>%
  mutate(
    exposure_category_est = ntile(china_exposure_est, 3)  # splits into 3 groups
  ) %>% mutate(
    exposure_category_est = case_when(
      exposure_category_est == 1 ~ "Low exposure",
      exposure_category_est == 2 ~ "Mid exposure",
      exposure_category_est == 3 ~ "High exposure"
    ))

# Select data for china_exposure_bin and pct_u36
municipalcode_pct_u36 <- municipal_main  %>%
  select(year, state, MunicipalCode, pct_u36, china_exposure_bin, 
         china_exposure_trase, china_exposure_est)%>%
  mutate(state = recode(state,
                        `11` = "RO",
                        `15` = "PA",
                        `51` = "MT",
                        `52` = "GO"))%>%
  mutate(
    exposure_category_bin = ntile(china_exposure_bin, 3)  # splits into 3 groups
  ) %>% mutate(
    exposure_category_bin = case_when(
      exposure_category_bin == 1 ~ "Low exposure",
      exposure_category_bin == 2 ~ "Mid exposure",
      exposure_category_bin == 3 ~ "High exposure"
    ))%>%
  mutate(
    exposure_category_trase = ntile(china_exposure_trase, 3)  # splits into 3 groups
  ) %>% mutate(
    exposure_category_trase = case_when(
      exposure_category_trase == 1 ~ "Low exposure",
      exposure_category_trase == 2 ~ "Mid exposure",
      exposure_category_trase == 3 ~ "High exposure"
    ))%>%
  mutate(
    exposure_category_est = ntile(china_exposure_est, 3)  # splits into 3 groups
  ) %>% mutate(
    exposure_category_est = case_when(
      exposure_category_est == 1 ~ "Low exposure",
      exposure_category_est == 2 ~ "Mid exposure",
      exposure_category_est == 3 ~ "High exposure"
    ))



ggplot(municipalcode_pct_u24, aes(x = year, y = pct_u24, 
                                  color = exposure_category_bin)) +
  stat_summary(fun = mean, geom = "line", size = 1.2) +
  scale_color_manual(
    values = c(
      "Low exposure" = "#13294B",  # dark blue
      "Mid exposure" = "black",    # black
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

ggplot(municipalcode_pct_u36, aes(x = year, y = pct_u36, 
                                  color = exposure_category_bin)) +
  stat_summary(fun = mean, geom = "line", size = 1.2) +
  scale_color_manual(
    values = c(
      "Low exposure" = "#13294B",  # dark blue
      "Mid exposure" = "black",    # black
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



