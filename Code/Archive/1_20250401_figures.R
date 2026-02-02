library(ggplot2)
library(gridExtra)
library(scales)
library(ggthemes)
library(dplyr)

#setwd("C:/Users/lacas/OneDrive/FL?VIA/PhD/Research/brazil_beef_exports_to_china/Data")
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

variables <- c("head_tot", "share_SIF", "china_exposure_bin", "china_exposure_trase", "china_exposure_est")
histograms <- plot_histograms(municipal_main, variables)

grid.arrange(histograms$hist_head_tot, histograms$hist_share_SIF, 
             histograms$hist_china_exposure_bin, histograms$hist_china_exposure_est, ncol = 2)

grid.arrange(histograms$hist_china_exposure_est, histograms$hist_china_exposure_trase)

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
      labs(x = x_var, y = y_var, title = paste("Plot of", y_var, "over", x_var)) +
      scale_y_continuous(labels = scales::label_comma()) +
      theme_classic()
    
    # Assign the plot object to a variable in the global environment
    assign(plot_name, plot_object, envir = .GlobalEnv)
    
    # Print the plot
    print(plot_object)  
  }
}

# Example usage:
# Assuming 'municipal_main' is your dataset and you want to plot columns like 'population', 'employment_rate', 'gdp'
y_variables <- c("Heads_tot", "china_exposure_est", "china_exposure_trase",  "china_exposure_bin", "share_SIF")
plot_multiple_variables(municipal_av, y_vars = y_variables)

grid.arrange(plot_Heads_tot, plot_share_SIF, plot_china_exposure_est, plot_china_exposure_bin, ncol = 2)

#graphs by state -- transactions and trase only 
