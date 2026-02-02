library(ggplot2)
library(gridExtra)

setwd("C:/Users/marins/Box/brazil_beef_exports_to_china")

load("Data/municipal_main.Rdata")

#graphs to start:
#number of approved slaughterhouses and total export by year 
#choropleth map of exposure to china 
#graph binary exposure but annually 

china_freq <- ggplot(data = municipal_main, aes(china_exposure_bin)) + geom_histogram()
sif_freq <- ggplot(data = municipal_main, aes(share_SIF)) + geom_histogram()
head_freq <- ggplot(data = municipal_main, aes(head_tot)) + geom_histogram()
print(china_freq)
print(sif_freq)
print(head_freq)

municipal_main$muni_exporter_count <- 1 
municipal_av <- municipal_main %>%
  group_by(year) %>%
  summarise(Heads_tot = mean(head_tot),
 #           Heads_SIF = mean(Heads_SIF),
#            china_exposure = mean(china_exposure),
 #           share_SIF = mean(share_SIF),
            pct_forest = mean(pct_forest),
            pct_crop = mean(pct_crop),
            deforest_tot_pct = mean(deforest_tot_pct),
            deforest_past_pct = mean(deforest_past_pct),
            to_crop_pct = mean(to_crop_pct),
            muni_exporter_count = sum(muni_exporter_count))



ggplot(data = municipal_av, aes_string(x = year, y = Heads_tot)) +
  geom_line() +  # Use geom_line for a line plot (can change depending on your data)
  labs(x = "Year", y = "Heads to exporter", title = paste("Plot of heads exported")) +
  theme_minimal()

#need to work on this loop

y_vars <- c("Heads_tot", "muni_exporter_count")

plot_multiple_variables <- function(data, y_vars, x_var = "year") {
  # Loop over each variable in y_vars
  for (y_var in y_vars) {
    # Create the plot name
    plot_name <- paste0("plot_", y_var)
    
    # Create the plot object
    plot_object <- ggplot(data = municipal_av, aes(x = x_var, y = y_var)) +
      geom_line() +  # Use geom_line for a line plot (can change depending on your data)
      labs(x = x_var, y = y_var, title = paste("Plot of", y_var)) +
      theme_minimal()
    
    # Assign the plot object to a variable with the name `plot_<y_var>`
    assign(plot_name, plot_object, envir = .GlobalEnv)
    # Add the plot to the list
    plot_list[[paste0("plot_", y_var)]] <- plot_object
    
    # Optionally, print the plot to the screen
    print(plot_object)  
  }
}

# Example usage
municipal_av <- your_dataset  # Replace with your actual dataset
y_vars <- c("variable1", "variable2", "variable3")  # Replace with your actual variables

# Store the plots in a variable
plots <- plot_multiple_variables(municipal_av, y_vars)

# Now you can access the plots from the list
plots$plot_variable1
plots$
# Example usage:
# Assuming 'municipal_main' is your dataset and you want to plot columns like 'population', 'employment_rate', 'gdp'
y_variables <- c("Heads_tot", "china_exposure", "share_SIF")
plot_multiple_variables(municipal_av, y_vars = y_variables)
grid.arrange(plot_share_SIF, plot_share_SIF, plot_china_exposure)