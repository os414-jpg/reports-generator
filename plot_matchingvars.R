plot_matching_variables = function(data, start_year, ex_ante = 'false', additionality = TRUE) {
  
  names(data) <- gsub("^fcc", "cpc", names(data)) # This changes the column names from fcc to cpc to allow varying inputs
  data <- data[, !duplicated(names(data))]
  
  
  # select and prepare the relevant columns from the data
  cont_data = data %>%
    dplyr::select(type, elevation, slope, access, starts_with('cpc'))
  
  # convert cpc variables to percentages by multiplying them by 100
  cont_data <- st_drop_geometry(cont_data)
  cont_data[, 5:ncol(cont_data)] = 100 * cont_data[, 5:ncol(cont_data)]
  
  # reshape the data for plotting
  cont_data = melt(cont_data, id.vars = c('type'))
  
  # dynamically create variable labels based on the start_year
  variable_labels = c(
    paste0("Deforestation ", start_year - 10, " (%)"),
    paste0("Deforestation ", start_year - 5, " (%)"),
    paste0("Deforestation ", start_year, " (%)"),
    paste0("Forest cover ", start_year - 10, " (%)"),
    paste0("Forest cover ", start_year - 5, " (%)"),
    paste0("Forest cover ", start_year, " (%)"),
    "Inaccessibility (mins)",
    paste0("Slope (", intToUtf8(176), ")"),  # slope in degrees (°)
    "Elevation (m)"
  )
  
  # set the variable column to be a factor with the above labels
  cont_data$variable = factor(cont_data$variable, 
                              levels = c('cpc10_d', 'cpc5_d', 'cpc0_d', 
                                         'cpc10_u', 'cpc5_u', 'cpc0_u', 
                                         'access', 'slope', 'elevation'),
                              labels = variable_labels)
  
 # set plot labels and colours based on the value of additionality
 # if (additionality == TRUE) {
    plot_labels = c('Counter Factual', 'Project')
    colours = c('purple', 'green')
 #} else {
 #   plot_labels = c('Counter Factual', 'Buffer')
 #   colours = c('blue', 'pink')
 # }
  
 # map the type column to the plot labels for consistent labelling
 #  if (additionality == TRUE) {
  cont_data$type = ifelse(cont_data$type == 'Counter Factual', plot_labels[1],
                          ifelse(cont_data$type == 'Project', plot_labels[2], cont_data$type))
 # } else {
 #   cont_data$type = ifelse(cont_data$type == 'Counter Factual', plot_labels[1],
 #                          ifelse(cont_data$type == 'Buffer', plot_labels[2], cont_data$type))
 # }
 # define colours for each type
  names(colours) = plot_labels
  
  # initialise an empty plotly object to store all the traces
  plot = plot_ly()
  
  # loop through each variable and generate density plots for project and counterfactual
  for (i in seq_along(variable_labels)) {
    
    # filter data for the project and calculate density
    filt_data_proj = cont_data %>%
      filter(variable == variable_labels[i] & type == plot_labels[2])
    
    # calculate density for project data and create a data frame
    density_proj = density(na.omit(filt_data_proj$value), adjust = 10) # added an na.omit
    filt_data_proj_df = data.frame(x = density_proj$x, y = density_proj$y)
    
    # ensure x-values are greater than or equal to 0
    filt_data_proj_df = filt_data_proj_df %>% filter(x >= 0)
    
    # filter out values greater than 100 for percentage variables
    if (variable_labels[i] %in% c(
      paste0("Deforestation ", start_year - 10, " (%)"),
      paste0("Deforestation ", start_year - 5, " (%)"),
      paste0("Deforestation ", start_year, " (%)"),
      paste0("Forest cover ", start_year - 10, " (%)"),
      paste0("Forest cover ", start_year - 5, " (%)"),
      paste0("Forest cover ", start_year, " (%)"))) {
      
      filt_data_proj_df = filt_data_proj_df %>% filter(x <= 100)
    }
    
    # filter data for the counterfactual and calculate density
    # filter data for the counterfactual
    filt_data_cf = cont_data %>%
      filter(variable == variable_labels[i] & type == plot_labels[1])
    
    # ensure the object always exists, even if empty
    if (nrow(filt_data_cf) > 1) {
      density_cf = density(na.omit(filt_data_cf$value), adjust = 10) # added an na.omit
      filt_data_cf_df = data.frame(x = density_cf$x, y = density_cf$y) %>%
        filter(x >= 0)
    } else {
      warning(paste("Skipping density for variable:", variable_labels[i],
                    " — not enough points."))
      # empty objects
      filt_data_cf_df = data.frame(x = numeric(0), y = numeric(0))
      filt_data_cf = data.frame(variable = character(0), type = character(0), value = numeric(0))
    }
    
    # ensure x-values are greater than or equal to 0
    filt_data_cf_df = filt_data_cf_df %>% filter(x >= 0)
    
    # filter out values greater than 100 for percentage variables
    if (variable_labels[i] %in% c(
      paste0("Deforestation ", start_year - 10, " (%)"),
      paste0("Deforestation ", start_year - 5, " (%)"),
      paste0("Deforestation ", start_year, " (%)"),
      paste0("Forest cover ", start_year - 10, " (%)"),
      paste0("Forest cover ", start_year - 5, " (%)"),
      paste0("Forest cover ", start_year, " (%)"))) {
      
      filt_data_cf_df = filt_data_cf_df %>% filter(x <= 100)
    }
    
    # add a trace for the project data
    plot = plot %>%
      add_trace(
        data = filt_data_proj_df,
        x = ~x, 
        y = ~y,
        type = "scatter",
        mode = "lines",
        line = list(color = colours[plot_labels[2]]),  # use appropriate colour
        visible = ifelse(i == 1, TRUE, FALSE),  # show the first plot by default
        name = paste0(plot_labels[2], " - ", variable_labels[i]),
        hovertemplate = paste0(plot_labels[2], " Frequency Density: %{y}<extra></extra>"
        )
      ) %>%
      # add a trace for the counterfactual data
      add_trace(
        data = filt_data_cf_df,
        x = ~x, 
        y = ~y,
        type = "scatter",
        mode = "lines",
        line = list(color = colours[plot_labels[1]]),  # use appropriate colour
        visible = ifelse(i == 1, TRUE, FALSE),  # show the first plot by default
        name = paste0(plot_labels[1], " - ", variable_labels[i]),
        hovertemplate = paste0(plot_labels[1], " Frequency Density: %{y}<extra></extra>"
        )
      )
  }
  
  # create buttons for the dropdown menu to switch between plots
  buttons = lapply(seq_along(variable_labels), function(i) {
    list(
      method = "update",
      args = list(
        list(visible = rep(FALSE, 2 * length(variable_labels))),  # hide all traces initially
        list(title = variable_labels[i])  # set the title to the selected variable
      ),
      label = variable_labels[i]  # label the dropdown with the variable name
    )
  })
  
  # make the appropriate traces visible when a button is clicked
  for (i in seq_along(variable_labels)) {
    buttons[[i]]$args[[1]]$visible[c(i*2 - 1, i*2)] = TRUE
  }
  
  # create the final plot with dropdown
  plot = plot %>%
    layout(
      title = variable_labels[1],  # default title for the first plot
      updatemenus = list(
        list(
          y = 0.8,
          x = 1.1,
          xanchor = "left",
          yanchor = "top",
          buttons = buttons  # add dropdown buttons
        )
      ),
      hovermode = "x unified",  # show hover info for both traces
      xaxis = list(title = "Value"),  # x-axis title
      yaxis = list(title = "Density")  # y-axis title
    )
  
  return(plot)
}
