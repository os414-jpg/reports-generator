# define the function to create the interactive SMD plot
create_smd_plot <- function(data, start_year) {
  
  names(data) <- gsub("fcc", "cpc", names(data)) # This changes the column names from fcc to cpc to allow varying inputs
  
  # check if the data object exists
  if(missing(data)) {
    stop("The data object is missing.")
  }
  
  # initialise an empty data frame to store standardised mean differences (smd)
  smd_results = data.frame(variable = character(), smd = numeric(), stringsAsFactors = FALSE)
  
  # list of variables to calculate smd for
  variables = c('cpc10_d','cpc5_d','cpc0_d',
                'cpc10_u','cpc5_u','cpc0_u',
                'access','slope','elevation')
  
  # loop through each variable to calculate smd
  for(variable in variables){
    k_var = data[[paste0("k_", variable)]]
    s_var = data[[paste0("s_", variable)]]
    
    # remove NA values
    valid_indices = complete.cases(k_var, s_var)
    k_var = k_var[valid_indices]
    s_var = s_var[valid_indices]
    
    k_mean = mean(k_var, na.rm = TRUE)
    s_mean = mean(s_var, na.rm = TRUE)
    k_sd = sd(k_var, na.rm = TRUE)
    s_sd = sd(s_var, na.rm = TRUE)
    
    pooled_sd = sqrt((k_sd^2 + s_sd^2) / 2)
    smd = (k_mean - s_mean) / pooled_sd
    
    smd_results = rbind(smd_results,
                        data.frame(variable = variable,
                                   smd = smd,
                                   stringsAsFactors = FALSE))
  }
  
  results = smd_results
  
  # changing sign for interpretation
  results$smd = (-1) * results$smd
  
  # changing order of variables
  results$variable = factor(results$variable, levels = variables)
  
  # dynamically generate labels based on start_year
  labels = c(
    paste0("Deforestation ", start_year - 10, " (%)"),
    paste0("Deforestation ", start_year - 5, " (%)"),
    paste0("Deforestation ", start_year, " (%)"),
    paste0("Forest cover ", start_year - 10, " (%)"),
    paste0("Forest cover ", start_year - 5, " (%)"),
    paste0("Forest cover ", start_year, " (%)"),
    "Inaccessibility (mins)",
    paste0("Slope (", intToUtf8(176), ")"),
    "Elevation (m)"
  )
  
  # create the plotly plot
  interactive_plot = plot_ly(
    data = results,
    x = ~smd,
    y = ~variable,
    type = 'scatter',
    mode = 'markers',
    marker = list(color = 'blue', size = 10, opacity = 0.6),
    text = ~paste('SMD:', round(smd, 3)),  # adding custom hover text
    hoverinfo = 'text'  # only show the custom hover text
  ) %>%
    layout(
      xaxis = list(title = 'Standardised mean difference', range = c(-1, 1)),
      yaxis = list(
        title = '',
        categoryorder = "array",
        categoryarray = variables,
        ticktext = labels,
        tickvals = variables
      ),
      shapes = list(
        list(type = 'line', x0 = 0, x1 = 0, y0 = 0, y1 = 1, xref = 'x', yref = 'paper', line = list(color = 'black')),
        list(type = 'line', x0 = 0.25, x1 = 0.25, y0 = 0, y1 = 1, xref = 'x', yref = 'paper', line = list(color = 'grey', dash = 'dash')),
        list(type = 'line', x0 = -0.25, x1 = -0.25, y0 = 0, y1 = 1, xref = 'x', yref = 'paper', line = list(color = 'grey', dash = 'dash'))
      ),
      margin = list(l = 100),
      hovermode = 'closest'
    )
  
  
  # return the interactive plot
  return(interactive_plot)
}

