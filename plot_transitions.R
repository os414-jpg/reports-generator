library(ggspatial)

plot_transitions = function(data,t0,period_length,shapefile){
  data = data
  t0 = 2012
  period_length = 10
  # count number of 1s at project start
  t0_column_name = paste0('luc_', t0)
  
  data_filtered = data %>% filter(.data[[t0_column_name]] == 1)
  # identify where there have been changes
  
  tend = t0 + period_length
  
  luc_tend = data_filtered[[paste0('luc_', tend)]]
  
  response = case_when(
    luc_tend==1 ~ NA,
    luc_tend==2 ~ 'Undisturbed to Degraded',
    luc_tend==3 ~ 'Undisturbed to Deforested',
    luc_tend==4 ~ 'Undisturbed to Reforested',
    luc_tend>4 ~ NA)
  
  data_filtered$response = as.factor(response)
  data_filtered = data_filtered %>% filter(!is.na(response))
  
  # count number of 2s at project start
  
  data_filtered_deg = data %>% filter(.data[[t0_column_name]] == 2)  
  
  # identify where there have been changes
  
  luc_tend = data_filtered_deg[[paste0('luc_', tend)]]
  
  response = case_when(
    luc_tend==1 ~ NA,
    luc_tend==2 ~ NA,
    luc_tend==3 ~ 'Degraded to Deforested',
    luc_tend==4 ~ 'Degraded to Reforested',
    luc_tend>4 ~ NA)
  
  data_filtered_deg$response = as.factor(response)
  data_filtered_deg = data_filtered_deg %>% filter(!is.na(response))
  
  combined_dat = bind_rows(data_filtered, data_filtered_deg) %>%
    sample_n(1500)
  
  # Apply the renaming based on the response values
  combined_dat$`Transition: ` = combined_dat$response
  desired_order <- c(
    'Undisturbed to Degraded',
    'Undisturbed to Deforested',
    'Undisturbed to Reforested',
    'Degraded to Deforested',
    'Degraded to Reforested'
  )
  
  combined_dat$`Transition: ` <- factor(
    combined_dat$`Transition: `,
    levels = desired_order
  )
  transition_colors <- c(
    'yellow',     # Undisturbed to Degraded
    'black',        # Undisturbed to Deforested
    'green',      # Undisturbed to Reforested
    'orange',    # Degraded to Deforested
    'pink'   # Degraded to Reforested
  )

  # convert combined_dat to sf if not already
  `Transition Map` = st_as_sf(combined_dat, coords = c("lng", "lat"), crs = 4326)
  `Project Area` = shapefile %>% st_make_valid()

  # plotting 
  tmap_mode("view")  # set tmap mode to view for interactive plotting
  
  id_col <- if ("Name" %in% names(project_sf)) "Name" else "id"

  # Update the plot to include shapes
  plot <- tm_shape(`Project Area`) +
    tm_polygons(
      col = "lightblue",
      alpha = 0.5,
      id = id_col,
      popup.vars = NULL
    ) +
    tm_shape(`Transition Map`) +
    tm_markers(
      col = "Transition: ",
      size = 0.5,    # Adjust size as needed
      alpha = 0.7,
      palette = transition_colors,
      title.col = "Transition Type: ",
      id = "Transition: "
    ) +
    tm_layout(
      legend.outside = TRUE,
      frame = FALSE
    )
  
  # Display the plot
  plot
  
  return(plot)
}
