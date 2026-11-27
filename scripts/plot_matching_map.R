plot_matching_map = function(data, start_year, shapefile, id_col="id", additionality=TRUE){
  
  # Convert to sf if not already
  if (!inherits(data, "sf")) {
    data <- st_as_sf(data, coords = c("lng", "lat"), crs = 4326)
  }
  
  # Check if the data has more than 600 rows
  if(nrow(data) > 600){
    sampled_ids = data %>%
      st_drop_geometry() %>%
      distinct(id) %>%
      sample_n(300)
    
    data_for_plot = data %>%
      inner_join(sampled_ids, by = "id")
  } else {
    data_for_plot = data
  }
    
    # make the match id column more user-friendly by renaming it to 'Match ID'
    data_for_plot$`Match ID` = data_for_plot$id
    
    # group the points by 'Match ID' and create line geometries connecting points with the same id
    line_data = data_for_plot %>%
      group_by(`Match ID`) %>%
      # ensure geometries don't get merged
      summarise(do_union = FALSE) %>%  
      # cast the points into a line format, creating a line string for each 'Match ID'
      st_cast("LINESTRING")
    
    names(data_for_plot) <- gsub("^fcc", "cpc", names(data_for_plot)) # This changes the column names from fcc to cpc to allow varying inputs
    data_for_plot <- data_for_plot[, !duplicated(names(data_for_plot))]
    
    # round the percentage variables to two decimal points
    data_for_plot$cpc0_u = round(data_for_plot$cpc0_u * 100, 2)
    data_for_plot$cpc5_u = round(data_for_plot$cpc5_u * 100, 2)
    data_for_plot$cpc10_u = round(data_for_plot$cpc10_u * 100, 2)
    data_for_plot$cpc0_d = round(data_for_plot$cpc0_d * 100, 2)
    data_for_plot$cpc5_d = round(data_for_plot$cpc5_d * 100, 2)
    data_for_plot$cpc10_d = round(data_for_plot$cpc10_d * 100, 2)
    
    # round accessibility to two decimal points
    data_for_plot$access = round(data_for_plot$access, 2)
    
    # split the data into two subsets, one for 'Project' and one for 'Counter Factual'
    if (additionality == TRUE){
    project_plot_raw = data_for_plot %>% filter(type == 'Project')
    } else {
    project_plot_raw = data_for_plot %>% filter(type == 'Buffer')
    }
    cf_plot_raw = data_for_plot %>% filter(type == 'Counter Factual')
    
    # merge the project data with counterfactual data by 'Match ID'
    project_plot = inner_join(project_plot_raw, as.data.frame(cf_plot_raw),
                              by = "Match ID", suffix = c(".project", ".counterfactual"))
    cf_plot = inner_join(cf_plot_raw, as.data.frame(project_plot_raw),
                         by = "Match ID", suffix = c(".counterfactual", ".project"))
    
    # assign the correct geometry to the project points and remove the counterfactual geometries
    project_plot$geometry = st_sfc(project_plot$geometry.project)
    project_plot$geometry.project = NULL
    project_plot$geometry.counterfactual = NULL
    
    # assign the correct geometry to the counterfactual points and remove the project geometries
    cf_plot$geometry = st_sfc(cf_plot$geometry.counterfactual)
    cf_plot$geometry.counterfactual = NULL
    cf_plot$geometry.project = NULL
    
    # bind the project and counterfactual data together
    matched_data = rbind(project_plot, cf_plot)
    matched_data$geometry = st_sfc(matched_data$geometry)
    
    # convert the dataset into a simple feature collection and order it by 'Match ID'
    matched_data = st_as_sf(matched_data, sf_column_name = "geometry", crs = 4326)
    matched_data = matched_data[order(matched_data$`Match ID`),]
    
    # set the 'type' column back to match the original data for mapping purposes
    # matched_data$type = data_for_plot$type
    
    # Added to prevent a downstream error with addawesome markers
    coords <- sf::st_coordinates(matched_data)
    matched_data$lng <- coords[,1]
    matched_data$lat <- coords[,2]
    
    # rename the data for better clarity when mapping with tmap
    `Point Locations` = matched_data
    `Connecting Lines` = line_data
  
    # convert the shapefile into a simple feature for mapping
    if (additionality == TRUE){
    `Point Area` = shapefile
    } else { 
    `Buffer Area` = shapefile
    }
    # create the tmap object for displaying the project area and connecting lines, using dashed lines for the connections
    if (additionality == TRUE){
    tm = tm_shape(`Point Area`) +
      tm_polygons(col = "lightblue", alpha = 0.4, id = id_col) +
      tm_shape(`Connecting Lines`) + 
      tm_lines(lty = "dashed", col = "Match ID", palette = "viridis", lwd = 3,
               alpha = 0.7, legend.col.show = FALSE, interactive = FALSE)
    } else {
    tm = tm_shape(`Buffer Area`) +
      tm_polygons(col = "lightblue", alpha = 0.4,  id = id_col) + # removed pop up vars
      tm_shape(`Connecting Lines`) + 
      tm_lines(lty = "dashed", col = "Match ID", palette = "viridis", lwd = 3,
               alpha = 0.7, legend.col.show = FALSE, interactive = FALSE)
    }
    
    # convert the tmap object to a leaflet map for better interactivity
    leaflet_map = tmap_leaflet(tm)
    
    # define styles for the popup table, including alternating row colours
    table_style = "width:400px; border-collapse: collapse; border: 1px solid white; background-color: black; color: white;"
    header_style = "border: 1px solid white; padding: 5px; background-color: #333333; color: white;"
    cell_style1 = "border: 1px solid white; padding: 5px; background-color: black; color: white;"
    cell_style2 = "border: 1px solid white; padding: 5px; background-color: #1a1a1a; color: white;"
    
    # create a popup table using the data in matched_data for each project-counterfactual match
    if(additionality == TRUE){
    popup_html <- pmap(
      list(
        elevation_project = matched_data$elevation.project,
        elevation_counterfactual = matched_data$elevation.counterfactual,
        slope_project = matched_data$slope.project,
        slope_counterfactual = matched_data$slope.counterfactual,
        access_project = matched_data$access.project,
        access_counterfactual = matched_data$access.counterfactual,
        cpc0_u_project = matched_data$cpc0_u.project,
        cpc0_u_counterfactual = matched_data$cpc0_u.counterfactual,
        cpc0_d_project = matched_data$cpc0_d.project,
        cpc0_d_counterfactual = matched_data$cpc0_d.counterfactual,
        cpc5_u_project = matched_data$cpc5_u.project,
        cpc5_u_counterfactual = matched_data$cpc5_u.counterfactual,
        cpc5_d_project = matched_data$cpc5_d.project,
        cpc5_d_counterfactual = matched_data$cpc5_d.counterfactual,
        cpc10_u_project = matched_data$cpc10_u.project,
        cpc10_u_counterfactual = matched_data$cpc10_u.counterfactual,
        cpc10_d_project = matched_data$cpc10_d.project,
        cpc10_d_counterfactual = matched_data$cpc10_d.counterfactual
      ),
      function(...) {
        args <- list(...)
        # generate the popup table for each project-counterfactual pair
        popup_content <- paste0(
          "<table style='", table_style, "'>",
          "<tr>",
          "<th style='", header_style, "'>Variable</th>",
          "<th style='", header_style, "'>Project Point</th>",
          "<th style='", header_style, "'>Counter Factual Point</th>",
          "</tr>",
          "<tr>",
          "<td style='", cell_style1, "'>Elevation (m)</td>",
          "<td style='", cell_style1, "'>", args$elevation_project, "</td>",
          "<td style='", cell_style1, "'>", args$elevation_counterfactual, "</td>",
          "</tr>",
          "<tr>",
          "<td style='", cell_style2, "'>Slope (&deg;)</td>",
          "<td style='", cell_style2, "'>", args$slope_project, "</td>",
          "<td style='", cell_style2, "'>", args$slope_counterfactual, "</td>",
          "</tr>",
          "<tr>",
          "<td style='", cell_style1, "'>Accessibility (mins)</td>",
          "<td style='", cell_style1, "'>", args$access_project, "</td>",
          "<td style='", cell_style1, "'>", args$access_counterfactual, "</td>",
          "</tr>",
          "<tr>",
          "<td style='", cell_style2, "'>Area Undisturbed ", start_year, " (%)</td>",
          "<td style='", cell_style2, "'>", args$cpc0_u_project, "</td>",
          "<td style='", cell_style2, "'>", args$cpc0_u_counterfactual, "</td>",
          "</tr>",
          "<tr>",
          "<td style='", cell_style1, "'>Area Deforested ", start_year, " (%)</td>",
          "<td style='", cell_style1, "'>", args$cpc0_d_project, "</td>",
          "<td style='", cell_style1, "'>", args$cpc0_d_counterfactual, "</td>",
          "</tr>",
          "<tr>",
          "<td style='", cell_style2, "'>Area Undisturbed ", start_year - 5, " (%)</td>",
          "<td style='", cell_style2, "'>", args$cpc5_u_project, "</td>",
          "<td style='", cell_style2, "'>", args$cpc5_u_counterfactual, "</td>",
          "</tr>",
          "<tr>",
          "<td style='", cell_style1, "'>Area Deforested ", start_year - 5, " (%)</td>",
          "<td style='", cell_style1, "'>", args$cpc5_d_project, "</td>",
          "<td style='", cell_style1, "'>", args$cpc5_d_counterfactual, "</td>",
          "</tr>",
          "<tr>",
          "<td style='", cell_style2, "'>Area Undisturbed ", start_year - 10, " (%)</td>",
          "<td style='", cell_style2, "'>", args$cpc10_u_project, "</td>",
          "<td style='", cell_style2, "'>", args$cpc10_u_counterfactual, "</td>",
          "</tr>",
          "<tr>",
          "<td style='", cell_style1, "'>Area Deforested ", start_year - 10, " (%)</td>",
          "<td style='", cell_style1, "'>", args$cpc10_d_project, "</td>",
          "<td style='", cell_style1, "'>", args$cpc10_d_counterfactual, "</td>",
          "</tr>",
          "</table>"
        )
        HTML(popup_content)
      }
    )
    } else {
      popup_html <- pmap(
        list(
          elevation_project = matched_data$elevation.project,
          elevation_counterfactual = matched_data$elevation.counterfactual,
          slope_project = matched_data$slope.project,
          slope_counterfactual = matched_data$slope.counterfactual,
          access_project = matched_data$access.project,
          access_counterfactual = matched_data$access.counterfactual,
          cpc0_u_project = matched_data$cpc0_u.project,
          cpc0_u_counterfactual = matched_data$cpc0_u.counterfactual,
          cpc0_d_project = matched_data$cpc0_d.project,
          cpc0_d_counterfactual = matched_data$cpc0_d.counterfactual,
          cpc5_u_project = matched_data$cpc5_u.project,
          cpc5_u_counterfactual = matched_data$cpc5_u.counterfactual,
          cpc5_d_project = matched_data$cpc5_d.project,
          cpc5_d_counterfactual = matched_data$cpc5_d.counterfactual,
          cpc10_u_project = matched_data$cpc10_u.project,
          cpc10_u_counterfactual = matched_data$cpc10_u.counterfactual,
          cpc10_d_project = matched_data$cpc10_d.project,
          cpc10_d_counterfactual = matched_data$cpc10_d.counterfactual
        ),
        function(...) {
          args <- list(...)
          # generate the popup table for each project-counterfactual pair
          popup_content <- paste0(
            "<table style='", table_style, "'>",
            "<tr>",
            "<th style='", header_style, "'>Variable</th>",
            "<th style='", header_style, "'>Buffer Point</th>",
            "<th style='", header_style, "'>Counter Factual Point</th>",
            "</tr>",
            "<tr>",
            "<td style='", cell_style1, "'>Elevation (m)</td>",
            "<td style='", cell_style1, "'>", args$elevation_project, "</td>",
            "<td style='", cell_style1, "'>", args$elevation_counterfactual, "</td>",
            "</tr>",
            "<tr>",
            "<td style='", cell_style2, "'>Slope (&deg;)</td>",
            "<td style='", cell_style2, "'>", args$slope_project, "</td>",
            "<td style='", cell_style2, "'>", args$slope_counterfactual, "</td>",
            "</tr>",
            "<tr>",
            "<td style='", cell_style1, "'>Accessibility (mins)</td>",
            "<td style='", cell_style1, "'>", args$access_project, "</td>",
            "<td style='", cell_style1, "'>", args$access_counterfactual, "</td>",
            "</tr>",
            "<tr>",
            "<td style='", cell_style2, "'>Area Undisturbed ", start_year, " (%)</td>",
            "<td style='", cell_style2, "'>", args$cpc0_u_project, "</td>",
            "<td style='", cell_style2, "'>", args$cpc0_u_counterfactual, "</td>",
            "</tr>",
            "<tr>",
            "<td style='", cell_style1, "'>Area Deforested ", start_year, " (%)</td>",
            "<td style='", cell_style1, "'>", args$cpc0_d_project, "</td>",
            "<td style='", cell_style1, "'>", args$cpc0_d_counterfactual, "</td>",
            "</tr>",
            "<tr>",
            "<td style='", cell_style2, "'>Area Undisturbed ", start_year - 5, " (%)</td>",
            "<td style='", cell_style2, "'>", args$cpc5_u_project, "</td>",
            "<td style='", cell_style2, "'>", args$cpc5_u_counterfactual, "</td>",
            "</tr>",
            "<tr>",
            "<td style='", cell_style1, "'>Area Deforested ", start_year - 5, " (%)</td>",
            "<td style='", cell_style1, "'>", args$cpc5_d_project, "</td>",
            "<td style='", cell_style1, "'>", args$cpc5_d_counterfactual, "</td>",
            "</tr>",
            "<tr>",
            "<td style='", cell_style2, "'>Area Undisturbed ", start_year - 10, " (%)</td>",
            "<td style='", cell_style2, "'>", args$cpc10_u_project, "</td>",
            "<td style='", cell_style2, "'>", args$cpc10_u_counterfactual, "</td>",
            "</tr>",
            "<tr>",
            "<td style='", cell_style1, "'>Area Deforested ", start_year - 10, " (%)</td>",
            "<td style='", cell_style1, "'>", args$cpc10_d_project, "</td>",
            "<td style='", cell_style1, "'>", args$cpc10_d_counterfactual, "</td>",
            "</tr>",
            "</table>"
          )
          HTML(popup_content)
        }
      )
    }  
      
    # get coordinates of the matched data points
    coords = st_coordinates(matched_data)
    
    if (additionality == TRUE){
      
    # modify the leaflet map by adding markers with popups
      leaflet_map = leaflet_map %>%
        clearMarkers() %>%
        addAwesomeMarkers(
          data = matched_data,
          icon = ~awesomeIcons(
            icon = "circle-o",
            markerColor = ifelse(type == "Project", "green", "purple"),
            iconColor = "white",
            library = "fa"
          ),
          popup = popup_html
        )
    } else {
      # modify the leaflet map by adding markers with popups
      leaflet_map = leaflet_map %>%
        clearMarkers() %>%  # clear any existing markers
        addAwesomeMarkers(
          data = matched_data,
          lng = ~coords[,1],  # set the longitude
          lat = ~coords[,2],  # set the latitude
          icon = ~awesomeIcons(
            icon = "circle-o",
            markerColor = ifelse(type == "Buffer", 'pink', 'blue'),  # use green for buffer and purple for counterfactual
            iconColor = 'white',  # icon colour is white
            library = 'fa'
          ),
          popup = popup_html,  # display the popup created earlier
          popupOptions = popupOptions(
            maxWidth = 400,
            minWidth = 250,
            closeButton = TRUE,
            keepInView = TRUE
          )
        )
    }
return(leaflet_map)
}
