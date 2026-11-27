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
  
  data_for_plot$`Match ID` = data_for_plot$id
  
  line_data = data_for_plot %>%
    group_by(`Match ID`) %>%
    summarise(do_union = FALSE) %>%  
    st_cast("LINESTRING")
  
  names(data_for_plot) <- gsub("^fcc", "cpc", names(data_for_plot))
  data_for_plot <- data_for_plot[, !duplicated(names(data_for_plot))]
  
  data_for_plot$cpc0_u  = round(data_for_plot$cpc0_u  * 100, 2)
  data_for_plot$cpc5_u  = round(data_for_plot$cpc5_u  * 100, 2)
  data_for_plot$cpc10_u = round(data_for_plot$cpc10_u * 100, 2)
  data_for_plot$cpc0_d  = round(data_for_plot$cpc0_d  * 100, 2)
  data_for_plot$cpc5_d  = round(data_for_plot$cpc5_d  * 100, 2)
  data_for_plot$cpc10_d = round(data_for_plot$cpc10_d * 100, 2)
  data_for_plot$access  = round(data_for_plot$access, 2)
  
  if (additionality == TRUE){
    project_plot_raw = data_for_plot %>% filter(type == 'Project')
  } else {
    project_plot_raw = data_for_plot %>% filter(type == 'Buffer')
  }
  cf_plot_raw = data_for_plot %>% filter(type == 'Counter Factual')
  
  project_plot = inner_join(project_plot_raw, as.data.frame(cf_plot_raw),
                            by = "Match ID", suffix = c(".project", ".counterfactual"))
  cf_plot = inner_join(cf_plot_raw, as.data.frame(project_plot_raw),
                       by = "Match ID", suffix = c(".counterfactual", ".project"))
  
  project_plot$geometry = st_sfc(project_plot$geometry.project)
  project_plot$geometry.project = NULL
  project_plot$geometry.counterfactual = NULL
  
  cf_plot$geometry = st_sfc(cf_plot$geometry.counterfactual)
  cf_plot$geometry.counterfactual = NULL
  cf_plot$geometry.project = NULL
  
  matched_data = rbind(project_plot, cf_plot)
  matched_data$geometry = st_sfc(matched_data$geometry)
  matched_data = st_as_sf(matched_data, sf_column_name = "geometry", crs = 4326)
  matched_data = matched_data[order(matched_data$`Match ID`),]
  
  coords <- sf::st_coordinates(matched_data)
  matched_data$lng <- coords[,1]
  matched_data$lat <- coords[,2]
  
  `Point Locations` = matched_data
  `Connecting Lines` = line_data
  
  if (additionality == TRUE){
    `Point Area` = shapefile
  } else { 
    `Buffer Area` = shapefile
  }
  
  # CHANGE 1: single colour lines
  if (additionality == TRUE){
    tm = tm_shape(`Point Area`) +
      tm_polygons(col = "lightblue", alpha = 0.4, id = id_col) +
      tm_shape(`Connecting Lines`) + 
      tm_lines(lty = "dashed", col = "#888888", lwd = 2,
               alpha = 0.7, interactive = FALSE)
  } else {
    tm = tm_shape(`Buffer Area`) +
      tm_polygons(col = "lightblue", alpha = 0.4, id = id_col) +
      tm_shape(`Connecting Lines`) + 
      tm_lines(lty = "dashed", col = "#888888", lwd = 2,
               alpha = 0.7, interactive = FALSE)
  }
  
  leaflet_map = tmap_leaflet(tm)
  
  table_style  = "width:400px; border-collapse: collapse; border: 1px solid white; background-color: black; color: white;"
  header_style = "border: 1px solid white; padding: 5px; background-color: #333333; color: white;"
  cell_style1  = "border: 1px solid white; padding: 5px; background-color: black; color: white;"
  cell_style2  = "border: 1px solid white; padding: 5px; background-color: #1a1a1a; color: white;"
  
  if (additionality == TRUE){
    treatment_label <- "Project Point"
  } else {
    treatment_label <- "Buffer Point"
  }
  
  popup_html <- pmap(
    list(
      elevation_project  = matched_data$elevation.project,
      elevation_cf       = matched_data$elevation.counterfactual,
      slope_project      = matched_data$slope.project,
      slope_cf           = matched_data$slope.counterfactual,
      access_project     = matched_data$access.project,
      access_cf          = matched_data$access.counterfactual,
      cpc0_u_project     = matched_data$cpc0_u.project,
      cpc0_u_cf          = matched_data$cpc0_u.counterfactual,
      cpc0_d_project     = matched_data$cpc0_d.project,
      cpc0_d_cf          = matched_data$cpc0_d.counterfactual,
      cpc5_u_project     = matched_data$cpc5_u.project,
      cpc5_u_cf          = matched_data$cpc5_u.counterfactual,
      cpc5_d_project     = matched_data$cpc5_d.project,
      cpc5_d_cf          = matched_data$cpc5_d.counterfactual,
      cpc10_u_project    = matched_data$cpc10_u.project,
      cpc10_u_cf         = matched_data$cpc10_u.counterfactual,
      cpc10_d_project    = matched_data$cpc10_d.project,
      cpc10_d_cf         = matched_data$cpc10_d.counterfactual
    ),
    function(...) {
      args <- list(...)
      popup_content <- paste0(
        "<div style='overflow-x:auto; max-width:420px;'>",
        "<table style='", table_style, "'>",
        "<tr>",
        "<th style='", header_style, "'>Variable</th>",
        "<th style='", header_style, "'>", treatment_label, "</th>",
        "<th style='", header_style, "'>Counter Factual Point</th>",
        "</tr>",
        "<tr><td style='", cell_style1, "'>Elevation (m)</td>",
        "<td style='", cell_style1, "'>", args$elevation_project, "</td>",
        "<td style='", cell_style1, "'>", args$elevation_cf, "</td></tr>",
        "<tr><td style='", cell_style2, "'>Slope (&deg;)</td>",
        "<td style='", cell_style2, "'>", args$slope_project, "</td>",
        "<td style='", cell_style2, "'>", args$slope_cf, "</td></tr>",
        "<tr><td style='", cell_style1, "'>Accessibility (mins)</td>",
        "<td style='", cell_style1, "'>", args$access_project, "</td>",
        "<td style='", cell_style1, "'>", args$access_cf, "</td></tr>",
        "<tr><td style='", cell_style2, "'>Area Undisturbed ", start_year, " (%)</td>",
        "<td style='", cell_style2, "'>", args$cpc0_u_project, "</td>",
        "<td style='", cell_style2, "'>", args$cpc0_u_cf, "</td></tr>",
        "<tr><td style='", cell_style1, "'>Area Deforested ", start_year, " (%)</td>",
        "<td style='", cell_style1, "'>", args$cpc0_d_project, "</td>",
        "<td style='", cell_style1, "'>", args$cpc0_d_cf, "</td></tr>",
        "<tr><td style='", cell_style2, "'>Area Undisturbed ", start_year - 5, " (%)</td>",
        "<td style='", cell_style2, "'>", args$cpc5_u_project, "</td>",
        "<td style='", cell_style2, "'>", args$cpc5_u_cf, "</td></tr>",
        "<tr><td style='", cell_style1, "'>Area Deforested ", start_year - 5, " (%)</td>",
        "<td style='", cell_style1, "'>", args$cpc5_d_project, "</td>",
        "<td style='", cell_style1, "'>", args$cpc5_d_cf, "</td></tr>",
        "<tr><td style='", cell_style2, "'>Area Undisturbed ", start_year - 10, " (%)</td>",
        "<td style='", cell_style2, "'>", args$cpc10_u_project, "</td>",
        "<td style='", cell_style2, "'>", args$cpc10_u_cf, "</td></tr>",
        "<tr><td style='", cell_style1, "'>Area Deforested ", start_year - 10, " (%)</td>",
        "<td style='", cell_style1, "'>", args$cpc10_d_project, "</td>",
        "<td style='", cell_style1, "'>", args$cpc10_d_cf, "</td></tr>",
        "</table></div>"
      )
      HTML(popup_content)
    }
  )
  
  # Add one hidden highlight polyline per match pair, shown on click
  for (mid in unique(matched_data$`Match ID`)) {
    pair <- matched_data[matched_data$`Match ID` == mid, ]
    leaflet_map <- leaflet_map %>%
      addPolylines(
        lng     = pair$lng,
        lat     = pair$lat,
        color   = "yellow",
        weight  = 4,
        opacity = 0,
        layerId = paste0("hl_", mid)
      )
  }
  
  # CHANGE 2: smaller circle markers
  leaflet_map = tmap_leaflet(tm)
  
  # Add ALL project/buffer points as green/pink markers
  if (additionality == TRUE){
    all_project = data_for_plot %>% filter(type == 'Project')
  } else {
    all_project = data_for_plot %>% filter(type == 'Buffer')
  }
  
  # Add ALL points as a base layer (no popups)
  all_coords <- sf::st_coordinates(data_for_plot)
  data_for_plot$lng <- all_coords[,1]
  data_for_plot$lat <- all_coords[,2]
  
  leaflet_map <- leaflet_map %>%
    addCircleMarkers(
      data        = data_for_plot,
      lng         = ~lng,
      lat         = ~lat,
      radius      = 5,
      color       = ~case_when(
        type == "Project"          ~ "#1a9641",
        type == "Buffer"           ~ "#d7191c",
        type == "Counter Factual"  ~ "#7b2d8b",
        TRUE                       ~ "#2c7bb6"
      ),
      fillColor   = ~case_when(
        type == "Project"          ~ "#1a9641",
        type == "Buffer"           ~ "#d7191c",
        type == "Counter Factual"  ~ "#7b2d8b",
        TRUE                       ~ "#2c7bb6"
      ),
      fillOpacity = 0.9,
      weight      = 1.5,
      opacity     = 1
    )
  
  # Add sampled matched pairs on top WITH popups
  if (additionality == TRUE){
    leaflet_map <- leaflet_map %>%
      addCircleMarkers(
        data         = matched_data,
        lng          = ~lng,
        lat          = ~lat,
        radius       = 5,
        color        = ~ifelse(type == "Project", "#1a9641", "#7b2d8b"),
        fillColor    = ~ifelse(type == "Project", "#1a9641", "#7b2d8b"),
        fillOpacity  = 0.9,
        weight       = 1.5,
        opacity      = 1,
        popup        = popup_html,
        popupOptions = popupOptions(maxWidth = 440, minWidth = 420,
                                    closeButton = TRUE, keepInView = TRUE),
        layerId      = ~paste0("marker_", `Match ID`, "_", type)
      )
  } else {
    leaflet_map <- leaflet_map %>%
      addCircleMarkers(
        data         = matched_data,
        lng          = ~lng,
        lat          = ~lat,
        radius       = 5,
        color        = ~ifelse(type == "Buffer", "#d7191c", "#2c7bb6"),
        fillColor    = ~ifelse(type == "Buffer", "#d7191c", "#2c7bb6"),
        fillOpacity  = 0.9,
        weight       = 1.5,
        opacity      = 1,
        popup        = popup_html,
        popupOptions = popupOptions(maxWidth = 440, minWidth = 420,
                                    closeButton = TRUE, keepInView = TRUE),
        layerId      = ~paste0("marker_", `Match ID`, "_", type)
      )
  }
  
  # CHANGE 4: highlight matching line on popup open, hide on popup close
  
  pair_df <- matched_data %>%
    st_drop_geometry() %>%
    dplyr::select(`Match ID`, lng, lat) %>%
    dplyr::rename(Match_ID = `Match ID`)
  
  leaflet_map <- leaflet_map %>%
    htmlwidgets::onRender(
      sprintf("
      function(el, x) {
        var map = this;
        var currentLine = null;
        var currentMarkers = [];
        var lockedMid = null;   // <- NEW (tracks clicked selection)

        var pairs = %s;

        function resetMarkers() {
          currentMarkers.forEach(function(m) {
            m.setStyle({
              radius: 5,
              weight: 1.5,
              color: m.options.originalColor,
              fillColor: m.options.originalFill
            });
          });
          currentMarkers = [];
        }

        function clearHighlight(force=false) {
          if (lockedMid && !force) return;

          if (currentLine) {
            map.removeLayer(currentLine);
            currentLine = null;
          }

          resetMarkers();
        }

        function highlight(mid, lock=false) {

          if (lock) {
            lockedMid = mid;
          } else if (lockedMid) {
            return; // ignore hover if something is locked
          }

          clearHighlight(true);

          var pts = pairs.filter(p => p.Match_ID == mid);
          if (pts.length !== 2) return;

          var latlngs = pts.map(p => [p.lat, p.lng]);

          // draw line
          currentLine = L.polyline(latlngs, {
            color: 'yellow',
            weight: 4,
            opacity: 1
          }).addTo(map);

          // highlight markers
          map.eachLayer(function(l) {
  if (l.options && l.options.match_id == mid) {

    if (l.setStyle) {

      if (!l.options.originalColor) {
        l.options.originalColor = l.options.color;
        l.options.originalFill  = l.options.fillColor;
      }

      l.setStyle({
        radius: 8,
        weight: 3,
        color: 'yellow',
        fillColor: 'yellow'
      });

      currentMarkers.push(l);
    }
  }
});
        }

        setTimeout(function() {

          map.eachLayer(function(layer) {
            if (layer.options && layer.options.layerId &&
                layer.options.layerId.startsWith('marker_')) {

              var lid = layer.options.layerId;
              var parts = lid.split('_');
              parts.shift();
              parts.pop();
              var mid = parts.join('_');

              // CLICK = lock highlight
              layer.on('click', function(e) {
                L.DomEvent.stopPropagation(e); // prevent map click clearing
                highlight(mid, true);
              });

              // HOVER = temporary highlight
              layer.on('mouseover', function() {
                highlight(mid, false);
              });

              layer.on('mouseout', function() {
                if (!lockedMid) {
                  clearHighlight();
                }
              });
            }
          });

        }, 500);

        // click map background → clear everything
        map.on('click', function() {
          lockedMid = null;
          clearHighlight(true);
        });
      }
    ", jsonlite::toJSON(pair_df, dataframe = "rows"))
    )
  
  return(leaflet_map)
}
