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
  
  # Fix type column lost during join - use geometry position to determine type
  # project_plot rows have geometry from project points, cf_plot rows from cf points
  matched_data$type <- matched_data$type.project
  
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
  
  # Move polygon layer to bottom
  leaflet_map$dependencies <- leaflet_map$dependencies
  leaflet_map <- htmlwidgets::onRender(leaflet_map, "
    function(el, x) {
      var map = this;
      setTimeout(function() {
        map.eachLayer(function(l) {
          if (l.feature || (l.options && l.options.fillOpacity !== undefined && 
              l.options.clickable !== false)) {
            l.bringToBack();
          }
        });
      }, 200);
    }
  ")
  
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

  # Extract coords for raw data
  proj_coords <- sf::st_coordinates(project_plot_raw)
  project_plot_raw$lng <- proj_coords[,1]
  project_plot_raw$lat <- proj_coords[,2]
  
  cf_coords <- sf::st_coordinates(cf_plot_raw)
  cf_plot_raw$lng <- cf_coords[,1]
  cf_plot_raw$lat <- cf_coords[,2]
  
  # Add project/buffer matched points with popups
  leaflet_map <- leaflet_map %>%
    addCircleMarkers(
      data         = project_plot_raw,
      lng          = ~lng,
      lat          = ~lat,
      radius       = 5,
      color        = if (additionality) "#1a9641" else "#d7191c",
      fillColor    = if (additionality) "#1a9641" else "#d7191c",
      fillOpacity  = 0.9,
      weight       = 1.5,
      opacity      = 1,
      popup        = popup_html,
      popupOptions = popupOptions(maxWidth = 440, minWidth = 420,
                                  closeButton = TRUE, keepInView = TRUE),
      layerId      = ~paste0("marker_", `Match ID`, "_", if (additionality) "Project" else "Buffer")
    ) %>%
    addCircleMarkers(
      data         = cf_plot_raw,
      lng          = ~lng,
      lat          = ~lat,
      radius       = 5,
      color        = "#7b2d8b",
      fillColor    = "#7b2d8b",
      fillOpacity  = 0.9,
      weight       = 1.5,
      opacity      = 1,
      popup        = popup_html,
      popupOptions = popupOptions(maxWidth = 440, minWidth = 420,
                                  closeButton = TRUE, keepInView = TRUE),
      layerId      = ~paste0("marker_", `Match ID`, "_Counter Factual")
    )
  
  # CHANGE 4: highlight both markers and connecting line on hover/click
  
  pair_df <- rbind(
    data.frame(Match_ID = project_plot_raw$`Match ID`, 
               lng = project_plot_raw$lng, 
               lat = project_plot_raw$lat),
    data.frame(Match_ID = cf_plot_raw$`Match ID`,
               lng = cf_plot_raw$lng,
               lat = cf_plot_raw$lat)
  )
  
  leaflet_map <- leaflet_map %>%
    htmlwidgets::onRender(
      sprintf("
      function(el, x) {
        var map = this;
        var currentLine = null;
        var currentMarkers = [];
        var lockedMid = null;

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

        function clearHighlight(force) {
          if (lockedMid && !force) return;
          if (currentLine) { map.removeLayer(currentLine); currentLine = null; }
          resetMarkers();
        }

        function highlight(mid, lock) {
          if (lock) {
            lockedMid = mid;
          } else if (lockedMid) {
            return;
          }

          clearHighlight(true);

          var pts = pairs.filter(function(p) { return String(p.Match_ID) === String(mid); });
          if (pts.length !== 2) return;

          var latlngs = pts.map(function(p) { return [p.lat, p.lng]; });

          currentLine = L.polyline(latlngs, {
            color: 'yellow', weight: 4, opacity: 1
          }).addTo(map);

          // Highlight both markers for this pair using layerId prefix
          var prefix = 'marker_' + mid + '_';
          map.eachLayer(function(l) {
            if (l.options && l.options.layerId &&
                l.options.layerId.indexOf(prefix) === 0 && l.setStyle) {
              if (!l.options.originalColor) {
                l.options.originalColor = l.options.color;
                l.options.originalFill  = l.options.fillColor;
              }
              l.setStyle({ radius: 8, weight: 3, color: 'yellow', fillColor: 'yellow' });
              currentMarkers.push(l);
            }
          });
        }

        setTimeout(function() {
          map.eachLayer(function(layer) {
            if (layer.options && layer.options.layerId &&
                layer.options.layerId.startsWith('marker_')) {

              var lid = layer.options.layerId;
              var suffixes = ['_Counter Factual', '_Project', '_Buffer'];
              var mid = null;
              for (var i = 0; i < suffixes.length; i++) {
                if (lid.endsWith(suffixes[i])) {
                  mid = lid.slice('marker_'.length, lid.length - suffixes[i].length);
                  break;
                }
              }
              if (!mid) return;

              var capturedMid = mid;

              layer.on('click', function(e) {
                L.DomEvent.stopPropagation(e);
                highlight(capturedMid, true);
              });
              layer.on('mouseover', function() { highlight(capturedMid, false); });
              layer.on('mouseout',  function() { if (!lockedMid) clearHighlight(false); });
            }
          });
        }, 500);

        map.on('click', function() { lockedMid = null; clearHighlight(true); });
      }
    ", jsonlite::toJSON(pair_df, dataframe = "rows"))
    )
  
  return(leaflet_map)
}