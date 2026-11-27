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
  
  # Assign geometries
  project_plot$geometry = st_sfc(project_plot$geometry.project)
  project_plot$geometry.project = NULL
  project_plot$geometry.counterfactual = NULL
  
  cf_plot$geometry = st_sfc(cf_plot$geometry.counterfactual)
  cf_plot$geometry.counterfactual = NULL
  cf_plot$geometry.project = NULL
  
  # =========================================================================
  # ADD THESE TWO LINES HERE to restore sf status and coordinate reference system
  # =========================================================================
  project_plot = st_as_sf(project_plot, sf_column_name = "geometry", crs = 4326)
  cf_plot      = st_as_sf(cf_plot, sf_column_name = "geometry", crs = 4326)
  # =========================================================================
  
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
  
  # CHANGE 1: single colour lines - polygon first so it renders beneath everything
  tm = tm_shape(`Point Area`) +
    tm_polygons(col = "lightblue", alpha = 0.4) +
    tm_shape(`Connecting Lines`) + 
    tm_lines(lty = "dashed", col = "#888888", lwd = 2,
             alpha = 0.7, interactive = FALSE)
  
  leaflet_map = tmap_leaflet(tm)
  
  # Push polygon pane below tile/overlay panes after render
  leaflet_map <- leaflet_map %>%
    htmlwidgets::onRender("
    function(el, x) {
      var map = this;
      setTimeout(function() {
        map.eachLayer(function(layer) {
          // Target polygon layers (GeoJSON features, not markers)
          if (layer.feature && layer.feature.geometry &&
              (layer.feature.geometry.type === 'Polygon' ||
               layer.feature.geometry.type === 'MultiPolygon')) {
            var pane = layer.getPane();
            if (pane) pane.style.zIndex = 200;  // well below overlayPane default of 400
            if (layer._path) {
              layer._path.style.pointerEvents = 'none';
            }
          }
        });
      }, 300);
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
  
  # Helper function to generate table rows cleanly
  make_popup_row <- function(label, val_proj, val_cf, style) {
    paste0("<tr><td style='", style, "'>", label, "</td>",
           "<td style='", style, "'>", val_proj, "</td>",
           "<td style='", style, "'>", val_cf, "</td></tr>")
  }
  
  # Extract coords directly for the joined datasets used in the map
  proj_coords <- sf::st_coordinates(project_plot)
  project_plot$lng <- proj_coords[,1]
  project_plot$lat <- proj_coords[,2]
  
  cf_coords <- sf::st_coordinates(cf_plot)
  cf_plot$lng <- cf_coords[,1]
  cf_plot$lat <- cf_coords[,2]
  
  # Update pair_df to read from these updated data frames as well
  pair_df <- rbind(
    data.frame(Match_ID = project_plot$`Match ID`, 
               lng = project_plot$lng, 
               lat = project_plot$lat),
    data.frame(Match_ID = cf_plot$`Match ID`,
               lng = cf_plot$lng,
               lat = cf_plot$lat)
  )
  
  
    leaflet_map <- leaflet_map %>%
    addCircleMarkers(
      data         = project_plot, # Use joined data so suffixes exist natively
      lng          = ~lng,
      lat          = ~lat,
      radius       = 5,
      color        = if (additionality) "#1a9641" else "#d7191c",
      fillColor    = if (additionality) "#1a9641" else "#d7191c",
      fillOpacity  = 0.9,
      weight       = 1.5,
      opacity      = 1,
      popup        = ~paste0(
        "<div style='overflow-x:auto; max-width:420px;'>",
        "<table style='", table_style, "'>",
        "<tr><th style='", header_style, "'>Variable</th>",
        "<th style='", header_style, "'>", treatment_label, "</th>",
        "<th style='", header_style, "'>Counter Factual Point</th></tr>",
        make_popup_row("Elevation (m)", elevation.project, elevation.counterfactual, cell_style1),
        make_popup_row("Slope (&deg;)", slope.project, slope.counterfactual, cell_style2),
        make_popup_row("Accessibility (mins)", access.project, access.counterfactual, cell_style1),
        make_popup_row(paste("Area Undisturbed", start_year, "(%)"), cpc0_u.project, cpc0_u.counterfactual, cell_style2),
        make_popup_row(paste("Area Deforested", start_year, "(%)"), cpc0_d.project, cpc0_d.counterfactual, cell_style1),
        make_popup_row(paste("Area Undisturbed", start_year - 5, "(%)"), cpc5_u.project, cpc5_u.counterfactual, cell_style2),
        make_popup_row(paste("Area Deforested", start_year - 5, "(%)"), cpc5_d.project, cpc5_d.counterfactual, cell_style1),
        make_popup_row(paste("Area Undisturbed", start_year - 10, "(%)"), cpc10_u.project, cpc10_u.counterfactual, cell_style2),
        make_popup_row(paste("Area Deforested", start_year - 10, "(%)"), cpc10_d.project, cpc10_d.counterfactual, cell_style1),
        "</table></div>"
      ),
      popupOptions = popupOptions(maxWidth = 440, minWidth = 420, closeButton = TRUE, keepInView = TRUE),
      layerId      = ~paste0("marker_", `Match ID`, "_", if (additionality) "Project" else "Buffer")
    ) %>%
    addCircleMarkers(
      data         = cf_plot, # Use joined data so suffixes exist natively
      lng          = ~lng,
      lat          = ~lat,
      radius       = 5,
      color        = "#7b2d8b",
      fillColor    = "#7b2d8b",
      fillOpacity  = 0.9,
      weight       = 1.5,
      opacity      = 1,
      popup        = ~paste0(
        "<div style='overflow-x:auto; max-width:420px;'>",
        "<table style='", table_style, "'>",
        "<tr><th style='", header_style, "'>Variable</th>",
        "<th style='", header_style, "'>", treatment_label, "</th>",
        "<th style='", header_style, "'>Counter Factual Point</th></tr>",
        make_popup_row("Elevation (m)", elevation.project, elevation.counterfactual, cell_style1),
        make_popup_row("Slope (&deg;)", slope.project, slope.counterfactual, cell_style2),
        make_popup_row("Accessibility (mins)", access.project, access.counterfactual, cell_style1),
        make_popup_row(paste("Area Undisturbed", start_year, "(%)"), cpc0_u.project, cpc0_u.counterfactual, cell_style2),
        make_popup_row(paste("Area Deforested", start_year, "(%)"), cpc0_d.project, cpc0_d.counterfactual, cell_style1),
        make_popup_row(paste("Area Undisturbed", start_year - 5, "(%)"), cpc5_u.project, cpc5_u.counterfactual, cell_style2),
        make_popup_row(paste("Area Deforested", start_year - 5, "(%)"), cpc5_d.project, cpc5_d.counterfactual, cell_style1),
        make_popup_row(paste("Area Undisturbed", start_year - 10, "(%)"), cpc10_u.project, cpc10_u.counterfactual, cell_style2),
        make_popup_row(paste("Area Deforested", start_year - 10, "(%)"), cpc10_d.project, cpc10_d.counterfactual, cell_style1),
        "</table></div>"
      ),
      popupOptions = popupOptions(maxWidth = 440, minWidth = 420, closeButton = TRUE, keepInView = TRUE),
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

        // Push polygon/shapefile layers to the bottom
        map.eachLayer(function(layer) {
          if (layer.feature && layer.feature.geometry &&
              (layer.feature.geometry.type === 'Polygon' ||
               layer.feature.geometry.type === 'MultiPolygon')) {
            var pane = layer.getPane();
            if (pane) pane.style.zIndex = 200;
            if (layer._path) layer._path.style.pointerEvents = 'none';
          }
        });

        // Raise marker panes and bind events
        map.eachLayer(function(layer) {
          if (layer.options && layer.options.layerId &&
              layer.options.layerId.startsWith('marker_')) {

            // Raise pane and re-append SVG path to top of its parent
            var pane = layer.getPane();
            if (pane) pane.style.zIndex = 650;
            if (layer._path && layer._path.parentNode) {
              layer._path.parentNode.appendChild(layer._path);
            }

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