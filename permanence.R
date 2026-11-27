
forecaster <- function(net_additionality, delta, project_end) {
  # Check if project_end is valid
  if (is.na(project_end) || length(project_end) == 0) {
    stop("Error: project_end is missing or invalid.")
  }
  
  if (project_end <= 2021) {
  }
  
  # initalise scc
  year = c(2000:2500)  # The years are in a continuous range from 2000 to 2500
  scc = c(
    178.8987716, 181.5932874, 184.3283872, 187.1046822, 189.9227929, 192.783349, 195.6869899, 198.6343645, 
    201.6261315, 204.6629596, 207, 210, 213, 217, 220, 223, 227, 230, 234, 237, 241, 245, 248, 252, 256, 260, 
    264, 268, 272, 276, 280, 285, 289, 293, 298, 302, 307, 312, 316, 321, 326, 331, 336, 341, 346, 351, 356, 
    362, 367, 373, 378, 384, 390, 396, 402, 408, 414, 420, 426, 433, 439, 446, 452, 459, 466, 473, 480, 487, 
    495, 502, 510, 517, 525, 533, 541, 549, 557, 565, 574, 583, 591, 600, 609, 618, 628, 637, 647, 656, 666, 
    676, 686, 697, 707, 718, 728, 739, 750, 762, 773, 785, 796, 809.7352218, 821.9311937, 834.3108574, 
    846.8769797, 859.6323688, 872.5798755, 885.7223935, 899.0628598, 912.6042559, 926.3496082, 940.3019885, 
    954.4645152, 968.8403532, 983.4327155, 998.2448633, 1013.280107, 1028.541807, 1044.033373, 1059.758268, 
    1075.720007, 1091.922157, 1108.368338, 1125.062226, 1142.007552, 1159.208103, 1176.667723, 1194.390314, 
    1212.379838, 1230.640314, 1249.175823, 1267.990508, 1287.088574, 1306.474289, 1326.151985, 1346.12606, 
    1366.400979, 1386.981272, 1407.871538, 1429.076447, 1450.600738, 1472.44922, 1494.626778, 1517.138366, 
    1539.989017, 1563.183838, 1586.728011, 1610.626798, 1634.885542, 1659.509663, 1684.504665, 1709.876133, 
    1735.629739, 1761.771236, 1788.306469, 1815.241367, 1842.58195, 1870.334327, 1898.504702, 1927.099371, 
    1956.124723, 1985.587245, 2015.493523, 2045.850239, 2076.664178, 2107.942228, 2139.691377, 2171.918721, 
    2204.631463, 2237.836915, 2271.542496, 2305.755739, 2340.484292, 2375.735915, 2411.518487, 2447.840004, 
    2484.708584, 2522.132467, 2560.120016, 2598.679722, 2637.820201, 2677.550202, 2717.878604, 2758.814419, 
    2800.366796, 2842.545021, 2885.358522, 2928.816865, 2972.929764, 3017.707078, 3063.158813, 3109.295128, 
    3156.126332, 3203.662894, 3251.915436, 3300.894742, 3350.611759, 3401.077597, 3452.303536, 3504.301023, 
    3557.08168, 3610.657302, 3665.039863, 3720.241517, 3776.2746, 3833.151636, 3890.885335, 3949.4886, 
    4008.97453, 4069.356417, 4130.647756, 4192.862247, 4256.013792, 4320.116505, 4385.184712, 4451.232957, 
    4518.275998, 4586.328821, 4655.406633, 4725.524873, 4796.699211, 4868.945554, 4942.280049, 5016.719084, 
    5092.279296, 5168.977572, 5246.831052, 5325.857137, 5406.073487, 5487.49803, 5570.148964, 5654.044759, 
    5739.204166, 5825.646216, 5913.390229, 6002.455814, 6092.862876, 6184.63162, 6277.782556, 6372.336501, 
    6468.314588, 6565.738265, 6664.629307, 6765.009813, 6866.902219, 6970.329295, 7075.314157, 7181.880267, 
    7290.051442, 7399.851856, 7511.306049, 7624.438929, 7739.27578, 7855.842267, 7974.16444, 8094.268745, 
    8216.182022, 8339.931517, 8465.544888, 8593.050207, 8722.47597, 8853.851103, 8987.204965, 9122.567361, 
    9259.968541, 9399.439214, 9541.01055, 9684.714187, 9830.582242, 9978.647316, 10128.9425, 10281.50138, 
    10436.35805, 10593.54712, 10753.10373, 10915.06353, 11079.46271, 11246.33802, 11415.72675, 11587.66676, 
    11762.19648, 11939.3549, 12119.18163, 12301.71686, 12487.00137, 12675.07657, 12865.9845, 13059.76783, 
    13256.46986, 13456.13455, 13658.80653, 13864.53109, 14073.35421, 14285.32255, 14500.48349, 14718.88512, 
    14940.57624, 15165.6064, 15394.02589, 15625.88577, 15861.23784, 16100.13472, 16342.62978, 16588.77722, 
    16838.63205, 17092.25012, 17349.68811, 17611.00354, 17876.25482, 18145.50123, 18418.80294, 18696.22104, 
    18977.81752, 19263.65531, 19553.7983, 19848.31133, 20147.26023, 20450.71179, 20758.73384, 21071.39523, 
    21388.76582, 21710.91654, 22037.91939, 22369.84746, 22706.77492, 23048.77707, 23395.93035, 
    23748.31234, 24106.0018, 24469.07866, 24837.62407, 25211.72038, 25591.45122, 25976.90144, 
    26368.15719, 26765.30591, 27168.43635, 27577.63862, 27993.00416, 28414.6258, 28842.59777, 
    29277.01571, 29717.97672, 30165.57935, 30619.92362, 31081.11108, 31549.24479, 32024.42939, 
    32506.77106, 32996.37761, 33493.35845, 33997.82466, 34509.88898, 35029.66585, 35557.27143, 
    36092.82363, 36636.44216, 37188.24848, 37748.36594, 38316.91971, 38894.03685, 39479.84635, 
    40074.47912, 40678.06805, 41290.74805, 41912.65604, 42543.93101, 43184.71404, 43835.14834, 
    44495.37927, 45165.55438, 45845.82346, 46536.33853, 47237.25392, 47948.72627, 48670.91459, 
    49403.98028, 50148.08717, 50903.40156, 51670.09225, 52448.33059, 53238.2905, 54040.14854, 
    54854.0839, 55680.2785, 56518.91698, 57370.18676, 58234.27809, 59111.38409, 60001.70078, 
    60905.42713, 61822.76512, 62753.91976, 63699.09915, 64658.51453, 65632.38031, 66620.91415, 
    67624.33697, 68642.87302, 69676.74993, 70726.19877, 71791.45406, 72872.75389, 73970.33992, 
    75084.45742, 76215.35541, 77363.28663, 78528.50761, 79711.27878, 80911.86446, 82130.53299, 
    83367.5567, 84623.21208, 85897.77972, 87191.5445, 88504.79555, 89837.82636, 91190.93486, 
    92564.42344, 93958.59906, 95373.77332, 96810.26247, 98268.38756, 99748.47446, 101250.854, 
    102775.8618, 104323.8388, 105895.131, 107490.0895, 109109.0707, 110752.4365, 112420.5541, 
    114113.7964, 115832.5418, 117577.1743, 119348.084, 121145.6665, 122970.3236, 124822.4631, 
    126702.499, 128610.8514, 130547.9467, 132514.218, 134510.1046, 136536.0526, 138592.5148, 
    140679.9507, 142798.827, 144949.617, 147132.8016, 149348.8686, 151598.3134, 153881.6385, 
    156199.3543, 158551.9788, 160940.0378, 163364.065, 165824.6021, 168322.199, 170857.4139, 
    173430.8134, 176042.9727, 178694.4754, 181385.9142, 184117.8906, 186891.0151, 189705.9076, 
    192563.1971, 195463.5221, 198407.5309, 201395.8815, 204429.2416, 207508.2892, 210633.7124, 
    213806.2097, 217026.4902, 220295.2735, 223613.2902, 226981.2818, 230400.001, 233870.2118, 
    237392.6898, 240968.2223, 244597.6083, 248281.659, 252021.1976, 255817.0599, 259670.0944, 
    263581.1619, 267551.1368, 271580.9061, 275671.3705, 279823.4442, 284038.055, 288316.145, 
    292658.6702, 297066.6011, 301540.9229, 306082.6355, 310692.7538, 315372.3083
  ) %>% as.double()
  
  scc = data.frame(year, scc)
  
  net_additionality <- net_additionality %>%
    rename(additionality = any_of("additionality_mean"))
  
  net_additionality$additionality = net_additionality$additionality %>%
    as.numeric()
  
  # Calculate yearly change in net additionality
  net_additionality$change <- net_additionality$additionality - dplyr::lag(net_additionality$additionality)
  
  start_year = net_additionality$year[11]
  
  # Drop rows prior to start year + 1
  net_additionality <- net_additionality %>% filter(year >= start_year + 1)
  
  # Calculate the 5-year rolling average
  net_additionality$rolling <- zoo::rollapply(net_additionality$change, width = 5, FUN = mean, fill = NA, align = 'right', partial = TRUE)
  
  # Extract the last row's values for forecasting
  last_row <- net_additionality[nrow(net_additionality), ]
  year <- as.integer(last_row$year)
  net <- last_row$additionality
  year_change <- last_row$rolling
  
  # Check values before entering the forecast loop
  if (is.na(year_change) || length(year_change) == 0) {
    warning("year_change is NA or zero length. Exiting forecast.")
    return(NULL)
  }
  
  if (year_change < 0) {
    warning("year_change is negative. Exiting forecast.")
    return(NULL)
  }
  
  forecast_list <- list()
  eval_year <- year
  
  # Forecast growth until project_end
  while (year < project_end) {
    year_growth <- year_change
    forecast_list[[length(forecast_list) + 1]] <- list(year = year, net = net, year_change = year_growth)
    net <- net + year_change
    year <- year + 1
  }
  
  # Decline after project_end
  while (net >= 0 + year_change) {
    year_decline <- -year_change
    forecast_list[[length(forecast_list) + 1]] <- list(year = year, net = net, year_change = year_decline)
    net <- net + year_decline
    year <- year + 1
  }
  
  # Ensure last value reaches zero
  if (net < 0 + year_change) {
    remaining_year_decline <- -(net %% year_change)
    net <- net + remaining_year_decline
    forecast_list[[length(forecast_list) + 1]] <- list(year = year, net = net, year_change = remaining_year_decline)
  }
  
  # Convert forecast list to data frame
  forecast_df <- do.call(rbind.data.frame, lapply(forecast_list, as.data.frame))
  forecast_df <- dplyr::left_join(forecast_df, scc, by = "year")
  
  forecast_df$scc_discount <- forecast_df$scc / ((1 + delta) ^ (forecast_df$year - eval_year))
  forecast_df$damage <- forecast_df$scc_discount * forecast_df$year_change
  
  return(forecast_df)
}

equivalent_perm <- function(forecast_df) {
  # Ensure forecast_df is not empty
  if (nrow(forecast_df) == 0) {
    warning("forecast_df is empty. Exiting equivalent_perm.")
    return(NULL)
  }
  
  eval_row <- forecast_df[1, ]
  eval_net <- as.numeric(eval_row['net'])
  eval_year_change <- as.numeric(eval_row['year_change'])
  eval_damage <- as.numeric(eval_row['scc_discount']) * eval_net
  
  if (is.na(eval_year_change) || eval_year_change == 0) {
    warning("eval_year_change is NA or zero. Exiting equivalent_perm.")
    return(NULL)
  }
  
  # Calculate release period and damage
  release_period <- ceiling(eval_net / eval_year_change) - 1
  release_index <- nrow(forecast_df) - release_period
  damage_rows <- forecast_df[release_index:nrow(forecast_df), ]
  
  damage <- sum(damage_rows$damage, na.rm = TRUE)
  eperm <- (eval_damage + damage) / eval_damage
  
  if (eperm > 1) {
    warning("eperm is greater than 1. Exiting equivalent_perm.")
    return(NULL)
  }
  
  return(c(eperm, release_index))
}


scc_plot = function(forecast_df){
  
  # Create a plot of the forecast_df
  plot = ggplot(forecast_df, aes(x = year, y = scc_discount, group = 1)) +
    geom_line(colour = "brown2") +
    geom_point(aes(
      text = paste0(
        "Year: ", year,
        "\nSCC Discount: ", format(scc_discount, big.mark = ",", scientific = FALSE)
      )
    ), colour = "brown") +
    labs(title = "SCC Discount Over Time",
         x = "Year",
         y = "SCC Discount") +
    scale_y_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) +
    theme_minimal()
  
  plot = ggplotly(plot,tooltip = "text")
  
  return(plot)

}

perm_plot = function(forecast_df, release_index){
  
  release_year = forecast_df[release_index, 'year']
  release_tonnes = forecast_df[release_index, 'net']
  # find the year when net is max
  proj_year = forecast_df[forecast_df$net == max(forecast_df$net), 'year']
  # Create a plot of the forecast_df
  plot = ggplot(forecast_df, aes(x = year, y = net, group = 1)) +
    geom_line(colour = "green4") +
    geom_point(aes(
      text = paste0(
        "Year: ", year,
        "\nNet Tonnes CO2: ", format(net, big.mark = ",", scientific = FALSE),
        "\nYearly Change CO2: ", format(year_change, big.mark = ",", scientific = FALSE)
      )
    ), colour = "green3") +
    geom_vline(xintercept = release_year, linetype = "dashed", color = "maroon3") +
    geom_hline(yintercept = release_tonnes, linetype = "dashed", color = "maroon3") +
    geom_vline(xintercept = proj_year, linetype = "dashed", color = "blue3") +
    labs(title = "Net Additionality Over Time",
         x = "Year",
         y = "Net Additionality (CO2 Tonnes)") +
    scale_y_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) +
    theme_minimal()
  
  plot = ggplotly(plot,tooltip = "text")


  return(plot)
}