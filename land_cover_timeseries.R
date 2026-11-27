

get_luc_timeseries <- function(data,t0,tend,
                               additionality=TRUE){
  years_list <- seq(t0,tend)
  df <- data.frame(matrix(ncol=4,nrow=8*length(years_list)))
  colnames(df) <- c('year','type','luc','percentage')
  counter <- 1
  for(year in years_list) {
    for(i in seq (1:4)) {
      if (additionality==TRUE){
        for(type_value in c('Project','Counter Factual')) {
          total <- data %>% filter(type == type_value) %>% nrow()
          no_class_i <- data %>% filter(type == type_value & .data[[paste0('luc_',year)]]==i) %>% nrow()
          prop <- no_class_i/total
          df[counter,1] <- year
          df[counter,2] <- type_value
          df[counter,3] <- i
          df[counter,4] <- prop*100
          counter <- counter+1
        }
      } else {
        for(type_value in c('Buffer','Counter Factual')) {
          total <- data %>% filter(type == type_value) %>% nrow()
          no_class_i <- data %>% filter(type == type_value & .data[[paste0('luc_',year)]]==i) %>% nrow()
          prop <- no_class_i/total
          df[counter,1] <- year
          df[counter,2] <- type_value
          df[counter,3] <- i
          df[counter,4] <- prop*100
          counter <- counter+1
        }
      }
    }
  }
  return(drop_na(df))
}

luc_class_uncertainty = function(data,t0,class,
                                 tend,additionality=TRUE) {
  years_list = seq(t0-10,tend)
  df = data.frame(matrix(ncol=4,nrow=2*length(unique(data$pair))*length(years_list)))
  colnames(df) = c('year','type','pair','percent_class1')
  counter = 1
  for(year in years_list) {
    if (additionality == TRUE) {
      for(type_value in c('Project','Counter Factual')) {
        for(pair_id in unique(data$pair)) {
          total = data %>% filter(type == type_value & pair == pair_id) %>% nrow()
          no_class_i = data %>% filter(type == type_value & pair == pair_id & .data[[paste0('luc_',year)]]==class) %>% nrow()
          prop = no_class_i/total
          df[counter,1] = year
          df[counter,2] = type_value
          df[counter,3] = pair_id
          df[counter,4] = prop*100
          counter = counter+1
        }
      }
    } else {
      for(type_value in c('Buffer','Counter Factual')) {
        for(pair_id in unique(data$pair)) {
            total = data %>% filter(type == type_value & pair == pair_id) %>% nrow()
            no_class_i = data %>% filter(type == type_value & pair == pair_id & .data[[paste0('luc_',year)]]==class) %>% nrow()
            prop = no_class_i/total
            df[counter,1] = year
            df[counter,2] = type_value
            df[counter,3] = pair_id
            df[counter,4] = prop*100
            counter = counter+1
        }
      }
    }
  }
  return(drop_na(df))
}

# Example usage with your data
# interactive_plot <- plot_matching_variables(data, start_year = 2020)
# interactive_plot
