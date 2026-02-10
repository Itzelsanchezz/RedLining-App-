slider_for_pop = function(data, metro_area_selected, min_pop_selected) {
  metro_data = data %>% 
   filter(metro_area == metro_area_selected)
    
   min_pop = min(metro_data$total_pop, na.rm = TRUE)
   max_pop = max(metro_data$total_pop, na.rm = TRUE) 
    
   if (min_pop_selected > max_pop) {
    min_pop_selected = max_pop
  }
    
    
    filtered = metro_data  %>%  
    filter(total_pop >= min_pop_selected)
    
    list(
     data = filtered, 
      min_pop = min_pop, 
     max_pop = max_pop 
    )
    
}
