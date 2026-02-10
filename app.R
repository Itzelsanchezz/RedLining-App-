library(shiny)
library(tidyverse)

library(markdown)
#load data
redlining = read_csv(file = "data/redlining.csv")

metro_areas = sort(unique(redlining$metro_area))


populations = c(
  "Local White Pop. within Zone" = "pct_white", 
  "Surrounding White Pop. within Zone" = "surr_area_pct_white", 
  "Local Black Pop. within Zone" = "pct_black", 
  "Surrounding Black Pop. within Zone" = "surr_area_pct_black",
  "Local Hispanic Pop. within Zone" = "pct_hisp", 
  "Surrounding Hispanic Pop. within Zone" = "surr_area_pct_hisp", 
  "Local Asian Pop. within Zone" = "pct_asian", 
  "Surrounding Asian Pop. within Zone" = "surr_area_pct_asian", 
  "Local Other Pop. within Zone" = "pct_other", 
  "Surrounding Other Pop. within Zone" = "surr_area_pct_other"
)


min_population = floor(min(redlining$total_pop, na.rm = TRUE)) 
max_population = ceiling(max(redlining$total_pop, na.rm = TRUE))




ui = navbarPage(
  title = "Redlining",
  tabPanel(
      title = "Graph", 
      titlePanel(title = "Redlining in Metro Areas by Holc Grade"),
      sidebarLayout(
        
        sidebarPanel(
          selectizeInput(
            inputId = "area_metropol", 
            label = "Metro Area", 
            choices = metro_areas, 
            selected = "Chicago-Naperville-Elgin, IL-IN-WI"
          ), 
          selectInput(
            inputId = "pop_group", 
            label = "Racial Groups:", 
            choices = populations,
            selected = "pct_black"
          ), 
          sliderInput(
            inputId = "min_pop", 
            label = "Total Population", 
            min = min_population, 
            max = max_population, 
            value = min_population, 
            step = 1000
          )
          
        ), 
        mainPanel(plotOutput("plot"))
      )
    ), 
  tabPanel(title = "Table", tableOutput("table")), 
  tabPanel(title = "About", includeMarkdown("about.Rmd")) 
)







# Define server logic required to draw a histogram
server = function(input, output) {

  
  
data_react = reactive({
  req(input$area_metropol, input$pop_group, input$min_pop)
  
  result = slider_for_pop(redlining, input$area_metropol, input$min_pop)
    
    
    updateSliderInput(
      inputId = "min_pop", 
      min = result$min_pop, 
      max = result$max_pop, 
      value = input$min_pop
    )
  result$data 
 
})
  
  
  
  
  
  
  output$plot = renderPlot({  
    req(input$area_metropol, input$pop_group, input$min_pop)
    
  
  
  plotting_data = data_react() |>  
        group_by(holc_grade) |> 
       summarize(
         pct_num = sum(.data[[input$pop_group]], na.rm = TRUE) / 
           sum(total_pop, na.rm = TRUE) * 100, 
         .groups = "drop"
       ) |> 
        mutate(
          holc_grade = factor(holc_grade, levels = c("A", "B", "C", "D"))
        )
  
  
  
  
  
    colors = c(
      "pct_white" = "#e31a1c",
      "surr_area_pct_white" = "#e31a1c", 
      "pct_black" =  "#1f78b4", 
      "surr_area_pct_black" =  "#1f78b4", 
      "pct_hisp" = "#33a02c", 
      "surr_area_pct_hisp" = "#33a02c", 
      "pct_asian" =  "#ff7f00", 
      "surr_area_pct_asian" = "#ff7f00", 
      "pct_other" ="#6a3d9a", 
      "surr_area_pct_other" = "#6a3d9a"
    )
    
  base_col = unname(colors[input$pop_group])
    if(is.na(base_col) || length(base_col) == 0) base_col = "#e31a1c"
    holc_colors = colorRampPalette(c("#f7f7f7", base_col)) (4)
      
      
    ggplot(plotting_data, aes(x = holc_grade, y = pct_num, fill = holc_grade)) + 
      geom_col() +
      scale_fill_manual(values = holc_colors) + 
      scale_y_continuous(labels = scales::label_percent(scale = 1)) + 
      theme_bw()
    #print(plotting_data)
  })
  
  
  output$table = renderTable({
    req(data_react()) 
    
      data_react() |> 
        select(holc_grade, total_pop, pct_white, pct_black, pct_hisp, pct_asian, pct_other)
  })
} 
  
shinyApp(ui = ui, server = server)
