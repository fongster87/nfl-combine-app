```{r setup, include=FALSE}
knitr::opts_chunk$set(
  echo = FALSE,
  message = FALSE,
  warning = FALSE
)
#libraries
library(shiny)
library(tidyverse)
library(dplyr)
library(ggplot2)

#functions
source("NFL Combine Functions.R")

#Data
combine <- readRDS("combine_data.rds")

```

```{r}

position_choices <- c(
  "Quarterbacks" = "QB",
  "Running Backs" = "RB",
  "Wide Receivers" = "WR",
  "Tight Ends" = "TE",
  "Offensive Tackles" = "OT",
  "Offensive Guard" = "OG",
  "Center" = "C",
  "Defensive Tackles" = "DT",
  "Defensive Ends" = "DE",
  "Linebackers" = "LB",
  "Safeties" = "S",
  "Cornerbacks" = "CB"
)

ui <- fluidPage(
  
  tags$head(
    tags$style(HTML("
      
      /* Make the R Markdown container use the full browser width */
      .main-container {
        max-width: 100% !important;
        width: 100% !important;
        margin: 0 !important;
        padding-left: 20px !important;
        padding-right: 20px !important;
      }

      body {
        margin: 0;
        padding: 0;
      }

      /* Reduce some of the default spacing */
      h2 {
        margin-top: 10px;
        margin-bottom: 10px;
      }

      h3, h4 {
        margin-top: 10px;
        margin-bottom: 8px;
      }

      .form-group {
        margin-bottom: 8px;
      }

      .shiny-input-container {
        margin-bottom: 6px;
      }

    "))
  ),
  
  titlePanel("Football Combine Testing App"),
  
  fluidRow(
    
    # LEFT SIDE: Inputs
    column(
      width = 3,
      
      wellPanel(
        
        textInput(
          "player_name",
          "Player Name:",
          value = ""
        ),
        
        selectInput(
          inputId = "player_position",
          label = "Position Group:",
          choices = position_choices,
          selected = "QB"
        ),
        
        h4("Measurements"),
        
        textInput(
          "height_input",
          "Height, NFL format:",
          value = ""
        ),
        
        numericInput(
          "weight_input",
          "Weight:",
          value = NA
        ),
        
        textInput(
          "hand_input",
          "Hand Size:",
          value = ""
        ),
        
        textInput(
          "arm_input",
          "Arm Length:",
          value = ""
        ),
        
        textInput(
          "wingspan_input",
          "Wingspan:",
          value = ""
        ),
        
        h4("Combine Testing"),
        
        numericInput(
          "forty_input",
          "40-Yard Dash:",
          value = NA
        ),
        
        numericInput(
          "shuttle_input",
          "20-Yard Shuttle:",
          value = NA
        ),
        
        numericInput(
          "vertical_input",
          "Vertical Jump:",
          value = NA
        ),
        
        textInput(
          "broad_input",
          "Broad Jump, ft'in\":",
          value = ""
        ),
        
        numericInput(
          "cone_input",
          "3-Cone Drill:",
          value = NA
        ),
        
        actionButton(
          "clear_inputs",
          "Clear"
        )
      )
    ),
    
    # RIGHT SIDE: Plots and table
    column(
      width = 9,
      
      plotOutput(
        "player_measurement_plot",
        height = "30vh"
      ),
      
      plotOutput(
        "player_test_plot",
        height = "30vh"
      ),
      
      h4("Top 5 Player Comparisons"),
      
      tableOutput(
        "player_comp"
      )
    )
  )
)



server <- function(input, output, session) {
  
  #Player Analysis  
  #Player Athletic Profile 
  player_plots <- reactive({
    
    req(
      nzchar(input$player_name),
    )
    
    player_athletic_profile(
      data = combine,
      player_name_pick = input$player_name,
      position_group_pick = input$player_position,
      height = input$height_input,
      weight = input$weight_input,
      hand = input$hand_input,
      arm = input$arm_input,
      wingspan = input$wingspan_input,
      forty = input$forty_input,
      shuttle = input$shuttle_input,
      vertical = input$vertical_input,
      broad = input$broad_input,
      cone = input$cone_input
    )
  })
  
  output$player_measurement_plot <- renderPlot({
    player_plots()$measurements
  })
  
  output$player_test_plot <- renderPlot({
    player_plots()$tests
  })
  
  #Player Comps 
  player_comp <- reactive({
    
    req(
      input$player_position,
      nzchar(input$height_input),
      !is.na(input$weight_input),
      nzchar(input$hand_input),
      nzchar(input$arm_input),
      nzchar(input$wingspan_input),
    )
    
    player_comps(
      data = combine,
      position_group_pick = input$player_position,
      height = input$height_input,
      weight = input$weight_input,
      hand = input$hand_input,
      arm = input$arm_input,
      wingspan = input$wingspan_input,
      n_comps = 5
    )
  })
  
  
  output$player_comp <- renderTable({
    
    player_comp()
    
  })
  
  
  #Clear Button
  observeEvent(input$clear_inputs, {
    updateTextInput(session, "player_name", value = "")
    updateSelectInput(session, "player_position", selected = "QB")
    updateTextInput(session, "height_input", value = "")
    updateNumericInput(session, "weight_input", value = NA)
    updateTextInput(session, "hand_input", value = "")
    updateTextInput(session, "arm_input", value = "")
    updateTextInput(session, "wingspan_input", value = "")
    updateNumericInput(session, "forty_input", value = NA)
    updateNumericInput(session, "shuttle_input", value = NA)
    updateNumericInput(session, "vertical_input", value = NA)
    updateTextInput(session, "broad_input", value = "")
    updateNumericInput(session, "cone_input", value = NA)
  })
  
}

shinyApp(ui = ui, server = server)
```