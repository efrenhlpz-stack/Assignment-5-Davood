
# ASSIGNMENT 5 - DIG ANALYSIS
# Efren Herrera Lopez: 26249493
# Aniket Mrutyunjay Hiremath: 25250999

# 1. LIBRARIES

library(tidyverse)
library(shiny)
library(dplyr)

# 2. DATA PREPARATION

DIG <- read.csv("DIG.csv")
dig_df <- data.frame(DIG)

# 3. USER INTERFACE

ui <- navbarPage(
  
  title = "DIG ANALYSIS",
  
  # -------------------------------
  # TAB 1: SHINY TAB
  # -------------------------------
  
  tabPanel(
    "Shiny Tab",
    
    fluidPage(
      
      titlePanel("Variable Comparison"),
      
      selectInput(
        "data1",
        "Enter the first data to compare:",
        choices = setdiff(names(dig_df), "ID")
      ),
      
      selectInput(
        "data2",
        "Enter the second data to compare:",
        choices = setdiff(names(dig_df), "ID")
      ),
      
      h3("Comparison Table"),
      
      tableOutput("comparation"),
      
      hr(),
      
      titlePanel("Statistical Analysis"),
      
      selectInput(
        "data",
        "Select data for analysis:",
        choices = names(dig_df)[
          sapply(dig_df, is.numeric)
        ]
      ),
      
      selectInput(
        "operation",
        "Select operation:",
        choices = c(
          "Mean" = "mean",
          "Median" = "median",
          "Standard Deviation" = "sd",
          "Sum" = "sum",
          "Minimum" = "min",
          "Maximum" = "max"
        )
      ),
      
      h3("Statistical Results"),
      
      tableOutput("analysis")
    )
  ),
  
  # -------------------------------
  # TAB 2: SHINY GRAPHS
  # -------------------------------
  
  tabPanel(
    "Shiny graphs",
    
    fluidPage(
      
      titlePanel("DIG ANALYSIS - Data Visualization"),
      
      sidebarLayout(
        
        sidebarPanel(
          
          selectInput(
            inputId = "variable",
            label = "Select Variable:",
            choices = c("TRTMT", "RACE"),
            multiple = FALSE
          ),
          
          radioButtons(
            inputId = "SEX",
            label = "Select Sex:",
            choices = c(
              "Female" = "1",
              "Male" = "2"
            )
          ),
          
          sliderInput(
            "BMI",
            "Select Body Mass Range:",
            min = 3,
            max = 80,
            value = c(3, 80)
          ),
          
          sliderInput(
            "DWHFDAYS",
            "Time before Death or Hospitalization:",
            min = 1,
            max = 3000,
            value = c(1, 3000),
            step = 1,
            animate = TRUE
          )
        ),
        
        mainPanel(
          
          h3("BMI versus DWHFDAYS"),
          
          plotOutput("plot1")
          
        )
      )
    )
  )
)

# 4. SERVER

server <- function(input, output, session) {
  
  # -------------------------------
  # COMPARISON TABLE
  # -------------------------------
  
  output$comparation <- renderTable({
    
    req(input$data1, input$data2)
    
    table(
      dig_df[[input$data1]],
      dig_df[[input$data2]]
    )
    
  })
  
  # -------------------------------
  # STATISTICAL ANALYSIS
  # -------------------------------
  
  output$analysis <- renderTable({
    
    req(input$data, input$operation)
    
    dig_df %>%
      group_by(TRTMT) %>%
      summarise(
        result = switch(
          input$operation,
          
          mean = mean(.data[[input$data]], na.rm = TRUE),
          median = median(.data[[input$data]], na.rm = TRUE),
          sum = sum(.data[[input$data]], na.rm = TRUE),
          sd = sd(.data[[input$data]], na.rm = TRUE),
          min = min(.data[[input$data]], na.rm = TRUE),
          max = max(.data[[input$data]], na.rm = TRUE)
        ),
        .groups = "drop"
      )
    
  })
  
  # -------------------------------
  # DATA VISUALIZATION
  # -------------------------------
  
  output$plot1 <- renderPlot({
    
    req(input$variable, input$SEX)
    
    dig_df %>%
      filter(SEX == as.numeric(input$SEX)) %>%
      filter(
        BMI >= input$BMI[1] &
          BMI <= input$BMI[2]
      ) %>%
      filter(
        DWHFDAYS >= input$DWHFDAYS[1] &
          DWHFDAYS <= input$DWHFDAYS[2]
      ) %>%
      ggplot(
        aes(
          x = DWHFDAYS,
          y = BMI,
          colour = (.data[[input$variable]])
        )
      ) +
      geom_point(size = 2) +
      labs(
        x = "Days before Death or Hospitalization",
        y = "BMI",
        colour = input$variable
      ) +
      theme_minimal()
    
  })
  
}

# 5. RUN APPLICATION

shinyApp(ui = ui, server = server)
