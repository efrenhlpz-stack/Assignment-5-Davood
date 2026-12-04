# Assignment-5-Davood
Efren Herrera Lopez:26249493. Aniket Mrutyunjay Hiremath:25250999 First version EF

# Background work #

```{r setup, include=FALSE}
knitr::opts_chunk$set(error = TRUE)
```

```{r, warning=FALSE, message=FALSE, echo=FALSE}
if (!require("tidyverse")) installed.packages("tidyverse")
if (!require("shiny")) installed.packages("shiny")
if (!require("dplyr")) installed.packages("dplyr")
if (!require("palmerpenguins")) installed.packages("palmerpenguins")
library(tidyverse)
library(shiny)
library(dplyr)
library(palmerpenguins)
```

# Preparation of Data #

```{r}
DIG <- read.csv("DIG.csv")
dig_df <- data.frame(DIG)
dig_df
```

# Shiny Tab #
```{r}
DATA <- fluidPage(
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

tableOutput("comparation"),
selectInput(
    "data",
    "Select data for analysis:",
    choices = setdiff(names(dig_df), "ID")
),
selectInput(
    "operation",
    "Select operation:",
    choices =c("Mean" = "mean", "Median" = "median", "Standard Deviation" = "sd", "Sum" = "sum", "Minimum" = "min", "Maximum" = "max")
    ),
tableOutput("analysis")
)

ANALYSIS <- function(input, output, session) {
  output$comparation <- renderTable({
    req(input$data1, input$data2)
    
table(
  dig_df[[input$data1]],
  dig_df[[input$data2]]
  )
})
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
    )
})
}
shinyApp(DATA, ANALYSIS)
```
# Shiny graphs #
```{r}
GRAPH <- fluidPage(
  titlePanel("DIG ANALYSIS"),
  sidebarLayout(
    sidebarPanel(
        selectInput(inputId = "variable", label = "Select Variable:", choices = c("TRTMT", "RACE"), multiple = FALSE),
        radioButtons(inputId = "SEX", label = "Select Sex:", choices = c("Female" = "1", "Male" = "2")),
        sliderInput("BMI", "Select Body Mass Range:", min = 3, max = 80, value = c(3, 80)),
        sliderInput("DWHFDAYS", "Time before Death or Hospitalization:", min = 1, max = 3000, value = c(1, 3000), step = 1, animate = TRUE)

    ),
    mainPanel(
    plotOutput("plot1")
    )
  )
)

ANALITICS <- function(input, output) {
  
  output$plot1 <- renderPlot({ 
    dig_df %>%
      filter(SEX == as.numeric(input$SEX)) %>%
      filter(BMI >= input$BMI[1] & BMI <= input$BMI[2]) %>%
      filter(DWHFDAYS >= input$DWHFDAYS[1] & DWHFDAYS <= input$DWHFDAYS[2]) %>%
      ggplot(aes(x = DWHFDAYS, y = BMI, colour = .data[[input$variable]])) +
      geom_point(size = 2)
    })
}

shinyApp(GRAPH, ANALITICS)
```