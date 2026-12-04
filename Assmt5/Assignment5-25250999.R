# Assignment-5-HDS5105


Aniket Mrutyunjay Hiremath:25250999.

Efren Herrera Lopez:26249493.  


library(shinydashboard)
library(dplyr)
library(ggplot2)
library(DT)

DIG_data <- read.csv("DIG.csv") %>%
  select(
    ID, TRTMT, AGE, SEX, BMI, KLEVEL, CREAT, DIABP, SYSBP,
    HYPERTEN, CVD, WHF, DIG, HOSP, HOSPDAYS, DEATH, DEATHDAY
  ) %>%
  mutate(
    ID = as.factor(ID),
    KLEVEL = ifelse(KLEVEL > 10, NA, KLEVEL),
    TRTMT = factor(TRTMT, levels = c(0, 1), labels = c("Placebo", "Digoxin")),
    SEX = factor(SEX, levels = c(1, 2), labels = c("Male", "Female")),
    DEATH = factor(DEATH, levels = c(0, 1), labels = c("Alive", "Dead")),
    across(
      c(HYPERTEN, CVD, WHF, DIG, HOSP),
      ~ factor(.x, levels = c(0, 1), labels = c("No", "Yes"))
    )
  )

variable_choices <- c(
  "Treatment Group" = "TRTMT",
  "Age (years)" = "AGE",
  "Sex" = "SEX",
  "Body Mass Index (kg/m2)" = "BMI",
  "Serum Potassium (mEq/L)" = "KLEVEL",
  "Serum Creatinine (mg/dL)" = "CREAT",
  "Diastolic BP (mmHg)" = "DIABP",
  "Systolic BP (mmHg)" = "SYSBP",
  "Hypertension History" = "HYPERTEN",
  "Cardiovascular Disease" = "CVD",
  "Worsening Heart Failure" = "WHF",
  "Digoxin Toxicity" = "DIG",
  "Any Hospitalisation" = "HOSP",
  "Days to First Hospitalisation" = "HOSPDAYS",
  "Vital Status" = "DEATH",
  "Follow-up Days" = "DEATHDAY"
)

cat_variabless <- variable_choices[sapply(var_choices, function(x) is.factor(dig_data[[x]]))]

get_label <- function(variable_name) {
  if (is.null(variable_name) || variable_name == "None") return(NULL)
  lbl <- names(var_choices)[match(variable_name, variable_choices)]
  if (is.na(lbl)) return(variable_name)
  return(lbl)
}

ui <- dashboardPage(
  dashboardHeader(title = "Digoxin Trial Explorer", titleWidth = 250),
  
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      id = "tabs",
      menuItem("Overview", tabName = "overview", icon = icon("info-circle"), selected = TRUE),
      menuItem("Visualisation", tabName = "plots", icon = icon("chart-bar")),
      menuItem("Data Table", tabName = "table", icon = icon("table"))
    ),
    hr(),
    
    conditionalPanel(
      condition = "input.tabs == 'plots'",
      sliderInput("sample_size", "Sample Size", min = 500, max = nrow(dig_data), value = 2500, step = 250),
      checkboxInput("smooth", "Add Smooth Line", value = FALSE),
      checkboxInput("jitter", "Add Jitter", value = FALSE),
      hr(),
      selectInput("x_var", "X Variable", choices = var_choices, selected = "AGE"),
      selectInput("y_var", "Y Variable", choices = var_choices, selected = "SYSBP"),
      selectInput("color_var", "Color By", choices = c("None" = "None", var_choices)),
      selectInput("facet_row", "Facet Row", choices = c("None" = "None", cat_vars)),
      selectInput("facet_col", "Facet Column", choices = c("None" = "None", cat_vars))
    ),
    
    conditionalPanel(
      condition = "input.tabs == 'table'",
      selectInput("filter_var", "Filter by Variable", choices = c("None" = "None", var_choices), selected = "None"),
      uiOutput("dynamic_filter"),
      br(),
      actionButton( "reset filter","Reset Filter")
    )
  ),
  
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "overview",
        fluidRow(
          valueBoxOutput("box_total", width = 6),
          valueBoxOutput("box_age", width = 6)
        ),
        fluidRow(
          valueBoxOutput("box_hosp", width = 6),
          valueBoxOutput("box_death", width = 6)
        ),
        fluidRow(
          box(
            title = "About the Dashboard",
            width = 6,
            p("This Shiny App explores the patient baseline characteristics and the clinical outcomes from 'Digitalis Investigation Group (DIG)' randomized trial."),
            tags$ul(
              tags$li(strong("Overview:"), " These are the Summary statistics and comparison across randomized treatment groups."),
              tags$li(strong("Visualisation:"), " Interactive plots comparing variables with automatic chart selection."),
              tags$li(strong("Data Table:"), "Patient-level trial records are searchable in the provided tables.")
            ),
            p("The dataset covers 6,800 heart failure patients who were randomly assigned to receive either Digoxin or a placebo.")
          ),
          box(
            title = "Summary by Treatment Group",
            width = 6,
            tableOutput("summary_table")
          )
        )
      ),
      
      tabItem(
        tabName = "plots",
        fluidRow(
          box(
            title = "Variable Relationship",
            width = 12,
            plotOutput("main_plot", height = "480px")
          )
        )
      ),
      
      tabItem(
        tabName = "table",
        fluidRow(
          box(
            title = "DIG Patient Records",
            width = 12,
            DTOutput("data_table")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  output$box_total <- renderValueBox({
    valueBox(nrow(DIG_data), "Total Patients", icon = icon("users"), color = "blue")
  })
  
  
  output$box_age <- renderValueBox({
    avg_age <- round(mean(DIG_data$AGE, na.rm = TRUE), 1)
    valueBox(paste(avg_age, "yrs"), "Mean Age", icon = icon("user"), color = "yellow")
  })
  
  
  output$box_hosp <- renderValueBox({
    pct <- round(mean(DIG_data$HOSP == "Yes", na.rm = TRUE) * 100, 1)
    valueBox(paste0(pct, "%"), "Hospitalisation", icon = icon("hospital"), color = "green")
  })
  
  output$box_death <- renderValueBox({
    pct <- round(mean(DIG_data$DEATH == "Dead", na.rm = TRUE) * 100, 1)
    valueBox(paste0(pct, "%"), "Mortality Rate", icon = icon("heartbeat"), color = "red")
  })
  
  output$summary_table <- renderTable({
    DIG_data %>%
      group_by(Group = TRTMT) %>%
      summarise(
        Patients = n(),
        Mean_Age = round(mean(AGE, na.rm = TRUE), 1),
        Hosp_Pct = round(mean(HOSP == "Yes", na.rm = TRUE) * 100, 1),
        Death_Pct = round(mean(DEATH == "Dead", na.rm = TRUE) * 100, 1)
      )
  })
  
  plot_data <- reactive({
    DIG_data[sample(nrow(dig_data), min(input$sample_size, nrow(dig_data))), ]
  })
  
  output$main_plot <- renderPlot({
    df <- plot_data()
    x_is_factor <- is.factor(df[[input$x_var]])
    y_is_factor <- is.factor(df[[input$y_var]])
    
    if (x_is_factor && y_is_factor) {
      p <- ggplot(df, aes_string(x = input$x_var, fill = input$y_var)) +
        geom_bar(position = "dodge") +
        labs(
          x = get_label(input$x_var),
          y = "Number of Patients",
          fill = get_label(input$y_var)
        )
    } else {
      p <- ggplot(df, aes_string(x = input$x_var, y = input$y_var))
      
      if (!x_is_factor && !y_is_factor) {
        if (input$jitter) {
          p <- p + geom_jitter(alpha = 0.5)
        } else {
          p <- p + geom_point(alpha = 0.5)
        }
        if (input$smooth) {
          p <- p + geom_smooth()
        }
      } else {
        p <- p + geom_boxplot(alpha = 0.7)
        if (input$jitter) {
          p <- p + geom_jitter(width = 0.15, alpha = 0.25)
        }
      }
      
      if (input$color_var != "None") {
        p <- p + aes_string(color = input$color_var, fill = input$color_var)
      }
      
      p <- p + labs(
        x = get_label(input$x_var),
        y = get_label(input$y_var),
        color = get_label(input$color_var),
        fill = get_label(input$color_var)
      )
    }
    
    row_fac <- if (input$facet_row == "None") "." else input$facet_row
    col_fac <- if (input$facet_col == "None") "." else input$facet_col
    if (row_fac != "." || col_fac != ".") {
      p <- p + facet_grid(paste(row_fac, "~", col_fac))
    }
    
    p + theme_minimal(base_size = 13)
  })
  
  observeEvent(input$reset_filter, {
    updateSelectInput(session, "filter_var", selected = "None")
  })
  
  output$dynamic_filter <- renderUI({
    req(input$filter_var)
    if (input$filter_var == "None") return(NULL)
    
    col_vec <- DIG_data[[input$filter_var]]
    lbl <- get_label(input$filter_var)
    
    if (is.factor(col_vec)) {
      selectInput(
        "cat_filter",
        label = paste("Select", lbl),
        choices = levels(col_vec),
        selected = levels(col_vec),
        multiple = TRUE
      )
    } else {
      min_val <- floor(min(col_vec, na.rm = TRUE))
      max_val <- ceiling(max(col_vec, na.rm = TRUE))
      sliderInput(
        "num_filter",
        label = paste(lbl, "Range"),
        min = min_val,
        max = max_val,
        value = c(min_val, max_val)
      )
    }
  })
  
  
  
  filtered_data <- reactive({
    df <- DIG_data
    var <- input$filter_var
    if (is.null(var) || var == "None") return(df)
    
    col_vec <- df[[var]]
    if (is.factor(col_vec) && !is.null(input$cat_filter)) {
      df <- df[col_vec %in% input$cat_filter, ]
    } else if (is.numeric(col_vec) && !is.null(input$num_filter)) {
      df <- df[!is.na(col_vec) & col_vec >= input$num_filter[1] & col_vec <= input$num_filter[2], ]
    }
    df
  })
  
  output$data_table <- renderDT({
    datatable(
      filtered_data(),
      filter = "top",
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
}

shinyApp(ui = ui, server = server)