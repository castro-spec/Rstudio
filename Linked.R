# app.R - Boston Housing Price Predictor
library(shiny)
library(shinydashboard)  # For better UI
library(tidyverse)
library(tidymodels)
library(MASS)
library(DT)  # For nice tables

# ----------------------------------------------------------
# 1. TRAIN THE MODEL (Runs once when app starts)
# ----------------------------------------------------------
cat("Loading and training model...\n")

# Load data
data("Boston")
boston_data <- Boston

# Train model
set.seed(123)
split <- initial_split(boston_data, prop = 0.8)
train_data <- training(split)

# Create recipe
recipe_spec <- recipe(medv ~ ., data = train_data) %>%
  step_normalize(all_numeric_predictors())

# Train model
model <- linear_reg() %>%
  set_engine("lm") %>%
  fit(medv ~ ., data = train_data)

# Get feature importance
model_summary <- summary(model$fit)
coefficients <- tidy(model)

cat("Model training complete!\n")

# ----------------------------------------------------------
# 2. SHINY UI
# ----------------------------------------------------------
ui <- dashboardPage(
  
  # Header
  dashboardHeader(
    title = "Boston Housing Price Predictor",
    titleWidth = 300
  ),
  
  # Sidebar
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      menuItem("Predictor", tabName = "predictor", icon = icon("calculator")),
      menuItem("Model Info", tabName = "model", icon = icon("chart-line")),
      menuItem("Data Explorer", tabName = "data", icon = icon("database")),
      menuItem("About", tabName = "about", icon = icon("info-circle"))
    ),
    
    # Input sliders for prediction
    br(),
    h4("Enter Property Features:", style = "padding-left: 20px;"),
    
    # Crime rate
    sliderInput("crim", "Crime Rate (per capita):",
                min = 0, max = 90, value = 3.6, step = 0.1),
    
    # Zoning
    sliderInput("zn", "Residential Land Zone (%):",
                min = 0, max = 100, value = 11.4, step = 1),
    
    # Industry
    sliderInput("indus", "Non-Retail Business Acres:",
                min = 0, max = 30, value = 11.1, step = 0.1),
    
    # Charles River
    selectInput("chas", "Charles River (1=Near, 0=Far):",
                choices = c("Not near river" = 0, 
                            "Near river" = 1),
                selected = 0),
    
    # NOX
    sliderInput("nox", "Nitric Oxides Concentration:",
                min = 0.3, max = 0.9, value = 0.55, step = 0.01),
    
    # Rooms
    sliderInput("rm", "Average Rooms per Dwelling:",
                min = 3, max = 9, value = 6.3, step = 0.1),
    
    # Age
    sliderInput("age", "Proportion of Old Homes:",
                min = 0, max = 100, value = 68.6, step = 1),
    
    # Distance
    sliderInput("dis", "Distance to Employment Centers:",
                min = 1, max = 13, value = 3.8, step = 0.1),
    
    # Accessibility
    sliderInput("rad", "Highway Accessibility Index:",
                min = 1, max = 25, value = 9.5, step = 1),
    
    # Tax
    sliderInput("tax", "Property Tax Rate:",
                min = 180, max = 711, value = 408, step = 10),
    
    # Pupil-teacher ratio
    sliderInput("ptratio", "Pupil-Teacher Ratio:",
                min = 12, max = 23, value = 18.5, step = 0.1),
    
    # Black proportion
    sliderInput("black", "Black Population Proportion:",
                min = 0, max = 400, value = 356, step = 1),
    
    # Lower status
    sliderInput("lstat", "Lower Status Population (%):",
                min = 1, max = 40, value = 12.7, step = 0.1),
    
    # Predict button
    actionButton("predict", "Predict Price", 
                 icon = icon("calculator"),
                 style = "background-color: #337ab7; color: white; 
                          margin: 20px; padding: 10px 20px;")
  ),
  
  # Body
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .small-box {height: 120px;}
        .info-box {min-height: 120px;}
        .prediction-box {
          background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
          color: white;
          border-radius: 10px;
          padding: 20px;
          margin: 10px;
          box-shadow: 0 4px 6px rgba(0,0,0,0.1);
        }
      "))
    ),
    
    tabItems(
      
      # --------------------------
      # Tab 1: Predictor
      # --------------------------
      tabItem(tabName = "predictor",
              fluidRow(
                # Prediction result box
                box(
                  title = "Prediction Result",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 6,
                  height = 300,
                  div(class = "prediction-box",
                      h2("Estimated House Value"),
                      h1(textOutput("prediction"), style = "font-size: 60px;"),
                      h3("(in $1000s)"),
                      br(),
                      p("Actual price:", textOutput("actual_price"), 
                        style = "font-size: 16px;")
                  )
                ),
                
                # Model performance metrics
                box(
                  title = "Model Performance",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  height = 300,
                  valueBoxOutput("rmse_box", width = 6),
                  valueBoxOutput("rsq_box", width = 6),
                  valueBoxOutput("mae_box", width = 6),
                  valueBoxOutput("accuracy_box", width = 6)
                )
              ),
              
              fluidRow(
                # Feature importance plot
                box(
                  title = "Top 10 Most Important Features",
                  status = "success",
                  solidHeader = TRUE,
                  width = 12,
                  plotOutput("importance_plot", height = 400)
                )
              )
      ),
      
      # --------------------------
      # Tab 2: Model Information
      # --------------------------
      tabItem(tabName = "model",
              fluidRow(
                box(
                  title = "Model Coefficients",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("coefficients_table")
                )
              ),
              
              fluidRow(
                box(
                  title = "Model Summary",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  verbatimTextOutput("model_summary")
                )
              )
      ),
      
      # --------------------------
      # Tab 3: Data Explorer
      # --------------------------
      tabItem(tabName = "data",
              fluidRow(
                box(
                  title = "Boston Housing Dataset",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("data_table")
                )
              ),
              
              fluidRow(
                box(
                  title = "Data Summary",
                  width = 6,
                  verbatimTextOutput("data_summary")
                ),
                
                box(
                  title = "Distribution of House Prices",
                  width = 6,
                  plotOutput("price_distribution")
                )
              )
      ),
      
      # --------------------------
      # Tab 4: About
      # --------------------------
      tabItem(tabName = "about",
              fluidRow(
                box(
                  title = "About This App",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  h3("Boston Housing Price Prediction App"),
                  p("This application predicts median house prices in Boston suburbs
              using a linear regression model trained on the Boston Housing Dataset."),
                  br(),
                  h4("Features:"),
                  tags$ul(
                    tags$li("Real-time price prediction based on 13 property features"),
                    tags$li("Model performance metrics and visualization"),
                    tags$li("Interactive data exploration"),
                    tags$li("Feature importance analysis")
                  ),
                  br(),
                  h4("Dataset Information:"),
                  p("The Boston Housing Dataset contains 506 observations with 14 features:"),
                  tags$ul(
                    tags$li("CRIM: Per capita crime rate by town"),
                    tags$li("ZN: Proportion of residential land zoned for lots over 25,000 sq.ft."),
                    tags$li("INDUS: Proportion of non-retail business acres per town"),
                    tags$li("CHAS: Charles River dummy variable (1 if tract bounds river; 0 otherwise)"),
                    tags$li("NOX: Nitric oxides concentration (parts per 10 million)"),
                    tags$li("RM: Average number of rooms per dwelling"),
                    tags$li("AGE: Proportion of owner-occupied units built prior to 1940"),
                    tags$li("DIS: Weighted distances to five Boston employment centres"),
                    tags$li("RAD: Index of accessibility to radial highways"),
                    tags$li("TAX: Full-value property-tax rate per $10,000"),
                    tags$li("PTRATIO: Pupil-teacher ratio by town"),
                    tags$li("B: Proportion of blacks by town"),
                    tags$li("LSTAT: % lower status of the population"),
                    tags$li("MEDV: Median value of owner-occupied homes in $1000's (TARGET)")
                  ),
                  br(),
                  p("Built with:", tags$code("R"), ",", tags$code("Shiny"), ",", 
                    tags$code("tidymodels"), "and", tags$code("MASS"), "package.")
                )
              )
      )
    )
  )
)

# ----------------------------------------------------------
# 3. SHINY SERVER
# ----------------------------------------------------------
server <- function(input, output, session) {
  
  # Reactive: Calculate model performance
  model_performance <- reactive({
    # Get test predictions
    test_data <- testing(split)
    test_predictions <- predict(model, new_data = test_data)
    
    # Calculate metrics
    metrics <- test_data %>%
      bind_cols(test_predictions) %>%
      metrics(truth = medv, estimate = .pred)
    
    list(
      rmse = metrics %>% filter(.metric == "rmse") %>% pull(.estimate),
      rsq = metrics %>% filter(.metric == "rsq") %>% pull(.estimate),
      mae = metrics %>% filter(.metric == "mae") %>% pull(.estimate)
    )
  })
  
  # Reactive: Make prediction
  prediction <- reactive({
    # Create input data frame
    input_data <- tibble(
      crim = input$crim,
      zn = input$zn,
      indus = input$indus,
      chas = as.numeric(input$chas),
      nox = input$nox,
      rm = input$rm,
      age = input$age,
      dis = input$dis,
      rad = input$rad,
      tax = input$tax,
      ptratio = input$ptratio,
      black = input$black,
      lstat = input$lstat
    )
    
    # Make prediction
    pred_value <- predict(model, new_data = input_data)$.pred[1]
    
    # Find similar actual houses
    similar_houses <- boston_data %>%
      mutate(distance = abs(medv - pred_value)) %>%
      arrange(distance) %>%
      head(5)
    
    list(
      predicted = pred_value,
      similar = similar_houses
    )
  })
  
  # Output: Prediction value
  output$prediction <- renderText({
    req(prediction())
    sprintf("$%0.1fk", prediction()$predicted)
  })
  
  # Output: Similar actual price
  output$actual_price <- renderText({
    similar <- prediction()$similar
    avg_actual <- mean(similar$medv)
    sprintf("$%0.1fk (based on similar properties)", avg_actual)
  })
  
  # Output: Model metrics boxes
  output$rmse_box <- renderValueBox({
    perf <- model_performance()
    valueBox(
      value = sprintf("%0.2f", perf$rmse),
      subtitle = "RMSE",
      icon = icon("ruler"),
      color = "red"
    )
  })
  
  output$rsq_box <- renderValueBox({
    perf <- model_performance()
    valueBox(
      value = sprintf("%0.3f", perf$rsq),
      subtitle = "R-squared",
      icon = icon("chart-line"),
      color = "green"
    )
  })
  
  output$mae_box <- renderValueBox({
    perf <- model_performance()
    valueBox(
      value = sprintf("%0.2f", perf$mae),
      subtitle = "MAE",
      icon = icon("balance-scale"),
      color = "yellow"
    )
  })
  
  output$accuracy_box <- renderValueBox({
    perf <- model_performance()
    # Calculate accuracy as 1 - (RMSE/mean_price)
    mean_price <- mean(boston_data$medv)
    accuracy_pct <- (1 - (perf$rmse/mean_price)) * 100
    valueBox(
      value = sprintf("%0.1f%%", accuracy_pct),
      subtitle = "Accuracy",
      icon = icon("check-circle"),
      color = "blue"
    )
  })
  
  # Output: Feature importance plot
  output$importance_plot <- renderPlot({
    # Get coefficients (absolute value for importance)
    coef_data <- coefficients %>%
      filter(term != "(Intercept)") %>%
      mutate(importance = abs(estimate)) %>%
      arrange(desc(importance)) %>%
      head(10)
    
    ggplot(coef_data, aes(x = reorder(term, importance), y = importance)) +
      geom_col(fill = "steelblue", alpha = 0.8) +
      geom_text(aes(label = sprintf("%0.3f", estimate)), 
                hjust = -0.1, color = "black", size = 4) +
      coord_flip() +
      labs(x = "Feature", y = "Coefficient Magnitude",
           title = "Top 10 Most Important Features",
           subtitle = "Absolute value of linear regression coefficients") +
      theme_minimal() +
      theme(
        plot.title = element_text(size = 16, face = "bold"),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14)
      )
  })
  
  # Output: Coefficients table
  output$coefficients_table <- renderDT({
    coefficients %>%
      mutate(
        Significance = ifelse(p.value < 0.001, "***",
                              ifelse(p.value < 0.01, "**",
                                     ifelse(p.value < 0.05, "*", "")))
      ) %>%
      datatable(
        options = list(
          pageLength = 10,
          dom = 'Bfrtip',
          buttons = c('copy', 'csv', 'excel')
        ),
        rownames = FALSE,
        colnames = c("Term", "Estimate", "Std. Error", "Statistic", "P-value", "Significance")
      ) %>%
      formatRound(columns = c('estimate', 'std.error', 'statistic'), digits = 4) %>%
      formatSignif(columns = 'p.value', digits = 3)
  })
  
  # Output: Model summary
  output$model_summary <- renderPrint({
    model_summary
  })
  
  # Output: Data table
  output$data_table <- renderDT({
    datatable(
      boston_data,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      ),
      filter = 'top'
    ) %>%
      formatRound(columns = names(boston_data), digits = 2)
  })
  
  # Output: Data summary
  output$data_summary <- renderPrint({
    summary(boston_data)
  })
  
  # Output: Price distribution plot
  output$price_distribution <- renderPlot({
    ggplot(boston_data, aes(x = medv)) +
      geom_histogram(fill = "steelblue", bins = 30, alpha = 0.7) +
      geom_vline(xintercept = prediction()$predicted, 
                 color = "red", linetype = "dashed", size = 1.5) +
      annotate("text", x = prediction()$predicted, y = 30,
               label = "Current Prediction", 
               color = "red", hjust = -0.1) +
      labs(x = "Median Value ($1000s)", y = "Frequency",
           title = "Distribution of House Prices",
           subtitle = "Red line shows current prediction") +
      theme_minimal()
  })
  
  # Observe: Update sliders to show current values
  observe({
    # Update prediction when any input changes (debounced)
    prediction()
  })
  
  # Observe: Reset to average values
  observeEvent(input$reset, {
    # Reset all sliders to dataset averages
    updateSliderInput(session, "crim", value = mean(boston_data$crim))
    updateSliderInput(session, "zn", value = mean(boston_data$zn))
    # ... reset other inputs
  })
}

# ----------------------------------------------------------
# 4. RUN THE APP
# ----------------------------------------------------------
cat("Starting Shiny app...\n")
shinyApp(ui = ui, server = server)