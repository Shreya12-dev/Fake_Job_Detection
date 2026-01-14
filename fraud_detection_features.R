library(tidyverse)
library(randomForest)
library(xgboost)
library(stringr)
library(shiny)
library(shinydashboard)
library(plotly)
library(randomForest)
library(xgboost)
library(tidyverse)
library(stringr)

# Load dataset
job_data <- read.csv("C://Users//Admin//Documents//DS_CP//fake_real_jobs.csv", stringsAsFactors = FALSE)

# (assumed 50-50 split)
job_data$fraudulent <- rep(c(0, 1), each = nrow(job_data) / 2)

# Feature Engineering 
job_data <- job_data %>%
  mutate(
    has_description = ifelse(is.na(description) | description == "", 0, 1),
    suspicious_words_desc = ifelse(grepl("work from home|quick money|immediate start|earn money|make money|part time|flexible hours|no qualification|no skills|work at home|urgently needed|hiring now|apply now|limited time|special offer", tolower(description)), 1, 0),
    suspicious_length_desc = ifelse(nchar(description) < 40 | nchar(description) > 3000, 1, 0),
    poor_grammar_desc = ifelse(grepl("\\b[uU]\\b|\\b[rR]\\b|\\b[oO]\\b|\\b[kK]\\b|thx|pls|plz|ASAP", description), 1, 0),
    professional_tone = ifelse(grepl("responsibilities|collaborating|cross-functional|agile|scalable|requirements|SQL|RESTful|APIs|team player|software|business intelligence|stakeholders|dashboards|data analytics|pipelines|communication", tolower(description)), 1, 0),
    experience_keywords = ifelse(grepl("[0-9]+\\+? (year|yrs)|experienced|hands-on|track record|strong background", tolower(requirements)), 1, 0),
    realistic_salary_range = ifelse(grepl("\\$[0-9]{2,3},?[0-9]{0,3} ?- ?\\$[0-9]{2,3},?[0-9]{0,3}", salary_range), 1, 0),
    has_requirements = ifelse(is.na(requirements) | requirements == "", 0, 1),
    suspicious_requirements = ifelse(grepl("no experience|no qualification|no skills|basic computer|quick learner", tolower(requirements)), 1, 0),
    suspicious_length_req = ifelse(nchar(requirements) < 30 | nchar(requirements) > 2000, 1, 0),
    has_location = ifelse(is.na(location) | location == "", 0, 1),
    multiple_locations = ifelse(str_count(location, ",") > 1, 1, 0),
    vague_location = ifelse(grepl("remote|work from home|anywhere|multiple locations|various locations", tolower(location)), 1, 0),
    has_salary = ifelse(is.na(salary_range) | salary_range == "", 0, 1),
    unrealistic_salary = ifelse(grepl("negotiable|commission|bonus|unlimited earning", tolower(salary_range)), 1, 0),
    has_company_profile = ifelse(is.na(company_profile) | company_profile == "", 0, 1),
    vague_company_profile = ifelse(nchar(company_profile) < 30 | !grepl("we|our|team|company|mission|service|product", tolower(company_profile)), 1, 0),
    has_logo = ifelse(tolower(has_company_logo) == "yes", 1, 0),
    has_questions = ifelse(tolower(has_questions) == "yes", 1, 0)
  )

# Balance dataset
fraud_jobs <- job_data %>% filter(fraudulent == 1)
real_jobs <- job_data %>% filter(fraudulent == 0)
set.seed(123)
balanced_real_jobs <- real_jobs %>% sample_n(nrow(fraud_jobs))
balanced_dataset <- bind_rows(fraud_jobs, balanced_real_jobs) %>% sample_frac(1)

# Select features
features_bal <- balanced_dataset %>%
  select(
    has_description, suspicious_words_desc, suspicious_length_desc, poor_grammar_desc, professional_tone,
    experience_keywords, realistic_salary_range,
    has_requirements, suspicious_requirements, suspicious_length_req,
    has_location, multiple_locations, vague_location,
    has_salary, unrealistic_salary,
    has_company_profile, vague_company_profile,
    has_logo, has_questions
  )

labels_bal <- balanced_dataset$fraudulent


# Load models
rf_model <- readRDS("C:/Users/Admin/Documents/DS_CP/random_forest_model.rds")
xgb_model <- readRDS("C:/Users/Admin/Documents/DS_CP/xgboost_model.rds")

# Feature extraction function
extract_features <- function(description, requirements, location, salary_range, company_profile, has_logo, has_questions) {
  data.frame(
    has_description = ifelse(is.na(description) | description == "", 0, 1),
    suspicious_words_desc = ifelse(grepl("work from home|quick money|immediate start|earn money|make money|part time|flexible hours|no qualification|no skills|work at home|urgently needed|hiring now|apply now|limited time|special offer", tolower(description)), 1, 0),
    suspicious_length_desc = ifelse(nchar(description) < 40 | nchar(description) > 3000, 1, 0),
    poor_grammar_desc = ifelse(grepl("\\b[uU]\\b|\\b[rR]\\b|\\b[oO]\\b|\\b[kK]\\b|thx|pls|plz|ASAP", description), 1, 0),
    professional_tone = ifelse(grepl("responsibilities|collaborating|cross-functional|agile|scalable|requirements|SQL|RESTful|APIs|team player|software|business intelligence|stakeholders|dashboards|data analytics|pipelines|communication", tolower(description)), 1, 0),
    experience_keywords = ifelse(grepl("[0-9]+\\+? (year|yrs)|experienced|hands-on|track record|strong background", tolower(requirements)), 1, 0),
    realistic_salary_range = ifelse(grepl("\\$[0-9]{2,3},?[0-9]{0,3} ?- ?\\$[0-9]{2,3},?[0-9]{0,3}", salary_range), 1, 0),
    has_requirements = ifelse(is.na(requirements) | requirements == "", 0, 1),
    suspicious_requirements = ifelse(grepl("no experience|no qualification|no skills|basic computer|quick learner", tolower(requirements)), 1, 0),
    suspicious_length_req = ifelse(nchar(requirements) < 30 | nchar(requirements) > 2000, 1, 0),
    has_location = ifelse(is.na(location) | location == "", 0, 1),
    multiple_locations = ifelse(str_count(location, ",") > 1, 1, 0),
    vague_location = ifelse(grepl("remote|work from home|anywhere|multiple locations|various locations", tolower(location)), 1, 0),
    has_salary = ifelse(is.na(salary_range) | salary_range == "", 0, 1),
    unrealistic_salary = ifelse(grepl("negotiable|commission|bonus|unlimited earning", tolower(salary_range)), 1, 0),
    has_company_profile = ifelse(is.na(company_profile) | company_profile == "", 0, 1),
    vague_company_profile = ifelse(nchar(company_profile) < 30 | !grepl("we|our|team|company|mission|service|product", tolower(company_profile)), 1, 0),
    has_logo = ifelse(tolower(has_logo) == "yes", 1, 0),
    has_questions = ifelse(tolower(has_questions) == "yes", 1, 0)
  )
}

library(shiny)
library(shinydashboard)
library(plotly)


#UI
ui <- dashboardPage(
  dashboardHeader(title = "Fake Job Detector"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Detector", tabName = "detector", icon = icon("search"))
    )
  ),
  dashboardBody(
    tabItems(
      tabItem(tabName = "detector",
              fluidRow(
                box(title = "Job Details", status = "primary", solidHeader = TRUE, width = 6,
                    textAreaInput("desc", "Job Description:", rows = 4),
                    textAreaInput("req", "Requirements:", rows = 3),
                    textInput("location", "Location:"),
                    textInput("salary", "Salary Range:"),
                    textAreaInput("profile", "Company Profile:", rows = 2),
                    selectInput("logo", "Has Company Logo?", choices = c("Yes", "No")),
                    selectInput("questions", "Includes Screening Questions?", choices = c("Yes", "No")),
                    selectInput("model_choice", "Select Model:", choices = c("Random Forest", "XGBoost")),
                    actionButton("predict", "Predict", class = "btn-primary")
                ),
                box(title = "Prediction Results", status = "warning", solidHeader = TRUE, width = 6,
                    plotlyOutput("prob_plot", height = "250px"),
                    verbatimTextOutput("resultText"),
                    uiOutput("recommendationBox")
                )
              ),
              fluidRow(
                box(title = "Model Comparison", status = "info", solidHeader = TRUE, width = 6,
                    plotlyOutput("modelComparisonPlot", height = "300px")
                ),
                box(title = "Enhanced Feature Signals", status = "success", solidHeader = TRUE, width = 6,
                    plotlyOutput("improvedFeatureSignals", height = "300px")
                )
              )
      )
    )
  )
)
# server

server <- function(input, output) {
  observeEvent(input$predict, {
    features <- extract_features(
      input$desc, input$req, input$location, input$salary,
      input$profile, input$logo, input$questions
    )
    model_type <- input$model_choice
    
    if (model_type == "Random Forest") {
      prob_rf <- predict(rf_model, features, type = "prob")[1, "1"]
      fake_prob <- round(prob_rf * 100, 1)
      real_prob <- round((1 - prob_rf) * 100, 1)
    } else {
      prob_xgb <- predict(xgb_model, as.matrix(features))
      fake_prob <- round(prob_xgb * 100, 1)
      real_prob <- round((1 - prob_xgb) * 100, 1)
    }
    
    output$prob_plot <- renderPlotly({
      plot_ly(labels = c("Fake", "Genuine"), values = c(fake_prob, real_prob),
              type = "pie", hole = 0.6,
              marker = list(colors = c("#E74C3C", "#2ECC71")),
              textinfo = "label+percent") %>%
        layout(title = paste("Prediction (", model_type, ")"), showlegend = FALSE)
    })
    
    output$resultText <- renderText({
      if (fake_prob > 50) {
        paste0("\u26A0 This job post is likely FAKE.\nProbability: ", fake_prob, "%")
      } else {
        paste0("\u2705 This job post seems GENUINE.\nProbability: ", real_prob, "%")
      }
    })
    
    output$recommendationBox <- renderUI({
      if (fake_prob > 50) {
        div(class = "alert alert-danger", style = "padding: 12px; font-weight: bold; font-size: 16px;",
            icon("times-circle"), 
            span(" Be cautious. This job may be fake."),
            br(),
            span("⚠ We recommend NOT applying to this job unless further verified."))
      } else {
        div(class = "alert alert-success", style = "padding: 12px; font-weight: bold; font-size: 16px;",
            icon("check-circle"), 
            span(" This job seems genuine."),
            br(),
            span("✅ You may consider applying to this job. Always stay alert to red flags."))
      }
    })
    
    output$modelComparisonPlot <- renderPlotly({
      rf_pred <- predict(rf_model, features, type = "prob")[1, "1"]
      xgb_pred <- predict(xgb_model, as.matrix(features))
      comp_df <- data.frame(Model = c("Random Forest", "XGBoost"),
                            Fake_Probability = c(rf_pred, xgb_pred) * 100)
      plot_ly(comp_df, x = ~Model, y = ~Fake_Probability,
              type = 'bar', marker = list(color = c("#3498DB", "#9B59B6"))) %>%
        layout(title = "Model Fake Probability Comparison",
               yaxis = list(title = "Fake Probability (%)"))
    })
    
    
    output$improvedFeatureSignals <- renderPlotly({
      feature_flags <- features[1, ]
      feature_names <- colnames(feature_flags)
      feature_values <- as.numeric(feature_flags[1, ])
      
      feature_df <- data.frame(
        Feature = feature_names,
        Value = feature_values * 100  
      )
      
      plot_ly(feature_df,
              x = ~Value,
              y = ~Feature,
              type = 'bar',
              orientation = 'h',
              marker = list(color = 'orange')) %>%
        layout(title = "Enhanced Feature Signals",
               xaxis = list(title = "Suspicion Level", range = c(0, 100), ticksuffix = "%"),
               yaxis = list(title = ""),
               margin = list(l = 120))  # More left space for long feature names
    })
  })
}

# Run App
shinyApp(ui = ui, server = server)