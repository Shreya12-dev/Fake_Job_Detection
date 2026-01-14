#install.packages(c("tidyverse", "ggplot2", "skimr","DataExplorer", "gridExtra", "wordcloud", "tm", "Amelia", "RColorBrewer"))
#install.packages("dplyr")
#install.packages("moments") 
install.packages("stringr") 
library(stringr)
library(moments)
install.packages("randomForest")
library(randomForest)
library(dplyr)
library(tidyverse)
library(ggplot2)
library(skimr)
library(DataExplorer)
library(gridExtra)
library(tm)
library(Amelia)
library(RColorBrewer)
install.packages("tibble")  
library(tibble)
install.packages("shinythemes")  
library(shinythemes)
install.packages("readr")
library(readr) 
install.packages("caret")
library(caret) 



df <-read.csv("C://Users//Admin//Downloads//modified_fake_job_postings (3).csv", stringsAsFactors = FALSE)

# --- Basic Dataset Information ---
cat("\n📌 Number of Rows:", nrow(df))
cat("\n📌 Number of Columns:", ncol(df))
cat("\n📌 Column Names:\n")
print(colnames(df))
str(df)
glimpse(df)
summary(df)
skim(df)


# ---------------------------------------
# Handling Missing Values
# ---------------------------------------
df <- df %>%
  mutate(across(everything(), ~ifelse(. %in% c("", " ", "NA"), NA, .))) %>%
  # For numeric columns, impute with median
  mutate(across(where(is.numeric), ~ifelse(is.na(.), median(., na.rm = TRUE), .))) %>%
  # For categorical columns, impute with mode
  mutate(across(where(is.character), ~ifelse(is.na(.), names(which.max(table(.))), .)))

# Count total missing values
total_missing <- sum(is.na(df))
cat("\n📌 Total Missing Values in Dataset:", total_missing)
View(total_missing)

# Count missing values per column
missing_data <- colSums(is.na(df))
missing_data <- missing_data[missing_data > 0]  
cat("\n📌 Missing Values Per Column:\n")
print(missing_data)

# Visualizing Missing Data
missmap(df, main = "Missing Data Heatmap", col = c("yellow", "black"), legend = TRUE)

# ---------------------------------------
# Checking for Duplicates
# ---------------------------------------
num_duplicates <- nrow(df) - nrow(distinct(df))
cat("\n📌 Number of Duplicate Rows:", num_duplicates)

# ---------------------------------------
# Unique Value Counts
# ---------------------------------------
cat("\n📌 Unique Values Count Per Column:\n")
unique_counts <- sapply(df, function(x) length(unique(x)))
print(unique_counts)



# ---------------------------------------
# Data Visualizations
# ---------------------------------------

# ---  Visualizing Categorical Features Individually ---

# Plot 1: Remote vs On-Site Jobs
ggplot(df, aes(x=as.factor(telecommuting), fill=as.factor(telecommuting))) + 
  geom_bar() + 
  ggtitle("Remote vs On-Site Jobs") + 
  theme_minimal() + 
  labs(x="Telecommuting", y="Count")

# Plot 2: Company Logo Presence
ggplot(df, aes(x=as.factor(has_company_logo), fill=as.factor(has_company_logo))) + 
  geom_bar() + 
  ggtitle("Company Logo Presence") + 
  theme_minimal() + 
  labs(x="Has Company Logo", y="Count")

# Plot 3: Screening Questions Availability
ggplot(df, aes(x=as.factor(has_questions), fill=as.factor(has_questions))) + 
  geom_bar() + 
  ggtitle("Screening Questions Availability") + 
  theme_minimal() + 
  labs(x="Has Screening Questions", y="Count")


# ---  Pie Chart for Employment Type ---


if ("employment_type" %in% colnames(df)) {
  emp_type_counts <- df %>%
    group_by(employment_type) %>%
    summarise(count = n()) %>%
    arrange(desc(count)) %>%
    mutate(percentage = count / sum(count) * 100) 
  
  ggplot(emp_type_counts, aes(x = "", y = count, fill = employment_type)) +
    geom_bar(stat = "identity", width = 1, color = "black") +  
    coord_polar("y", start = 0) +
    theme_minimal() +
    ggtitle("Distribution of Employment Type") +
    labs(fill = "Employment Type") +
    theme(
      axis.title.x = element_blank(),
      axis.title.y = element_blank(),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      plot.title = element_text(hjust = 0.5, face = "bold")  
    ) +
    geom_text(aes(label = paste0(round(percentage, 1), "%")), 
              position = position_stack(vjust = 0.5), 
              size = 4, color = "black") +  
    scale_fill_brewer(palette = "Set2")  
}


# ---  Visualizing Job Titles (Top 20) ---
df_clean <- df %>% filter(!is.na(title))


top_titles <- df_clean %>%
  count(title, sort = TRUE) %>%
  top_n(20, n)


ggplot(top_titles, aes(x=reorder(title, n), y=n, fill=n)) +
  geom_bar(stat="identity") +
  coord_flip() +
  theme_minimal() +
  ggtitle("Top 20 Job Titles (Without NA)") +
  xlab("Job Title") +
  ylab("Count") +
  scale_fill_gradient(low="black", high="blue")



# ---------------------------------------
# industy wise job distribution
if ("industry" %in% colnames(df)) {
  top_industries <- df %>% count(industry, sort = TRUE) %>% head(15)
  
  ggplot(top_industries, aes(x=reorder(industry, n), y=n, fill=n)) +
    geom_bar(stat="identity") +
    coord_flip() +
    theme_minimal() +
    ggtitle("Top 15 Industries with Most Job Postings")
}

# ---------------------------------------
# Outlier Detection using IQR
# ---------------------------------------
detect_outliers <- function(column) {
  column <- column[!is.na(column)]  # Remove NA values
  Q1 <- quantile(column, 0.25, na.rm=TRUE)  # First quartile
  Q3 <- quantile(column, 0.75, na.rm=TRUE)  # Third quartile
  IQR <- Q3 - Q1  # Interquartile Range
  
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  
  outliers <- column[column < lower_bound | column > upper_bound]
  return(outliers)
}

# Check outliers in salary columns
outliers_min_salary <- detect_outliers(df$min_salary)
outliers_max_salary <- detect_outliers(df$max_salary)

cat("\n📌 Outliers in Min Salary:", length(outliers_min_salary))
print(outliers_min_salary)

cat("\n📌 Outliers in Max Salary:", length(outliers_max_salary))
print(outliers_max_salary)



# ---------------------------------------
# Boxplot to Visualize Outliers
# ---------------------------------------
ggplot(df, aes(y=min_salary)) +
  geom_boxplot(fill="blue", alpha=0.5, outlier.colour="red", outlier.shape=8) +
  ggtitle("Outliers in Minimum Salary") +
  theme_minimal()

ggplot(df, aes(y=max_salary)) +
  geom_boxplot(fill="red", alpha=0.5, outlier.colour="red", outlier.shape=8) +
  ggtitle("Outliers in Maximum Salary") +
  theme_minimal()

# ---------------------------------------
# Correlation Matrix for Numerical Features
# ---------------------------------------
numeric_df <- df %>% select_if(is.numeric)
if (ncol(numeric_df) > 1) {
  correlation_matrix <- cor(numeric_df, use="complete.obs")
  cat("\n📌 Correlation Matrix:\n")
  print(correlation_matrix)
}

# -----skewnesss-----


numeric_df <- df %>% select_if(is.numeric)


for (col in colnames(numeric_df)) {
  cat("\n🔹 Checking Skewness for:", col, "\n")
  
}
  

  skew_value <- skewness(numeric_df[[col]], na.rm = TRUE)
  
 
  skew_type <- ifelse(skew_value > 0.5, "Right-Skewed",
                      ifelse(skew_value < -0.5, "Left-Skewed", "Symmetric"))
  
  cat("📌 Skewness Value:", round(skew_value, 3), "\n")
  cat("📌 Distribution Type:", skew_type, "\n")
  
  
 
  write.csv(df, "modified_fake_job_postings_with_na.csv", row.names=FALSE)
  
# ****** Feature Engineering*******
   # ************************** Title ***********************************
 
  
  # Define suspicious keywords
  suspicious_titles <- c("Easy Money", "Earn ₹5000/day", "Work from Home", 
                         "No Experience Needed", "Instant Income", "Make Money Fast")
  
  # Ensure column names are clean and in lowercase
  colnames(df) <- trimws(colnames(df))  # Remove spaces
  colnames(df) <- gsub("[^[:alnum:]_]", "", colnames(df))  # Remove special characters
  colnames(df) <- tolower(colnames(df))  # Convert to lowercase
  
  # Ensure the title column exists and is character type
  if ("title" %in% colnames(df)) {
    df$title <- trimws(as.character(df$title))  # Remove extra spaces & convert to character
    
    # Add 'suspicious_title' column (1 = Suspicious, 0 = Not Suspicious)
    df <- df %>%
      mutate(suspicious_title = ifelse(str_detect(tolower(title), paste0("\\b(", paste(tolower(suspicious_titles), collapse = "|"), ")\\b")), 1, 0))
    
    print("Suspicious title column added successfully!")
  } else {
    print("Column 'title' not found in the dataset.")
  }
  
  # Display the first 10 rows of title and suspicious_title columns
  print(df %>% select(title, suspicious_title) %>% head(10))
  
  # Debugging: Check if any row is marked suspicious
  print(df %>% filter(suspicious_title == 1))
  sum(df$suspicious_title)  # Number of suspicious job titles
  write.csv(df, "updated_dataset.csv", row.names = FALSE)
  
  
  
  # **************************salary**********************************
  
  # Define suspicious salary patterns
  suspicious_salary_patterns <- c(
    "Negotiable", "Depends on experience", "Not disclosed", "Unspecified"
  )
  
  # Ensure salary_range column exists
  if ("salary_range" %in% colnames(df)) {
    df <- df %>%
      mutate(
        salary_numeric = suppressWarnings(as.numeric(gsub("[^0-9-]", "", salary_range))), # Keep hyphen for ranges
        suspicious_salary = case_when(
          is.na(salary_range) | salary_range == "" ~ 1,  # If missing, mark as suspicious
          str_detect(salary_range, paste(suspicious_salary_patterns, collapse = "|")) ~ 1,  # Suspicious phrases
          str_detect(salary_range, "-") ~ 0,  # Salary in range format (e.g., "5000-10000")
          !is.na(salary_numeric) & (salary_numeric < 5000 | salary_numeric > 10000000) ~ 1,  # Too low or too high
          TRUE ~ 0  # Otherwise, not suspicious
        )
      ) %>%
      select(-salary_numeric)  # Remove temporary numeric column
  } else {
    print("Column 'salary_range' not found in the dataset.")
  }
  
  # Print first 10 rows to check
  print(df %>% select(salary_range, suspicious_salary) %>% head(10))
  print(df %>% count(suspicious_salary))
  write.csv(df, "updated_dataset.csv", row.names = FALSE)
  
  # **************************company profile**********************************
  # Define suspicious patterns for company profiles
  suspicious_company_patterns <- c(
    "scam", "fraud", "fake", "no experience needed", "quick money", "earn fast"
  )
  
  # Ensure company_profile column exists
  if ("company_profile" %in% colnames(df)) {
    df <- df %>%
      mutate(
        suspicious_company = ifelse(
          is.na(company_profile) | company_profile == "",  # Missing profile
          1,
          ifelse(
            nchar(company_profile) < 20 |  # Too short
              str_detect(company_profile, paste(suspicious_company_patterns, collapse = "|")),  # Suspicious words
            1, 0
          )
        )
      )
  } else {
    print("Column 'company_profile' not found in the dataset.")
  }
  
  # Count suspicious and non-suspicious company profiles
  print(df %>% count(suspicious_company))
  write.csv(df, "updated_dataset.csv", row.names = FALSE)
  
  # *****************UI*******************
  library(shiny)
  
  library(shinythemes)
  library(randomForest)
  library(tm)
  
  # Load trained model (if already trained, otherwise we train it below)
  train_model <- function() {
    # Dummy dataset for training
    df <- data.frame(
      title = c("Software Engineer", "HR Manager", "Marketing Lead", "Fake Job", "Suspicious Role"),
      company_profile = c("Tech company", "HR firm", "Marketing agency", "No details", "Vague info"),
      salary_range = c(60000, 50000, 55000, 0, 1000000),
      target = as.factor(c("real", "real", "real", "fake", "fake"))
    )
    
    # Train model
    rf_model <- randomForest(target ~ title + company_profile + salary_range, data = df, ntree = 100)
    return(rf_model)
  }
  
  
  # Preprocess text function
  preprocess_text <- function(text) {
    text <- tolower(text)
    text <- removePunctuation(text)
    text <- removeWords(text, stopwords("en"))
    text <- stripWhitespace(text)
    return(text)
  }
  
  # Load model
  rf_model <- train_model()
  
  # Define UI
  ui <- fluidPage(
    theme = shinytheme("flatly"),
    titlePanel(tags$h2("🎯 Fake Job Detector", style = "color: #2C3E50; font-weight: bold;")),
    
    sidebarLayout(
      sidebarPanel(
        tags$h4("🔍 Enter Job Details"),
        textInput("title", "Job Title", ""),
        textInput("company_profile", "Company Profile", ""),
        numericInput("salary_range", "Salary Range", value = 0, min = 0),
        actionButton("predict", "Detect Fake Job", class = "btn btn-danger btn-lg"),
        br(), br(),
        tags$p("Enter a job listing and check if it's real or fake.", style = "color: #7F8C8D; font-size: 14px;")
      ),
      
      mainPanel(
        tags$h3("Prediction Result:"),
        verbatimTextOutput("prediction_result")
      )
    )
  )
  
  # Define Server
  server <- function(input, output) {
    observeEvent(input$predict, {
      # Get user input
      job_title <- preprocess_text(input$title)
      company_profile <- preprocess_text(input$company_profile)
      salary_range <- input$salary_range
      
      # Convert to data frame
      new_data <- data.frame(
        title = job_title,
        company_profile = company_profile,
        salary_range = salary_range
      )
      
      # Predict
      prediction <- predict(rf_model, new_data)
      
      # Show result
      output$prediction_result <- renderText({
        if (prediction == "fake") {
          return("🚨 This job posting is likely FAKE!")
        } else {
          return("✅ This job posting seems REAL.")
        }
      })
    })
  }
  
  # Run the app
  shinyApp(ui, server)

    
  