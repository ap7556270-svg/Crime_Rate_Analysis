# Interactive Crime Rate Analysis Dashboard

library(shiny)
library(dplyr)
library(ggplot2)
library(DT)
library(readr)
setwd("D:/R_Project/Crime_Rate_Analysis")

# Load cleaned data
crime_data <- read_csv("data/processed/cleaned_crime_data.csv")

# Clean column names if not already clean
library(janitor)
crime_data <- janitor::clean_names(crime_data)

# Convert key fields
crime_data$crime_domain <- as.factor(crime_data$crime_domain)
crime_data$victim_gender <- as.factor(crime_data$victim_gender)

# Define UI
ui <- fluidPage(
  titlePanel("🧭 Crime Rate Analysis Dashboard (India)"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("city", "Select City:",
                  choices = c("All", sort(unique(crime_data$city))),
                  selected = "All"),
      
      selectInput("crime_domain","Select Crime Domain:",
                  choices = c("All", levels(crime_data$crime_domain)),
                  selected = "All"),
      
      selectInput("gender", "Select Victim Gender:",
                  choices = c("All", levels(crime_data$victim_gender)),
                  selected = "All"),
      
      br(),
      actionButton("reset", "🔄 Reset Filters"),
      width = 3
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Overview",
                 fluidRow(
                   column(6, plotOutput("crime_by_city")),
                   column(6, plotOutput("crime_by_domain"))
                 ),
                 fluidRow(
                   column(6, plotOutput("gender_dist")),
                   column(6, plotOutput("police_vs_age"))
                 )
        ),
        tabPanel("Cluster Summary", DTOutput("cluster_table")),
        tabPanel("Data Table", DTOutput("crime_table"))
      )
    )
  )
)

# Define Server Logic
server <- function(input, output, session) {
  
  # Reactive filtered data
  filtered_data <- reactive({
    df <- crime_data
    if (input$city != "All") df <- df %>% filter(city == input$city)
    if (input$crime_domain != "All") df <- df %>% filter(crime_domain == input$crime_domain)
    if (input$gender != "All") df <- df %>% filter(victim_gender == input$gender)
    df
  })
  
  observeEvent(input$reset, {
    updateSelectInput(session, "city", selected = "All")
    updateSelectInput(session, "crime_domain", selected = "All")
    updateSelectInput(session, "gender", selected = "All")
  })
  
  # --- Plots ---
  output$crime_by_city <- renderPlot({
    df <- crime_data
    
    # Apply filters except city
    if (input$crime_domain != "All") df <- df %>% filter(crime_domain == input$crime_domain)
    if (input$gender != "All") df <- df %>% filter(victim_gender == input$gender)
    
    # Summarise top 10 cities
    df_summary <- df %>%
      group_by(city) %>%
      summarise(total_crimes = n(), .groups = "drop") %>%
      arrange(desc(total_crimes)) %>%
      head(10)
    
    # Handle case where no data found
    if (nrow(df_summary) == 0) {
      ggplot() +
        annotate("text", x = 0.5, y = 0.5, label = "No data available for selected filters",
                 size = 5, color = "red", hjust = 0.5) +
        theme_void()
    } else {
      ggplot(df_summary, aes(x = reorder(city, total_crimes), y = total_crimes, fill = city)) +
        geom_col(show.legend = FALSE) +
        coord_flip() +
        labs(title = "Top 10 Cities by Crime Count", x = "City", y = "Crime Count") +
        theme_minimal()
    }
  })
  
  output$crime_by_domain <- renderPlot({
    df <- crime_data
    
    # apply filters except crime_domain
    if (input$city != "All") df <- df %>% filter(city == input$city)
    if (input$gender != "All") df <- df %>% filter(victim_gender == input$gender)
    
    df_summary <- df %>%
      group_by(crime_domain) %>%
      summarise(total = n(), .groups = "drop") %>%
      arrange(desc(total))
    
    ggplot(df_summary, aes(x = reorder(crime_domain, total), y = total, fill = crime_domain)) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      labs(title = "Crimes by Domain (contextual)", x = "Crime Domain", y = "Count") +
      theme_minimal()
  })
  
  output$gender_dist <- renderPlot({
    df <- crime_data
    
    # apply filters except gender
    if (input$city != "All") df <- df %>% filter(city == input$city)
    if (input$crime_domain != "All") df <- df %>% filter(crime_domain == input$crime_domain)
    
    df_summary <- df %>%
      group_by(victim_gender) %>%
      summarise(total = n(), .groups = "drop")
    
    ggplot(df_summary, aes(x = victim_gender, y = total, fill = victim_gender)) +
      geom_col(show.legend = FALSE) +
      labs(title = "Victim Gender Distribution (contextual)", x = "Gender", y = "Count") +
      theme_minimal()
  })
  
  # --- Data Tables ---
  output$crime_table <- renderDT({
    datatable(filtered_data(), options = list(pageLength = 10))
  })
  
  output$police_vs_age <- renderPlot({
    df <- filtered_data()
    
    # If no data available for selected filters, show message
    if (nrow(df) == 0) {
      ggplot() +
        annotate("text", x = 0.5, y = 0.5,
                 label = "No data available for selected filters",
                 color = "red", size = 5, hjust = 0.5) +
        theme_void()
    } else {
      ggplot(df, aes(x = victim_age, y = police_deployed)) +
        geom_point(alpha = 0.4, color = "steelblue") +
        geom_smooth(method = "lm", se = FALSE, color = "darkred", linewidth = 1) +
        labs(title = "Police Deployed vs Victim Age",
             x = "Victim Age",
             y = "Police Deployed") +
        theme_minimal(base_size = 13)
    }
  })
  
  # --- Cluster summary (precomputed) ---
  cluster_data <- crime_data %>%
    group_by(city) %>%
    summarise(
      avg_age = mean(victim_age, na.rm = TRUE),
      avg_police = mean(police_deployed, na.rm = TRUE),
      total_crimes = n()
    )
  
  output$cluster_table <- renderDT({
    datatable(cluster_data, options = list(pageLength = 10))
  })
}

# Run app
shinyApp(ui, server)
