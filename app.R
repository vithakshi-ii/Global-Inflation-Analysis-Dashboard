9# 1. LIBRARIES 
library(shiny)
library(tidyverse)
library(plotly)
library(shinythemes)
library(ggplot2)

# 2. DATA PREPARATION & EDA 
# Loading the dataset
raw_data <- read.csv("inflation.csv", skip = 4)

# Data Cleaning
colnames(raw_data)[1:4] <- c("Country","CountryCode","Indicator","IndicatorCode")
target_countries <- c("Sri Lanka","India","United States","United Kingdom","Japan")

# Transforming data to Long format
app_data <- raw_data %>%
  filter(Country %in% target_countries) %>%
  pivot_longer(cols = starts_with("X"), names_to = "Year", values_to = "Inflation") %>%
  mutate(Year = as.numeric(gsub("X", "", Year))) %>%
  filter(Year >= 2000 & Year <= 2024) %>%
  drop_na(Inflation)

# 3. USER INTERFACE (UI)
ui <- fluidPage(
  theme = shinytheme("flatly"), 
  titlePanel("Global Inflation Analysis Dashboard (2000-2024)"),
  
  sidebarLayout(
    sidebarPanel(
      helpText("Select options to update the charts below."),
      selectInput("countryInput", "Select Countries:", 
                  choices = unique(app_data$Country), 
                  selected = c("Sri Lanka", "India"), multiple = TRUE),
      sliderInput("yearInput", "Select Year Range:", 
                  min = 2000, max = 2024, value = c(2010, 2023), sep = "")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Trend Line", plotlyOutput("linePlot")),
        tabPanel("Yearly Bar Chart", plotlyOutput("barPlot")),
        tabPanel("Statistical Box Plot", plotlyOutput("boxPlot"))
      )
    )
  )
)

# 4. SERVER LOGIC
server <- function(input, output) {
  
  filtered_df <- reactive({
    app_data %>%
      filter(Country %in% input$countryInput,
             Year >= input$yearInput[1] & Year <= input$yearInput[2])
  })
  
  # Visualization 1: Line Chart
  output$linePlot <- renderPlotly({
    p1 <- ggplot(filtered_df(), aes(x = Year, y = Inflation, color = Country)) +
      geom_line(size = 1) + geom_point() + theme_minimal() +
      labs(title = "Inflation Trends Over Time", y = "Inflation Rate (%)")
    ggplotly(p1)
  })
  
  # Visualization 2: Bar Chart
  output$barPlot <- renderPlotly({
    p2 <- ggplot(filtered_df(), aes(x = factor(Year), y = Inflation, fill = Country)) +
      geom_bar(stat = "identity", position = "dodge") + theme_minimal() +
      theme(axis.text.x = element_text(angle = 45)) +
      labs(title = "Year-on-Year Inflation Comparison", x = "Year")
    ggplotly(p2)
  })
  
  # Visualization 3: Box Plot
  output$boxPlot <- renderPlotly({
    p3 <- ggplot(filtered_df(), aes(x = Country, y = Inflation, fill = Country)) +
      geom_boxplot() + theme_minimal() +
      labs(title = "Inflation Distribution Across Countries", y = "CPI (%)")
    ggplotly(p3)
  })
}

# 5. RUN APP
shinyApp(ui = ui, server = server)
























