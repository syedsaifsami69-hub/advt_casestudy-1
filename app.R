library(shiny)
library(shinydashboard)
library(ggplot2)
library(plotly)
library(dplyr)
library(scales)

data <- read.csv("C:/Users/imcal/Downloads/telecom_customer_churn.csv")

colnames(data) <- make.names(colnames(data))
data <- na.omit(data)

data <- data %>% sample_n(min(3000, nrow(data)))

data <- data %>%
  mutate(
    Churn = factor(ifelse(Customer.Status == "Churned", "Yes", "No"), levels = c("No", "Yes")),
    Gender = as.factor(Gender),
    Internet.Service = as.factor(Internet.Service),
    Contract = as.factor(Contract),
    Total.Charges = as.numeric(as.character(Total.Charges)),
    Monthly.Charge = as.numeric(as.character(Monthly.Charge))
  )

ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "Telecom Churn Analytics", titleWidth = 300),
  
  dashboardSidebar(
    width = 300,
    
    sidebarMenu(
      menuItem("Dashboard", tabName = "dash", icon = icon("dashboard")),
      menuItem("Advanced Analysis", tabName = "analysis", icon = icon("chart-line"))
    ),
    
    br(),
    
    selectInput("gender", "Gender:",
                choices = c("All", levels(data$Gender))),
    
    selectInput("internet", "Internet Service:",
                choices = c("All", levels(data$Internet.Service))),
    
    selectInput("groupVar", "Drill-down Variable:",
                choices = c("Gender", "Internet.Service", "Contract")),
    
    sliderInput("tenure", "Tenure Range:",
                min = min(data$Tenure.in.Months),
                max = max(data$Tenure.in.Months),
                value = c(min(data$Tenure.in.Months), max(data$Tenure.in.Months)))
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .small-box { border-radius: 10px; }
        .box { border-radius: 10px; box-shadow: 0 4px 10px rgba(0,0,0,0.05); }
      "))
    ),
    
    tabItems(
      
      tabItem(tabName = "dash",
              
              fluidRow(
                valueBoxOutput("customers", width = 3),
                valueBoxOutput("churn", width = 3),
                valueBoxOutput("revenue", width = 3),
                valueBoxOutput("avgMonthly", width = 3)
              ),
              
              fluidRow(
                box(plotlyOutput("churnPlot"), width = 4, title = "Churn Distribution"),
                box(plotlyOutput("servicePlot"), width = 4, title = "Churn by Internet"),
                box(plotlyOutput("contractPlot"), width = 4, title = "Churn by Contract")
              )
      ),
      
      tabItem(tabName = "analysis",
              
              fluidRow(
                box(plotlyOutput("timeSeriesPlot"), width = 6, title = "Churn Trend"),
                box(plotlyOutput("distPlot"), width = 6, title = "Monthly Charges")
              ),
              
              fluidRow(
                box(plotlyOutput("scatterPlot"), width = 6, title = "Revenue Relationship"),
                box(plotlyOutput("drillPlot"), width = 6, title = "Drill-down Analysis")
              )
      )
    )
  )
)

server <- function(input, output) {
  
  filtered_data <- reactive({
    df <- data
    
    if (input$gender != "All") {
      df <- df %>% filter(Gender == input$gender)
    }
    
    if (input$internet != "All") {
      df <- df %>% filter(Internet.Service == input$internet)
    }
    
    df %>% filter(
      Tenure.in.Months >= input$tenure[1] &
        Tenure.in.Months <= input$tenure[2]
    )
  })
  
  output$customers <- renderValueBox({
    valueBox(
      format(nrow(filtered_data()), big.mark = ","),
      "Customers",
      icon = icon("users"),
      color = "light-blue"
    )
  })
  
  output$churn <- renderValueBox({
    churn_rate <- mean(filtered_data()$Churn == "Yes", na.rm = TRUE) * 100
    
    valueBox(
      paste0(round(churn_rate, 1), "%"),
      "Churn Rate",
      icon = icon("user-times"),
      color = "red"
    )
  })
  
  output$revenue <- renderValueBox({
    valueBox(
      dollar(sum(filtered_data()$Total.Charges, na.rm = TRUE)),
      "Revenue",
      icon = icon("wallet"),
      color = "green"
    )
  })
  
  output$avgMonthly <- renderValueBox({
    valueBox(
      round(mean(filtered_data()$Monthly.Charge, na.rm = TRUE), 2),
      "Avg Monthly",
      icon = icon("chart-line"),
      color = "purple"
    )
  })
  
  output$churnPlot <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x = Churn, fill = Churn)) +
      geom_bar() +
      scale_fill_manual(values = c("No" = "#2ca02c", "Yes" = "#d62728")) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$servicePlot <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x = Internet.Service, fill = Churn)) +
      geom_bar(position = "dodge") +
      scale_fill_manual(values = c("No" = "#2ca02c", "Yes" = "#d62728")) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$contractPlot <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x = Contract, fill = Churn)) +
      geom_bar(position = "dodge") +
      scale_fill_manual(values = c("No" = "#2ca02c", "Yes" = "#d62728")) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$timeSeriesPlot <- renderPlotly({
    df <- filtered_data() %>%
      group_by(Tenure.in.Months) %>%
      summarise(ChurnRate = mean(Churn == "Yes") * 100)
    
    p <- ggplot(df, aes(x = Tenure.in.Months, y = ChurnRate)) +
      geom_line(color = "#0073b7") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$distPlot <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x = Monthly.Charge, fill = Churn)) +
      geom_histogram(bins = 30, alpha = 0.6) +
      scale_fill_manual(values = c("No" = "#2ca02c", "Yes" = "#d62728")) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$scatterPlot <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x = Monthly.Charge, y = Total.Charges, color = Churn)) +
      geom_point(alpha = 0.5) +
      scale_color_manual(values = c("No" = "#2ca02c", "Yes" = "#d62728")) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$drillPlot <- renderPlotly({
    var <- input$groupVar
    
    p <- ggplot(filtered_data(), aes_string(x = var, fill = "Churn")) +
      geom_bar(position = "dodge") +
      theme_minimal()
    
    ggplotly(p)
  })
}

shinyApp(ui, server)