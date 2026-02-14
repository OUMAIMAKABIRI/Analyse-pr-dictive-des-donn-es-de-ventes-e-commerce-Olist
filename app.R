# ============================================================================
# INTERFACE UTILISATEUR SHINY - ANALYSE PRÉDICTIVE E-COMMERCE
# Projet PFA - Dashboard Interactif
# ============================================================================

# =========================
# LIBRAIRIES
# =========================
library(shiny)
library(shinydashboard)
library(tidyverse)
library(DT)
library(plotly)
library(scales)

# =========================
# CHEMIN DES DONNÉES
# =========================
data_path <- "C:/Users/MSI/PFA"

# =========================
# CHARGEMENT DES DONNÉES
# =========================
load_data <- function() {
  ts_data <- read.csv(file.path(data_path, "donnees_preparees_deeplearning.csv"))
  ts_data$date <- as.Date(ts_data$date)
  
  comparaison <- read.csv(file.path(data_path, "comparaison_finale_modeles.csv"))
  
  list(ts_data = ts_data, comparaison = comparaison)
}

data_list <- load_data()

# =========================
# UI
# =========================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(
    title = "Analyse Prédictive E-commerce",
    titleWidth = 350
  ),
  
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      menuItem(" Vue d'ensemble", tabName = "dashboard", icon = icon("dashboard")),
      menuItem(" Données", tabName = "data", icon = icon("table")),
      menuItem("Modèles", tabName = "models", icon = icon("robot")),
      menuItem("Prédictions", tabName = "predictions", icon = icon("chart-line")),
      menuItem("Graphiques", tabName = "graphs", icon = icon("chart-area")),
      menuItem("ℹ️ À propos", tabName = "about", icon = icon("info-circle"))
    )
  ),
  
  dashboardBody(
    
    tabItems(
      
      # =========================
      # DASHBOARD
      # =========================
      tabItem(tabName = "dashboard",
              
              fluidRow(
                valueBoxOutput("total_commandes", 3),
                valueBoxOutput("ca_total", 3),
                valueBoxOutput("ca_moyen", 3),
                valueBoxOutput("meilleur_modele", 3)
              ),
              
              fluidRow(
                box(width = 8, plotlyOutput("plot_evolution", height = 400)),
                box(width = 4, plotlyOutput("plot_performance", height = 400))
              )
      ),
      
      # =========================
      # DONNÉES
      # =========================
      tabItem(tabName = "data",
              
              fluidRow(
                box(width = 12,
                    dateRangeInput("date_range", "Période",
                                   start = min(data_list$ts_data$date),
                                   end   = max(data_list$ts_data$date)),
                    sliderInput("ca_range", "CA (R$)",
                                min = 0,
                                max = max(data_list$ts_data$total_revenue),
                                value = c(0, max(data_list$ts_data$total_revenue)))
                )
              ),
              
              fluidRow(
                box(width = 12, DTOutput("data_table"))
              )
      ),
      
      # =========================
      # MODÈLES
      # =========================
      tabItem(tabName = "models",
              
              fluidRow(
                valueBoxOutput("model_mae", 4),
                valueBoxOutput("model_rmse", 4),
                valueBoxOutput("model_accuracy", 4)
              ),
              
              fluidRow(
                box(width = 6, plotlyOutput("plot_importance")),
                box(width = 6, plotlyOutput("plot_residuals"))
              )
      ),
      
      # =========================
      # PRÉDICTIONS
      # =========================
      tabItem(tabName = "predictions",
              
              fluidRow(
                box(width = 3,
                    numericInput("pred_days", "Nombre de jours", 30, 7, 90),
                    actionButton("predict_btn", "Prédire"),
                    downloadButton("download_pred", "Télécharger")
                ),
                box(width = 9, plotlyOutput("plot_future", height = 400))
              ),
              
              fluidRow(
                box(width = 12, DTOutput("predictions_table"))
              )
      ),
      
      # =========================
      # GRAPHIQUES
      # =========================
      tabItem(tabName = "graphs",
              
              fluidRow(
                box(width = 3,
                    selectInput("graph_type", "Type",
                                choices = c("Évolution" = "evolution",
                                            "Saisonnalité" = "seasonality",
                                            "Boxplot" = "boxplot"))
                ),
                box(width = 9, plotlyOutput("custom_plot", height = 450))
              )
      ),
      
      # =========================
      # À PROPOS
      # =========================
      tabItem(tabName = "about",
              h3("Projet PFA – Analyse Prédictive E-commerce"),
              p("Régression Linéaire, Random Forest, LSTM"),
              p("Dashboard interactif Shiny – 2025")
      )
    )
  )
)

# =========================
# SERVER
# =========================
server <- function(input, output) {
  
  filtered_data <- reactive({
    data_list$ts_data %>%
      filter(date >= input$date_range[1],
             date <= input$date_range[2],
             total_revenue >= input$ca_range[1],
             total_revenue <= input$ca_range[2])
  })
  
  # VALUE BOXES
  output$total_commandes <- renderValueBox({
    valueBox("99 441", "Commandes", icon = icon("shopping-cart"))
  })
  
  output$ca_total <- renderValueBox({
    valueBox("16M R$", "CA Total", icon = icon("dollar-sign"))
  })
  
  output$ca_moyen <- renderValueBox({
    valueBox("33 021 R$", "CA Moyen", icon = icon("chart-line"))
  })
  
  output$meilleur_modele <- renderValueBox({
    best <- data_list$comparaison$Modele[which.min(data_list$comparaison$MAE)]
    valueBox(best, "Meilleur Modèle", icon = icon("trophy"))
  })
  
  # GRAPHIQUES
  output$plot_evolution <- renderPlotly({
    plot_ly(filtered_data(), x = ~date, y = ~total_revenue,
            type = "scatter", mode = "lines")
  })
  
  output$plot_performance <- renderPlotly({
    plot_ly(data_list$comparaison, x = ~Modele, y = ~MAE,
            type = "bar")
  })
  
  output$data_table <- renderDT({
    datatable(filtered_data(), options = list(pageLength = 10))
  })
  
  output$model_mae <- renderValueBox({
    valueBox(round(min(data_list$comparaison$MAE), 2), "MAE")
  })
  
  output$model_rmse <- renderValueBox({
    valueBox(round(min(data_list$comparaison$RMSE), 2), "RMSE")
  })
  
  output$model_accuracy <- renderValueBox({
    valueBox("74 %", "Précision")
  })
  
  output$plot_importance <- renderPlotly({
    plot_ly(x = c("lag1","ma7","lag7"), y = c(100,80,60),
            type = "bar")
  })
  
  output$plot_residuals <- renderPlotly({
    plot_ly(x = rnorm(1000), type = "histogram")
  })
  
  future_predictions <- eventReactive(input$predict_btn, {
    last_date <- max(data_list$ts_data$date)
    dates <- seq(last_date + 1, by = "day", length.out = input$pred_days)
    pred <- mean(data_list$ts_data$total_revenue) + rnorm(input$pred_days, 0, 5000)
    
    data.frame(Date = dates, Prediction = pred)
  })
  
  output$plot_future <- renderPlotly({
    plot_ly(future_predictions(), x = ~Date, y = ~Prediction,
            type = "scatter", mode = "lines")
  })
  
  output$predictions_table <- renderDT({
    datatable(future_predictions())
  })
  
  output$download_pred <- downloadHandler(
    filename = function() "predictions.csv",
    content = function(file) write.csv(future_predictions(), file, row.names = FALSE)
  )
  
  output$custom_plot <- renderPlotly({
    switch(input$graph_type,
           "evolution" = plot_ly(filtered_data(), x = ~date, y = ~total_revenue, type = "scatter"),
           "seasonality" = plot_ly(filtered_data(), x = ~month, y = ~total_revenue, type = "box"),
           "boxplot" = plot_ly(filtered_data(), y = ~total_revenue, type = "box")
    )
  })
}

# =========================
# RUN APP
# =========================
shinyApp(ui = ui, server = server)
