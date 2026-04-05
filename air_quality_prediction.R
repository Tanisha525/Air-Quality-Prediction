# Load required libraries
library(shiny)
library(shinythemes)
library(caret)
library(datasets)
library(ggplot2)
library(DT)

# Prepare dataset
data <- na.omit(airquality)
set.seed(123)
model <- train(Ozone ~ Temp + Wind + Solar.R, data = data, method = "lm")

# Function to classify air quality based on ozone
classify_air_quality <- function(ozone) {
  if (ozone <= 50) {
    return("Good 😊")
  } else if (ozone <= 100) {
    return("Moderate 😐")
  } else {
    return("Poor 😷")
  }
}

# Function to calculate AQI based on ozone (simplified)
calculate_aqi <- function(ozone) {
  if (ozone <= 54) {
    return(list(value = round((ozone / 54) * 50), category = "Good 😊"))
  } else if (ozone <= 70) {
    return(list(value = round(50 + ((ozone - 54) / (70 - 54)) * 50), category = "Moderate 😐"))
  } else if (ozone <= 85) {
    return(list(value = round(100 + ((ozone - 70) / (85 - 70)) * 50), category = "Unhealthy (Sensitive) 😕"))
  } else if (ozone <= 105) {
    return(list(value = round(150 + ((ozone - 85) / (105 - 85)) * 50), category = "Unhealthy 😷"))
  } else if (ozone <= 200) {
    return(list(value = round(200 + ((ozone - 105) / (200 - 105)) * 100), category = "Very Unhealthy 😫"))
  } else {
    return(list(value = 301, category = "Hazardous ☠️"))
  }
}

# UI
ui <- fluidPage(
  theme = shinytheme("flatly"),
  titlePanel("🌍 Air Quality Predictor (Ozone & AQI)"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Set Weather Conditions"),
      sliderInput("Temp", "Temperature (°F)", 
                  min = min(data$Temp), max = max(data$Temp), value = median(data$Temp)),
      sliderInput("Wind", "Wind (mph)", 
                  min = min(data$Wind), max = max(data$Wind), value = median(data$Wind)),
      sliderInput("Solar", "Solar Radiation", 
                  min = min(data$Solar.R), max = max(data$Solar.R), value = median(data$Solar.R)),
      actionButton("predictBtn", "Predict Ozone", class = "btn-primary"),
      br(), br(),
      h5("Prediction History")
    ),
    
    mainPanel(
      h3("🔍 Prediction Result"),
      verbatimTextOutput("ozone"),
      h4("🏷️ Air Quality Category"),
      verbatimTextOutput("air_quality"),
      h4("📈 AQI Level"),
      verbatimTextOutput("aqi_level"),
      hr(),
      h4("📊 Predicted vs Actual (Training Data)"),
      plotOutput("modelPlot"),
      hr(),
      DTOutput("historyTable")
    )
  )
)

# Server
server <- function(input, output, session) {
  # Store history of predictions
  history <- reactiveVal(data.frame(
    Temp = numeric(), Wind = numeric(), Solar.R = numeric(),
    Predicted_Ozone = numeric(), AQI = numeric(), AQI_Category = character(), Air_Quality = character()
  ))
  
  # Store last prediction
  lastPrediction <- reactiveVal(NULL)
  
  # React to prediction
  observeEvent(input$predictBtn, {
    newdata <- data.frame(Temp = input$Temp, Wind = input$Wind, Solar.R = input$Solar)
    ozone_pred <- round(predict(model, newdata), 2)
    
    # Handle invalid predictions
    if (ozone_pred < 0 || is.na(ozone_pred) || is.infinite(ozone_pred)) {
      ozone_pred <- 0
      quality <- "⚠️ Invalid input or unexpected weather conditions."
      aqi_info <- list(value = NA, category = "N/A")
      lastPrediction(NULL)
    } else {
      quality <- classify_air_quality(ozone_pred)
      aqi_info <- calculate_aqi(ozone_pred)
      lastPrediction(data.frame(Temp = input$Temp, Ozone = ozone_pred))
    }
    
    # Update prediction history
    hist <- history()
    hist <- rbind(hist, data.frame(
      Temp = input$Temp, Wind = input$Wind, Solar.R = input$Solar,
      Predicted_Ozone = ozone_pred,
      AQI = aqi_info$value, AQI_Category = aqi_info$category,
      Air_Quality = quality
    ))
    history(hist)
    
    # Outputs
    output$ozone <- renderText({
      if (ozone_pred == 0 && grepl("Invalid", quality)) {
        "⚠️ Prediction Error: Ozone level is not predictable with the given conditions."
      } else {
        paste("Predicted Ozone Level:", ozone_pred)
      }
    })
    
    output$air_quality <- renderText({
      paste("Air Quality:", quality)
    })
    
    output$aqi_level <- renderText({
      paste("AQI:", aqi_info$value, "-", aqi_info$category)
    })
  })
  
  # Render prediction history table
  output$historyTable <- renderDT({
    datatable(history(), options = list(pageLength = 5))
  })
  
  # Model scatter plot with red dot
  output$modelPlot <- renderPlot({
    p <- ggplot(data, aes(x = Temp, y = Ozone, color = Wind)) +
      geom_point() +
      geom_smooth(method = "lm", se = FALSE, color = "blue") +
      labs(title = "Training Data: Ozone vs Temp", x = "Temperature (°F)", y = "Ozone Level") +
      theme_minimal()
    
    pred <- lastPrediction()
    if (!is.null(pred)) {
      p <- p + geom_point(data = pred, aes(x = Temp, y = Ozone), color = "red", size = 4)
    }
    p
  })
}

# Run the app
shinyApp(ui = ui, server = server)
