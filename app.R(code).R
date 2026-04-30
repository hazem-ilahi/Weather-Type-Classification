# app.R
ui <- page_sidebar(
  title = "Weather Type Classification",
  sidebar = sidebar(
    width = 200,
    numericInput("temperature", "Temperature", value = 15),
    sliderInput("humidity", "Humidity", min = 20, max = 110, value = 40),
    sliderInput("percipitation", "Precipitation", min = 0, max = 110, value = 30),
    selectInput("cloud_cover", "Cloud Cover", choices = levels(Daten$Cloud.Cover)),
    numericInput("wind_speed", "Wind Speed", value = 20),
    sliderInput("pressure", "Pressure", min = 800, max = 1200, value = 1000),
    numericInput("visibility", "Visibility", value = 5),
    numericInput("uv_index", "UV Index", value = 5),
    selectInput("season", "Season", choices = levels(Daten$Season)),
    selectInput("location", "Location", choices = levels(Daten$Location)),
    hr(),
    actionButton("predict_btn", "Berechnen", class = "btn-primary")
  ),
  mainPanel(
    width = 300,
    card(
      card_header("ZielVariable: Vorhersage Ergebnis"),
      h2(textOutput("prediction_text")),
      plotOutput("prob_plot")
    ),
    
    br(),
    card(
      card_header("Einflussvariablen"),
      uiOutput("temp_warning"),
      h2(textOutput("Temperature")),
      plotOutput("tem_plot"),
      h2(textOutput("Humidity")),
      plotOutput("hum_plot"),
      h2(textOutput("Percipitation")),
      plotOutput("precip_plot"),
      h2(textOutput("Cloud Cover")),
      plotOutput("cloud_cover_plot")
    ),
    
    
  )
  
)

#Grafische Darstellung von Variablen
server <- function(input, output) {
  
  prediction_res <- eventReactive(input$predict_btn, {
    # Dieser Block hat den Fehler verursacht. Jetzt sind alle Namen sicher gemappt.
    new_data <- data.frame(
      Temperature = input$temperature,
      Humidity = input$humidity,
      Wind.Speed = input$wind_speed,
      Precipitation. = input$percipitation,
      Cloud.Cover = factor(input$cloud_cover, levels = levels(Daten$Cloud.Cover)),
      Atmospheric.Pressure = input$pressure,
      UV.Index = input$uv_index,
      Season = factor(input$season, levels = levels(Daten$Season)),
      Visibility.km = input$visibility,
      Location = factor(input$location, levels = levels(Daten$Location))
    )
    
    list(
      class = predict(rf_model, new_data),
      probs = predict(rf_model, new_data, type = "prob")
    )
  })
  

     
  output$prediction_text <- renderText({
    req(prediction_res())
    paste("Ergebnis:", prediction_res()$class)
  })
  
  #Textout fur die Temperature Grenze
  output$temp_warning <- renderUI({
    if(input$temperature > 70) {
      h4("Achtung: Temperaturen uber 70 Grad sind auf der Erde toedlich und physikalish sinnlos!",
         style = "color: red; fond-weight: bond")
    } else if (input$temperature < - 50) {
      h4("Achtung: Temperaturen unter -50 Grad sind auf der Erde toedlich und physikalish sinnlos!",
         style = "color: blue; fond-weight: bond")
    }
    
  })
  
  #balkendiagramm darstellen: Zielvariable
  output$prob_plot <- renderPlot({
    req(prediction_res())
    # Nutze as.numeric() um sicherzugehen
    probs <- prediction_res()$probs
    barplot(as.matrix(probs), 
            main = "Wahrscheinlichkeiten pro Wettertyp", 
            col = "steelblue", 
            las = 1)
  })
  
  #Temperature grafisch darstellen.
  output$tem_plot <- renderPlot({
    
    req(input$temperature)
    par(
      mar = c(5, 6, 4, 2)
    )
    
    boxplot(
      Daten$Temperature,
      horizontal = TRUE,
      col = "lightblue",
      main = "Temperature",
      xlab = "Temperature(*C)",
      cex.lab = 1.1,
      cex.main = 1.2
    )
    
    abline(
      v = input$temperature,
      col = "blue",
      lwd = 3,
      lty = 2
    )
  })
  
  #Humidity grafische Darstellung (Histogram)
  output$hum_plot <- renderPlot({
  
  req(input$humidity)
    
  hist(
    Daten$Humidity,
    breaks = 20,
    col = 'skyblue',
    main = "Humidity Distribution",
    xlab = "Humidity(%)"
  )
  })
  
  #Percipitation: grafische Darstellung(Boxplot)
  output$precip_plot <- renderPlot({
    req(input$percipitation)
    
    par(
      mar = c(5, 6, 4, 2)
    )
    
    boxplot(
      Daten$Precipitation.,
      horizontal = TRUE,
      col = "lightblue",
      main = "Percipitation",
      xlab = "Percipitation",
      cex.lab = 1.1,
      cex.main = 1.2
    )
    
    abline(
      v = input$percipitation,
      col = "blue",
      lwd = 3,
      lty = 2
    )
  })
  
  #cloud cover: grafische darstellung (Balkendiagramm)
  output$cloud_cover_plot <- renderPlot({
    req(Daten$Cloud.Cover)
    # Nutze as.numeric() um sicherzugehen
    barplot(table(Daten$Cloud.Cover),
            ylab = "Frequency",
            main = "Cloud Cover", 
            col = "lightblue", 
            las = 1)
  })
  
  
}

shinyApp(ui, server)









