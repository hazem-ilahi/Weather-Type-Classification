#Name: Hazem Ilahi
#Matrikelnummer: 22410953


# Setzen des Pfades und Einlesen der Daten

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

library(shiny)
library(bslib)
library(DT)
library(randomForest)
library(plotly)
library(dplyr)

#Datensaetze laden
Daten <- read.csv("weather_classification_data.csv",header=TRUE,sep=",",stringsAsFactors=TRUE)

#Klar spalte namen
names(Daten) <- gsub("\\s+", ".", names(Daten))
names(Daten) <- gsub("[()%]", "", names(Daten))
names(Daten) <- gsub("\\.$", "", names(Daten))
names(Daten) <- gsub("\\.+", ".", names(Daten))



#Metrische Variablen 
for(col in names(Daten)) {
  if(!(col %in% c("Weather.Type", "Cloud.Cover", "Season", "Location"))) {
    numeric_test <- suppressWarnings(as.numeric(as.character(Daten[[col]])))
    if(sum(is.na(numeric_test)) < nrow(Daten) * 0.5) {
      Daten[[col]] <- numeric_test
    }
  }
}

#Nominal Variablen
nominal_var <- c("Weather.Type", "Cloud.Cover", "Season", "Location")
for(var in nominal_var) {
  if(var %in% names(Daten)) {
    Daten[[var]] <-as.factor(Daten[[var]])
  }
}

#Random Forest model trainieren
set.seed(123)
rf_model <- randomForest(Weather.Type ~ ., data = na.omit(Daten), ntree = 300)


# Starten der Shiny-App

library(shiny)

runApp("app.R")

