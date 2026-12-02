################################################################################
# The main R file for the decision support tool, to run the Shiny application
# Version for Olivia Anderson's PhD Thesis, printed Dec 2026
# 
# To run the app, in the upper right, where "run" usually is, press "Run App"
################################################################################


library(shiny)
library(bslib)    # for card() in UI
library(DT)       # for fancier data table
library(tidyverse)
library(AHPWR)    # for analytical hierarchy process weighting
library(leaflet)  # for maps
library(sf)       # for coordinates and mapping
library(mapview)  # for helping download the leaflet map https://stackoverflow.com/questions/44259716/how-to-save-a-leaflet-map-in-shiny
                  # you may also need to install the webshot package for mapview's mapshot function to work


dstApp <- function() {
  
  # Define UI --------------------------------------------------------------------
  ui <- fluidPage(
    tabsetPanel(
      tabPanel("Pt 1. Criteria Selection",                  # Part 1: Upload and select data
               dataUI("data")),
      tabPanel("Pt 2. Criteria Standardization",            # Part 2: Fuzzy classes (criteria standardization intervals and shapes)
               fuzzyUI("fuzzy")),
      tabPanel("Pt 3. Criteria Weighting",                  # Part 3: Assign AHP ranks (criteria weighting-ranks)
               AHPUI("AHP")),
      tabPanel("Pt 4. Criteria Combination & Priority map", # Part 4: Calculate priority values and display map
                mapUI("mapp"))
                ), # close tabset panel
  )# close fluid page
  
  
  # Define server logic -----------------------------
  server <- function(input, output, session) {

    # Part 1: upload and select data
    ds <- dataserver("data")
    # retrievable variables from this: data__up, og__cols, selected__cols, ID__data, selected__data, userinputs__data
    
    
    # Part 2: Fuzzy classes
    fs <- fuzzyserver("fuzzy", ds$og__cols, ds$ID__data, ds$selected__cols, ds$selected__data, ds$userinputs__data)
    # retrievable: userinputs__fuzzy, data__zeroone which is the normalized/fuzzified data with ID column
    
    # Part 3: Assign ranks via AHP
    AHPs <- AHPserver("AHP", ds$selected__cols, ds$userinputs__data)
    # retrievable: userinputs__AHP, AHP__weights which is a dataframe with Variable = c(column names), Priority = calculated priority values
    
    # Part 4: calculate priority and show map
    mapserver("mapp", ds$ID__data, AHPs$AHP__weights, fs$data__zeroone, ds$selected__data, ds$userinputs__data, fs$userinputs__fuzzy, AHPs$userinputs__AHP)
  } # close server function
  
  # Run the application ----------------------------------------------------------
  shinyApp(ui = ui, server = server)
  }

dstApp()
