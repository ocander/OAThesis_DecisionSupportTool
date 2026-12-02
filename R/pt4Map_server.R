mapserver <- function(id, ID_data, AHP_weights, data_zeroone, selected_data, userinputs_data, userinputs_fuzzy, userinputs_AHP) { # id, ID_data, NE_data, AHP_weights, data_zeroone, selected_data
  moduleServer(id, function(input, output, session) {
    
    # UI elements -------------------------------------------------------

    waiting <- reactiveVal("Waiting for variables to be selected in first tab") # placeholder text until columns are selected in first tab
    observeEvent(selected_data(), { # obs.event makes it so this updates as variables are chosen in pt1
      waiting(paste("")) # make text blank once columns are selected in first tab
    })
    output$waiting <- renderText({
      waiting() # so at first it is the reactiveVal above, but once selected_cols() exists, it takes on a new value because of observeEvent
    })
    
    ## slider for priority range
    output$priority_range <- renderUI({
      req(priority_df())
      sliderInput(NS(id, "pfilter"), label= "Priority range of:",
                  min=0, max=1, step=0.1, value=c(0,1))
    })
    
    ## show/update map & table
    output$renderUI_update_map <- renderUI({
      req(priority_df())
      actionButton(NS(id, "update_map"), label = "Show/update map and table")
    })
    
    ## download button - map
    output$renderUI_DownloadMap <- renderUI({
      req(priority_df())
      downloadButton(NS(id, "DownloadMap"),
                     label = "Download Map - takes several seconds after button press to register")
    })
    
    ## download button - user inputs
    output$renderUI_DownloadUserInputs <- renderUI({
      req(priority_df())
      downloadButton(NS(id, "DownloadUserInputs"),
                     label = "Download relevant tool inputs as .txt file to recreate what you did")
    })
    
    ## download button - table
    output$renderUI_DownloadTable <- renderUI({
      req(priority_df())
      downloadButton(NS(id, "DownloadTable"),
                     label = "Download Table")
    })
    
    # calculate priority -------------------------------------------------------
    priority_df <- reactive({
      req(AHP_weights(), data_zeroone())
      data_zeroone() %>% 
        mutate(
          across(everything(), ~ .x * AHP_weights()[[sub("fuzzy_", "", cur_column())]] # cur_column stands in for the current column, and from it, remove the fuzzy prefix in the AHP table, so it can match to the base name
                 ))%>%
        rename_with(~sub("fuzzy", "weighted", .x)) %>% # rename columns by replacing 'fuzzy' with 'weighted'. the tilde ~and .x are a simplified way to indicate function(x) and x
        mutate(priority = rowSums(across(starts_with("weighted")), na.rm = TRUE))%>% # make the priority column by adding the weighted columns
        relocate(priority) # make priority column come first
      }) # end reactive
    
    # map prep and creation ----------------------------------------------------
    
    ## dataframe of relevant data
    maptable <- eventReactive(
      input$update_map, {
        req(input$pfilter, ID_data(), priority_df(), data_zeroone(), selected_data())
        cbind(ID_data(), priority_df(), data_zeroone(), selected_data())%>%
          filter(priority>=input$pfilter[1]&priority<=input$pfilter[2])%>%
          st_transform('+proj=longlat +datum=WGS84')%>% # to plot better in leaflet
          st_zm(drop = TRUE, what = "ZM") # to ensure plotting works: in case there is a Z dimension, drop it.
      })

    ## colors for ditch segments
    gradientFunction <- colorNumeric("RdYlBu", 0:1)
    
    ## read in krycklan boundaries
    krycklanB <- krycklan_bounds%>%
      st_transform('+proj=longlat +datum=WGS84')%>% # to plot better in leaflet
      st_zm(drop = TRUE, what = "ZM") # to ensure plotting works: in case there is a Z dimension, drop it.
    
    ## read in Krycklan channel map
    krycklanC <- krycklan_channels%>%
      st_transform('+proj=longlat +datum=WGS84')%>% # to plot better in leaflet
      st_zm(drop = TRUE, what = "ZM") # to ensure plotting works: in case there is a Z dimension, drop it.
    
    ## map creation
    # following https://stackoverflow.com/questions/44259716/how-to-save-a-leaflet-map-in-shiny
    
    # create reactive for leaflet
    foundational.map <- reactive({
      req(maptable())
      leaflet()%>%
        addPolygons(data=krycklanB, color="black", fillColor = "#828282") %>%
        addPolylines(data = krycklanC, color="#ADADAD", opacity = 1, weight = 0.5) %>%
        addPolylines(data = maptable(),
                         color=~gradientFunction(priority), opacity = 1, weight = 2) %>%
        addLegend("bottomleft", pal = gradientFunction, values = 0:1,
                  title = "Priority",
                  opacity = 1
                  ) %>%
        addProviderTiles(providers$Esri.WorldGrayCanvas)
    }) # end reactive for leaflet foundation map
    
    # render the map to visualizing in the shiny app
    output$map <- renderLeaflet({
      req(foundational.map())
      foundational.map()
    })
    
    # save the user's version of the map, for image download later on
    user.created.map <- reactive({
      foundational.map() %>%
        setView( lng = input$map_center$lng
                 ,  lat = input$map_center$lat
                 , zoom = input$map_zoom)
    })
    
    # provide the download for the map
    output$DownloadMap <- downloadHandler(
      filename = paste("DitchPriorityMap_", Sys.Date(), ".png", sep = ""),
      content = function(file) {
        mapshot(x = user.created.map()
                 , file = file
                 , cliprect = "viewport" # the clipping rectangle matches the height & width from the viewing port (user's map zoom)
                 , selfcontained = FALSE
        ) # end mapshot
      }) # end map downloadhandler
    
    # table --------------------------------------------------------------------
    
    output$priority_table <- renderDT({
      req(maptable())
      maptable()
    })
    
    # provide the download for the table
    output$DownloadTable <- downloadHandler(
      filename = paste("DitchPriorityTable_", Sys.Date(), ".csv", sep = ""),
      content = function(file){write.csv2(maptable(), file=file)}
    )
    
    # output of user inputs -----------------------------------------------------
    userinputs_compiled <- reactive({
      inputslist <- reactiveValuesToList(input)
      userinputs_map <- inputslist["pfilter"]
      c(userinputs_data(), userinputs_map, userinputs_fuzzy(), userinputs_AHP())
    })
    
    # provide the download of user inputs
    output$DownloadUserInputs <- downloadHandler(
      filename = paste("DitchPriority_UserInputs_", Sys.Date(), ".txt", sep = ""),
      content = function(file) {
        totxt <- map2_chr(names(userinputs_compiled()), userinputs_compiled(),
                          ~ paste(.x, paste(.y, collapse = ", "), sep = ": ")) # ~ and . are shorthand for making a function
        writeLines(totxt, file)
      })

  }) # end moduleserver

} # end mapserver