mapUI <- function(id) {
  tagList(
    
    textOutput(NS(id, "waiting")),
    
    # slider input for what priority range to show
    uiOutput(NS(id, "priority_range")),
   
    # update map button
    uiOutput(NS(id, "renderUI_update_map"), label = "Show/update map and table"),
    
    # show the map, table, and download buttons
    card(leafletOutput(NS(id, "map")),
         uiOutput(NS(id, "renderUI_DownloadMap"))),
    uiOutput(NS(id, "renderUI_DownloadUserInputs")),
    card(uiOutput(NS(id, "renderUI_DownloadTable")),
         DTOutput(NS(id, "priority_table")))
    
  ) # end tagList
}