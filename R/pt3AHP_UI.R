AHPUI <- function(id) {
  sidebarLayout(
    sidebarPanel(
      uiOutput(NS(id, "manualrank")), # selectInputs for each selected column (selected criteria) from 1st tab
      uiOutput(NS(id, "showrank")), # show weighting-rank table
      textOutput(NS(id, "criteria_check")), # print if passes CI CR check (ie are <0.1), otherwise say which check doesn't pass and what the value is
    ), # end sidebarPanel
    
    mainPanel(
      img(src="AHPScale_AHPWRPackage_AdaptedFromSaaty.png",
          height="75%", width="75%",
          align = "center"),
      tableOutput(NS(id,"AHP_table_print"))
    ) # end mainPanel
  ) # end sidebarLayout
}