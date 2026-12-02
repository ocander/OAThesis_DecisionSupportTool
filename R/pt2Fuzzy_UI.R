fuzzyUI<- function(id){
  sidebarLayout(
    
    sidebarPanel(
      textOutput(NS(id, "waiting")), 
      uiOutput(NS(id, "fuzzyflavortext")),
      fluidRow(
        uiOutput(NS(id, "manualfuz_shapenums"))),
      uiOutput(NS(id, "fuzzygraphs")),
      uiOutput(NS(id, "applyfuzzynorm"))
    ), # end sidebarPanel
    
    mainPanel(
      img(src="FuzzyMembershipOptions.png",
          height="75%", width="75%", align = "center"),
      uiOutput(NS(id, "plotUI")),
      DTOutput(NS(id, "fuzzytable"))
    ) # end main panel

  ) # end sidebarLayout

}
