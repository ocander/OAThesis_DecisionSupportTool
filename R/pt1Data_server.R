dataserver <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # Read uploaded file
    data_up <- reactive({
      data_shp
    })
    
    # Make vector of column names:
    og_cols <- reactive ({
      req(data_up())
      names(data_up())
    })
    
    
    # Select inputs for UI -----------------------------------------------------
    
    ## selectInput for ID column based on list of file headers
    observeEvent(data_up(), {
      updateSelectInput(session, "IDcol",
                        choices = names(data_up()),
                        selected = character(0))
    })
    
    ## selectInput for selected criteria based on file headers
    observeEvent(data_up(), {
      updateSelectInput(session, "cols",
                        choices = names(data_up()),
                        selected = NULL)
    })
    
    ## selected columns from the data set based on the selectInput list - keep order of original data set
    selected_cols <- reactive({
      req(input$cols)
      og_cols()[og_cols() %in% input$cols]
    })
    
    
    # Pull data of selected columns for use in the next modules ----------------
    
    ## ID column
    ID_data <- reactive({
      req(input$IDcol)
      data_up()[, input$IDcol, drop = FALSE]
    })

    
    ## selected columns
    selected_data <- reactive({
      req(selected_cols())
      data_up()[, selected_cols(), drop = FALSE]%>%
        as_tibble()%>%
        select(-c("geometry"))
    })
    
    
    # Visuals plus returnables -------------------------------------------------
    
    ## show the selected columns in a table
    output$subset_table <- renderDT({
      cbind(ID_data(), selected_data())
    })
    
    ## user inputs to save for .txt output in 4th tab
    userinputs_data <- reactive({
      inputslist <- reactiveValuesToList(input)
      inputslist["cols"]
    })
    
    ## returnables for use in other modules
    list(
      data__up = reactive(data_up()), # original input data
      og__cols = reactive(og_cols()), # original data columns, for preserving column order of original data set
      ID__data = reactive(ID_data()), # selected ID column
      selected__data = reactive(selected_data()), # data from the selected columns
      selected__cols = reactive(selected_cols()), # the selected columns
      userinputs__data = reactive(userinputs_data()) # relevant user inputs from this tab
    )
  }) # end moduleserver

} # end dataserver