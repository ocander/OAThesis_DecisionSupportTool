AHPserver <- function(id, selected_cols, userinputs_data) {
  moduleServer(id, function(input, output, session) {
    
    # UI elements --------------------------------------------------------------
    ## placeholder waiting for variables in 2st tab to be chosen
    printselcol <- reactiveVal("Waiting for variables to be selected in first tab") # 'placeholder text until columns are selected in first tab

    observeEvent(selected_cols(), {
      printselcol(paste(""))
    })

    output$printselcol <- renderText({
      printselcol()
    })
    
    ## create select input per selected criteria from 1st tab (updating placeholder selectInput above)
    output$manualrank <- renderUI({ 
      req(selected_cols())
      #req(input$rank == TRUE)
      lapply(selected_cols(), function(col) {
        selectInput(inputId = NS(id, paste0("rank_", col)), # because this is for a moduleUI, need to add explicit NS call for the id, from 19.4.3 https://mastering-shiny.org/scaling-modules.html
                    label = paste("Rank for", col),
                     choices = seq(1,9),
                     selected = 1)

      }) # end lapply
    }) # end renderUI
    
    ## button for showing calculated rank values
    output$showrank = renderUI({
      req(!is.na(selected_cols()))
      actionButton(NS(id, "showrank"), "Show calculated ranks")
      })
    
    # calculations -------------------------------------------------------------
    
    ## collect input values
    rankstring = eventReactive(
      input$showrank, # when button is pressed
      map(selected_cols(), function(col) {
        input[[paste0("rank_", col)]][[1]]%>%as.numeric() # we want the first list (letter, # etc), and keep only the first item in the list (letter)
      })%>%
        set_names(selected_cols())
    )
    
    AHP_criteria = reactive({
      req(rankstring())
      matrix_ahp(names(rankstring()),unname(unlist(rankstring())))
    })

    ## check CI (consistency index) and CR (consistency ratio)
    AHP_CI = reactive({
      req(AHP_criteria)
      CI(AHP_criteria())
      }) # if is <0.1  it's good
    
    AHP_CR = reactive({
      req(AHP_criteria)
      CR(AHP_criteria())
      }) # if is <0.1  it's good
    
    output$criteria_check <- renderText({ # if CI and CR are <0.1 (limit mentioned in AHPWR package)
      req(AHP_CR())
      req(AHP_CI())
      if (AHP_CI() <0.1 & AHP_CR() <0.1){paste0("CI and CR checks passed. Values both below 0.1 at:", round(AHP_CI(), 4), " ", round(AHP_CR(), 4))
        } else if (AHP_CI() >=0.1 & AHP_CR() <0.1) {paste0("WARNING: CI is above 0.1: ", round(AHP_CI(), 4), ". CR passed. Please reassess ranks before proceeding")
        } else if (AHP_CI() <0.1 & AHP_CR() >=0.1) {paste0("WARNING: CI passed but CR is above 0.1: ", round(AHP_CR(), 4), "Please reassess ranks before proceeding")
        } else if (AHP_CI() <=0.1 & AHP_CR() >=0.1) {paste0("WARNING: CI and CR are above 0.1: ", round(AHP_CI(), 4), " ", round(AHP_CR(), 4), " Please reassess ranks before proceeding")}
    })

    ## calculate AHP weights from user ranks
    AHP_table <- reactive({
      req(AHP_criteria())
      tabela_holistica(AHP_criteria()) %>% # calculate the weight matrix from the rankings, then clean it up:
        mutate_if(is.numeric, round, digits=2) %>% # round numbers to 2 decimals
        subset(select= -CR) %>% # remove CR columns (no longer needed after above check)
        column_to_rownames("...1") # adjust column names to make sense
    })
    
    # visuals plus returnables -------------------------------------------------
    
    ## print table
    output$AHP_table_print <- renderTable({
      AHP_table()
    }, rownames = TRUE)
    
    ## pull AHP weights ('priority' row) to use in later modules
    AHP_weights <- reactive({
      AHP_table()["priority",]
    })
    
    ## user inputs to save for .txt output in 4th tab
    userinputs_AHP <- reactive({
      inputslist <- reactiveValuesToList(input)
      inputslist[{ # curly brackets so each item is computed but the last is returned https://stat.ethz.ch/R-manual/R-devel/library/base/html/Paren.html
        nm <- names(inputslist) # get names of the list items
        suf_pat <- paste0("_(", paste(userinputs_data()[["cols"]], collapse = "|"), ")$") # for grepl. to chose items ending with any of the data-cols items.
        nm[startsWith(nm, "rank") & grepl(suf_pat, nm)] # both parts of "&" output true/false lists. So it says which items of inputslist to keep (true)
      }] # end subset list
    }) # end reactive selectUserInputs
    
    ## returnables for use in other modules
    list(
      AHP__weights = reactive(AHP_weights()),
      userinputs__AHP = reactive(userinputs_AHP())
    )

  }) # end moduleserver
} # end server function