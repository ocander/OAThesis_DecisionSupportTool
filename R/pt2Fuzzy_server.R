fuzzyserver <- function(id, og_cols, ID_data, selected_cols, selected_data, userinputs_data) {
  moduleServer(id, function(input, output, session) {
    
    # (most) UI elements --------------------------------------------------------------
    
    ## text saying waiting for variable selection on first tab
    waiting <- reactiveVal("Waiting for variables to be selected in first tab") # placeholder text until columns are selected in first tab
    observeEvent(selected_cols(), { # obs.event makes it so this updates as variables are chosen in pt1
      waiting(paste("")) # make text blank once columns are selected in first tab
    })
    output$waiting <- renderText({
      waiting() # so at first this is the reactiveVal above, but once selected_cols() exists, it takes on a new value because of observeEvent above
    })
    
    ## informational text for selectInputs of vertices and shapes
    output$fuzzyflavortext <- renderUI({
      req(selected_cols())
      fluidRow(HTML(paste0("<b> Inputs for graph shape and vertex values (2 for s- or z-shaped, 4 for n- or u-shaped) (see figure)")) #, and if any thresholds (<x, <=x, >x, and/or >=x) (leave empty if none) </b>"))
      )
    })
    
    ## get min and max values from selected cols
    # for displaying them to user in case it helps with assigning vertex values
    minmax = eventReactive(selected_cols(),{
      map(selected_cols(), function(col) range(selected_data()[[col]], na.rm=TRUE) ) %>%
      set_names(selected_cols())
      })
    
    ## fuzzy membership shape selection options and number(text) inputs, replicated per variable selected above
    output$manualfuz_shapenums <- renderUI({
      req(selected_cols())
      lapply(selected_cols(), function(col) {
        div( # to allow return of both fluidRows
          fluidRow(paste0("Inputs for ", col,
                          " Range is: ", min(selected_data()[[col]], na.rm=TRUE), " to ", max(selected_data()[[col]], na.rm=TRUE))),
          fluidRow(
            column(6, # inputs for shape
                   selectInput(inputId = NS(id, paste0("fmShape_", col)), # because this is for a moduleUI, need to add explicit NS call for the id, from 19.4.3: https://mastering-shiny.org/scaling-modules.html
                               label = "Shape",
                               choices = c("s", "z", "n", "u"),
                               selected = NULL)),
            column(6, # inputs for collecting vertices
                   textInput(inputId = NS(id, paste0("fmNums_", col)),
                             label =  "Vertices",
                             placeholder = "e.g.: -2,5.5,10,12",
                             value = NULL))
            ) # end fluid row
          ) # end div
        }) # end lapply
      }) # end renderUI
    
    ## action button to generate graphs and perform underlying calculations
    output$fuzzygraphs = renderUI({
      req(selected_cols())
      actionButton(NS(id, "fuzzygraphs"), label = "Show/update graphs")
    })
    
    ## collect number inputs per col (i.e. variable/selected criterion). Becomes a list of named lists
    numSplit = eventReactive(
      input$fuzzygraphs,
      map(selected_cols(), function(col) strsplit(input[[paste0("fmNums_", col)]], ",")[[1]]%>% as.numeric()
        )%>%
        set_names(selected_cols()) # to name the collected lists
    )

    ## for display plots, collect the min max of the number inputs, and pad them a bit
    minmax_input = reactive({
      req(numSplit())
      map_df(numSplit(), function(x) { # for x (ie each list) in numSplit, make a dataframe with the following columns:
        data.frame(minin = min(x),
                   maxin = max(x),
                   minbuf = min(x)-((max(x)-min(x))*0.1), # min minus 10% of the range (to get the same amount of padding on upper and lower ends)
                   maxbuf = max(x)+((max(x)-min(x))*0.1), # max plus 10% of the range
                   stepp = (max(x)-min(x))/100)},         # step size to get 100 values for x-axis of display graphs
        .id = "colnames" # adds a columns with the value used for iteration. Here it is the names of the variables (selected criteria) ie colnames
        )%>%
        column_to_rownames(var="colnames") # turn the id column into row names for indexing later on
    })
    
    ## for display plots, now create value sequences from the above
    plotvals = reactive({
      req(minmax_input())
      map(selected_cols(), function(col){
        minni = minmax_input()[col,"minbuf"]
        maxxi = minmax_input()[col,"maxbuf"]
        steppi = minmax_input()[col,"stepp"]
        seq(minni, maxxi, by = steppi)
      })%>%
        set_names(selected_cols())
    })
    
    ## collect the shape inputs per col (variable)
    shapeSplit = eventReactive(
      input$fuzzygraphs,
      map(selected_cols(), function(col) {
        input[[paste0("fmShape_", col)]][[1]]
      })%>%
        set_names(selected_cols())
    )

    ## for display plots, calculate graph input values using user input shape & numbers, and the fuzzy membership functions
    calc <- eventReactive(
      eventExpr = input$fuzzygraphs,
      valueExpr = map(selected_cols(), function(col) {
        req(plotvals())
        req(numSplit())
        req(shapeSplit())
        x = numSplit()[[col]] # double brackets to get the list without it's name
        switch(shapeSplit()[[col]], # relate the letters to functions I made, in the functions.R file
               "u" = inv_trapmf(plotvals()[[col]], x[1], x[2], x[3], x[4]),
               "n" = trapmf(plotvals()[[col]], x[1], x[2], x[3], x[4]),
               "z" = fallmf(plotvals()[[col]], x[1], x[2]),
               "s" = risemf(plotvals()[[col]], x[1], x[2])
               ) # end switch()
        }) %>% # end map
        set_names(selected_cols())
    ) # end eventReactive
    
    ## make multiple display plots
    # from https://www.reddit.com/r/rstats/comments/nwyh3z/how_to_print_multiple_plots_using_plot_function/, not from https://gist.github.com/wch/5436415/)
    output$plotUI <- renderUI({
      req(calc())
      lapply(selected_cols(), function(col) {
        # unique ids per plot, to give each a ui element
        id = NS(id, paste0("plot_", col)) # dynamic names of plots for renderPlot below
        plotOutput(id)

        # render each plot
        output[[id]] = renderPlot({
          plot(plotvals()[[col]], calc()[[col]], type="l", main=id)
        }) # end renderPlot
      })# end lapply
    }) # end renderUI
    
    ## button to apply fuzzy numbers to data
    output$applyfuzzynorm = renderUI({
      req(input$fuzzygraphs)
      actionButton(NS(id, "applyfuzzynorm"), label = "Apply fuzzification to data")
    })

    # fuzzify (standardize) data based on user inputs --------------------------
    data_zeroone <- reactive({
      req(input$applyfuzzynorm)
        req(input$fuzzygraphs, numSplit(), shapeSplit())
        dat <- map(selected_cols(), function(col) {
          x = numSplit()[[col]] # double brackets to get the list without its name
          switch(shapeSplit()[[col]], # relate the letters to fuzzy membership functions found in the functions.R file
                 "u" = inv_trapmf(selected_data()[[col]], x[1], x[2], x[3], x[4]),
                 "n" = trapmf(selected_data()[[col]], x[1], x[2], x[3], x[4]),
                 "z" = fallmf(selected_data()[[col]], x[1], x[2]),
                 "s" = risemf(selected_data()[[col]], x[1], x[2])
          ) # end switch()
        }) %>% # end map
          set_names(paste0("fuzzy_",selected_cols())) %>%
          as.data.frame()
        cbind(dat)
    }) # end reactive
    
    # visuals plus returnables -------------------------------------------------
    
    ## show the data table
    output$fuzzytable <- renderDT({
      req(data_zeroone())
      cbind(ID_data(), selected_data(), data_zeroone())
    })
    
    ## user inputs to save for .txt output in 4th tab
    userinputs_fuzzy <- reactive({
      inputslist <- reactiveValuesToList(input)
      inputslist[{ # curly brackets so each item is computed but the last is returned https://stat.ethz.ch/R-manual/R-devel/library/base/html/Paren.html
        nm <- names(inputslist) # get names of the list items
        suf_pat <- paste0("_(", paste(userinputs_data()[["cols"]], collapse = "|"), ")$") # for grepl. to chose items ending with any of the data-cols items.
        fuzzy_names <- nm[startsWith(nm, "fm") & grepl(suf_pat, nm)]  # both parts of "&" output true/false lists. So it says which items of inputslist to keep (true)
        c("fuzzify", fuzzy_names)
      }] # end subset list
    }) # end reactive selectUserInputs

    
    ## returnables for use in other modules
    list(
      data__zeroone = reactive(data_zeroone()), # return fuzzified (standardized) numbers
      userinputs__fuzzy = reactive(userinputs_fuzzy())
    )
  }) # end moduleServer

} # end fuzzyserver