dataUI <- function(id){
  tagList(

  # ID column
  selectInput(NS(id, "IDcol"), "Select ID column",
              choices = NULL),
  
  # Selected criteria (columns)
  selectInput(NS(id, "cols"), "Select columns for analysis. Must be numeric or represented numerically",
              choices = NULL, multiple = TRUE),
  
  # Show chosen columns in a data table
  DTOutput(NS(id, "subset_table")),
  )
}