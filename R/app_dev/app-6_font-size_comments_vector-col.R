#############################################
#                                           #
#         RHANDSONTABLE TESTS               #
#                                           #
#############################################



# Library
library(shiny); library(shinythemes)
library(dplyr); library(stringr)
library(rhandsontable)

#---------------------------------------------------------------------------#

####################################
# User Interface                   #  
####################################

ui <- fluidPage(theme = shinytheme("cerulean"),
                
                
  # App title
  titlePanel("Basic Test"),
  
  
  # Sidebar
  sidebarLayout(position = "right",
                
    sidebarPanel(
      
      # Heading of sidebarPanel
      h3("Pricing Summary"),
      
      # Output: Cost - Sum of costs for sequences
      verbatimTextOutput("cost_sum"),
      
      # Save Button
      actionButton("save", "Save Result")           # Create a function in server for saving the result and the observeEvent()
      
    ), # sidebarPanel
    
    
    # Main Panel
    mainPanel(
      h2("Input Table"),
      helpText("Note: Type vector or double click on cell to see choices."),
      
      # Table with sequence information
      rHandsontableOutput("hot")                    # output variable but also input
    ) # mainPanel
                
  ) # siebarLayout
) # fluidPage


####################################
# Server                           #
####################################

server <- function(input, output) {
  
  # Default table
  df <- data.frame(Name = paste(rep("Seq ",5), 1:5), Sequence = rep("Paste sequence here",5),
                   Vector = rep("Select",5), Length = as.integer(rep(0,5)),
                   Sites = as.integer(rep(0,5)), Cost = rep(0,5), stringsAsFactors = F)     
  colnames(df)[c(4,5)] <- c("Length [bp]", "EcoRV Sites")                                                   
  # Assign table to reactive values to use in reactive environments
  reac_vals <- reactiveValues(table = df)
  
  
  observeEvent(input$hot$changes$changes, {                                                           # If table changes, execute the following.
    #-> Use $changes$changes instead of solely 'input$hot' because the latter triggers itself initially so it runs once. But like this it only runs once a change takes place
    # validate(need(input$hot$changes$changes[[1]][[2]] != 0,""))                                     # Don't execute when only gene name is changed. But I excluded it becaue we need to check sequence name for errors and we got a new validation
    
    # Position of change
    row_ind <- input$hot$changes$changes[[1]][[1]] + 1                                                # Zero indexing in Jawa script of rhandsontables adjusted for R by adding 1
    reac_vals$row_ind <- row_ind
    
    # Re-load the rhandsontable into server session
    new_df <- hot_to_r(input$hot)                                                                     # Others wrapped this inside as.data.frame() but it already is...
    reac_vals$table <- new_df                                                                         # Assign to reactive value to trigger rhandsontable render function. 
    sequence <- new_df$Sequence[row_ind]
    name <- new_df$Name[row_ind]
    
    # Name pre-processing and validation
    validate_name <- unlist(strsplit(x = name, split = NULL))
    if(any(!(validate_name %in% c(letters, LETTERS, 1:9, "-", "_", " ")))){                           # Only accept letters, numbers, hyphen, underscore or spaces
      new_df$Cost[row_ind] <- "Error: Name shoud only containbasic file name synthax"
      reac_vals$table <- new_df
    }
    validate(need(!any(!(validate_name %in% c(letters, LETTERS, 1:9, "-", "_", " "))), ""))           # Validate if we got acceptable name or not
    
    validate(need(new_df$Sequence[row_ind] != "Paste sequence here" &                                 # Validate if Sequence AND Vector are provided for this row
                    new_df$Vector[row_ind] != "Select", ""))
    
    # Sequence pre-processing and validation
    sequence <- toupper(gsub("\\s", "", sequence))                                                    # Exclude spaces
    validate_seq <- unlist(strsplit(x = sequence, split = NULL))                                      # Split into single characters
    len <- length(validate_seq)
    if(any(!(validate_seq %in% c("A","C","G", "T")))){                                                # True if any character is not a nucleobase
      new_df$Cost[row_ind] <- "Error: Input sequence contains non-nucleobase characters"
      new_df$'EcoRV Sites'[row_ind] <- as.integer(0)
      reac_vals$table <- new_df                                                                       
    } else if(len < 50 | len > 2500) {                                                                # Only allow specific length. !!! Change to 50 later
      new_df$Cost[row_ind] <- "Error: Input sequence length must lie between 50 and 2500"
      new_df$'EcoRV Sites'[row_ind] <- as.integer(0)
      reac_vals$table <- new_df
    }
    validate(need(!any(!(validate_seq %in% c("A","C","G", "T"))), ""))                                # Validate if we got a real sequence or not
    validate(need(len >= 10 & len <= 2500, ""))                                                         # Validate sequence length
    
    # Length & EcoRV
    len  <- str_length(sequence); new_df[row_ind, 4] <- len                                           # override previous length but that's no problem
    sites <- str_count(sequence, "GATATC"); new_df[row_ind, 5] <- sites
    
    # Cost and Sum
    if(sites > 0 & sites < 3){
      new_df[row_ind, 6] <- paste(0.1 * len, "€")
    } else {
      new_df[row_ind, 6] <- "Error: No or too many EcoRV sites"
    }
    reac_vals$table <- new_df
    
  }) # observeEvent
  
  
  # Save the table as dataframe
  observeEvent(input$save, {
    write.csv(file = "output/pauls-rhandsontable.csv", x = reac_vals$table, row.names = FALSE)
  })
  
  
  # Output rhandsontable
  output$hot <- renderRHandsontable({
    
    # Error highlighting 
    new_df <- reac_vals$table                                                                       # Rhandsontable is triggered when 
    rows_error <- grep("[[:alpha:]]", new_df$Cost) - 1                                              # row indices for error highlight 'lightcoral'. If it contains text (error message)
    rows_good <- which(new_df$'EcoRV Sites' > 0 & new_df$'EcoRV Sites' < 3) - 1                     # row indices for legitimate highlight 'lightgreen'
    
    # Rhandsontable
    rhandsontable(new_df, rows_error = rows_error, rows_good = rows_good,
                  cols_size = c(0, 2, 3, 4, 5), rowHeaders = F) %>%
      
      # Layout
      # hot_cols(colWidths = c(200, 300, 100, 100, 100, 400)) %>%
      hot_rows(rowHeights = 50) %>%
      
      hot_cols(renderer =                                                                                      # HTML/Java code for highlighting cells
                 "function(instance, td, row, col, prop, value, cellProperties) {
        Handsontable.renderers.NumericRenderer.apply(this, arguments);
        if (instance.params) {
          hrows = instance.params.rows_error
          hrows = hrows instanceof Array ? hrows : [hrows]
          grows = instance.params.rows_good
          grows = grows instanceof Array ? grows : [grows]
          scols = instance.params.cols_size
          scols = scols instanceof Array ? scols : [scols]
        }
        if (instance.params && grows.includes(row)) td.style.color = 'limegreen';
        if (instance.params && hrows.includes(row)) td.style.color = 'red';
        if (instance.params && scols.includes(col)) td.style.fontSize = '20px';
    }") %>%
      
      hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE) %>%                                         # Don't allow user to add or remove rows and columns
      hot_col(c("Length [bp]", "EcoRV Sites", "Cost"), readOnly = TRUE) %>%                                    # Don't allow user input to these columns
      
      hot_col(col = "Vector", type = "dropdown", source = c("Amp", "Cm", "Kan"), allowInvalid = FALSE) %>%     # Drop down menu for vectors. Don't allow any other input
      
      hot_col("Cost", format = "$0,0.00", language = "de-DE") %>%                                              # Format of "Cost" cell. When it's a string it doesn't format it. Good
      
      hot_cell(1, 1, "Give your sequence a name") %>% 
      hot_cell(1, 3, "Double click or type and choose from auto fill")
  }) # renderTable
  
  
  # Costs
  output$cost_sum <- renderText({
    
    # Sum of costs
    new_df <- reac_vals$table
    money_rows <- grep("€", new_df$Cost); moneys <- gsub(" €", "", new_df$Cost[money_rows])                  # Only rows with "€" sign. Remove € to turn it into numeric.
    money_sum <- sum(as.numeric(moneys))
    
    paste("Sum of costs for Seqeunces:", money_sum)
  }) # renderText
}


####################################
# Create the shiny app             #
####################################

shinyApp(ui = ui, server = server)
