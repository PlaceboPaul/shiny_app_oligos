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
      
      # Table with sequence information
      rHandsontableOutput("hot"),                    # output variable but also input
      br(),
      hr(),                                          # horizontal line
      actionButton("clear", "Clear Table")
    ) # mainPanel
                
  ) # siebarLayout
) # fluidPage


####################################
# Server                           #
####################################

server <- function(input, output) {
  
  # Default table
  df <- data.frame(Name = paste(rep("Seq ",5), 1:5), Sequence = "Paste sequence here",
                   Vector = "None", Length = as.integer(0),
                   Sites = as.integer(0), Cost = "0", Message = " ", stringsAsFactors = F)     
  colnames(df)[c(4,5)] <- c("Length [bp]", "EcoRV Sites")                                                   
  # Assign table to reactive values to use in reactive environments
  reac_vals <- reactiveValues(table = df, default = df)
  
  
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
    if(any(!(validate_name %in% c(letters, LETTERS, 0:9, "-", "_", " ")))){                           #!!!# Only accept letters, numbers, hyphen, underscore or spaces
      new_df$Message[row_ind] <- "Error: Name shoud only contain basic file name synthax"
      reac_vals$table <- new_df
    }
    validate(need(!any(!(validate_name %in% c(letters, LETTERS, 0:9, "-", "_", " "))), ""))           #!!!# Validate if we got acceptable name or not
    
    validate(need(new_df$Sequence[row_ind] != "Paste sequence here" &                                 # Validate if Sequence AND Vector are provided for this row
                    new_df$Vector[row_ind] != " ", ""))
    
    # Add row if above is occupied
    if(sum(new_df$Sequence != "Paste sequence here") == nrow(new_df) &
       sum(new_df$Vector != " ") == nrow(new_df) &
       nrow(new_df) <= 10){
      new_df <- rbind(new_df, reac_vals$default[1, ])
      new_df$Name[nrow(new_df)] <- paste("Seq", nrow(new_df))
    }
    
    # Sequence pre-processing and validation
    sequence <- toupper(gsub("\\s", "", sequence))                                                    # Exclude spaces
    validate_seq <- unlist(strsplit(x = sequence, split = NULL))                                      # Split into single characters
    len <- length(validate_seq)
    if(any(!(validate_seq %in% c("A","C","G", "T")))){                                                # True if any character is not a nucleobase
      new_df$Message[row_ind] <- "Error: Input sequence contains non-nucleobase characters"
      new_df$'EcoRV Sites'[row_ind] <- as.integer(0)                                                  # reset EcoRV sites and Cost
      new_df$Cost[row_ind] <- 0
      reac_vals$table <- new_df                                                                       
    } else if(len < 50 | len > 2500) {                                                                # Only allow specific length.
      new_df$Message[row_ind] <- "Error: Input sequence length must lie between 50 and 2500"
      new_df$'EcoRV Sites'[row_ind] <- as.integer(0)
      new_df$Cost[row_ind] <- 0
      reac_vals$table <- new_df
    }
    validate(need(!any(!(validate_seq %in% c("A","C","G", "T"))), ""))                                # Validate if we got a real sequence or not
    validate(need(len >= 10 & len <= 2500, ""))                                                         # Validate sequence length
    
    # Length & EcoRV
    len  <- str_length(sequence); new_df[row_ind, 4] <- len                                           # override previous length but that's no problemvvvvvvvv
    sites <- str_count(sequence, "GATATC"); new_df[row_ind, 5] <- sites
    
    # Cost and Sum
    if(sites > 0 & sites < 3){
      new_df$Cost[row_ind] <- 0.1 * len
      new_df$Message[row_ind] <- ""                                                                   #!!!#
    } else {
      new_df$Message[row_ind] <- "Error: No or too many EcoRV sites"
      new_df$Cost[row_ind] <- 0
    }
    reac_vals$table <- new_df
    
  }) # observeEvent
  
  
  # Save the table as dataframe
  observeEvent(input$save, {
    write.csv(file = "pauls-rhandsontable.csv", x = reac_vals$table, row.names = FALSE)
  })
  
  
  # Clear Data Frame
  observeEvent(input$clear, {                                                                       #!!!# Reset table
    reac_vals$table <- reac_vals$default
  })
  
  
  # Output rhandsontable
  output$hot <- renderRHandsontable({
    
    # Error highlighting 
    new_df <- reac_vals$table                                                                       # Rhandsontable is triggered when 
    rows_error <- grep("[[:alpha:]]", new_df$Message) - 1                                           #!!!   # row indices for error highlight 'lightcoral'. If it contains text (error message)
    rows_good <- which(new_df$'EcoRV Sites' > 0 & new_df$'EcoRV Sites' < 3) - 1                     # row indices for legitimate highlight 'lightgreen'
    
    # Rhandsontable
    rhandsontable(new_df, rows_error = rows_error, rows_good = rows_good, rowHeaders = F) %>%
      
      # Layout
      # hot_cols(colWidths = c(200, 300)) %>%
      # hot_rows(rowHeights = 50) %>%
      
      hot_cols(renderer =                                                                                      # HTML/Java code for highlighting cells
                 "function(instance, td, row, col, prop, value, cellProperties) {
        Handsontable.renderers.NumericRenderer.apply(this, arguments);
        if (instance.params) {
          hrows = instance.params.rows_error
          hrows = hrows instanceof Array ? hrows : [hrows]
          grows = instance.params.rows_good
          grows = grows instanceof Array ? grows : [grows]
        }
        if (instance.params && grows.includes(row)) td.style.background = 'lightgreen';
        if (instance.params && hrows.includes(row)) td.style.background = 'lightcoral';
    }") %>%
      
      hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE,) %>%                                         # Don't allow user to add or remove rows and columns
      hot_col(c("Length [bp]", "EcoRV Sites", "Cost"), readOnly = TRUE) %>%                                    # Don't allow user input to these columns
      
      hot_col(col = "Vector", type = "dropdown", source = c("Amp", "Cm", "Kan"), allowInvalid = FALSE) %>%     # Drop down menu for vectors. Don't allow any other input
      # hot_rows(rowHeights = 50) %>%                                                                              #-> dropdown wasn't shown fully because table was too short. Added two more rows so now we see whole menu
      hot_col("Cost", format = "$0,0.00", language = "de-DE")                                                  # Format of "Cost" cell. When it's a string it doesn't format it. Good
    
  }) # renderTable
  
  
  # Costs
  output$cost_sum <- renderText({
    
    # Sum of costs
    new_df <- reac_vals$table                                                                                  
    moneys <- gsub(" €", "", new_df$Cost)                                                                      #!!!# Only rows with "€" sign. Remove € to turn it into numeric.
    money_sum <- sum(as.numeric(moneys))
    
    paste("Sum of costs for Seqeunces:", money_sum)
  }) # renderText
}


####################################
# Create the shiny app             #
####################################

shinyApp(ui = ui, server = server)