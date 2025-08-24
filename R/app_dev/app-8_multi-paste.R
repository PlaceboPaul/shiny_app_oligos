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
      actionButton("save", "Save Result")
      
    ), # sidebarPanel
    
    
    # Main Panel
    mainPanel(
      h2("Input Table"),
      
      # Table with sequence information
      rHandsontableOutput("hot"),                    # output variable but also input
      br(),
      hr(),                                          # horizontal line
      actionButton("clear", "Clear Table")           # output variable but also input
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
                   Sites = as.integer(0), Cost = 0, Message = " ", stringsAsFactors = F)     
  colnames(df)[c(4,5)] <- c("Length [bp]", "EcoRV Sites")                                                   
  # Assign table to reactive values to use in reactive environments
  reac_vals <- reactiveValues(table = df, default = df)
  
  
  observeEvent(input$hot$changes$changes, {                                                           # If table changes, execute the following.
    
    # Position of change
    changes <- input$hot$changes$changes
    row_indices <- c()
    for(i in 1:length(changes)) {
      row_indices[i] <- changes[[i]][[1]] + 1                                                         # Zero indexing in Java script of rhandsontables adjusted for R by adding 1
    }
    row_indices <- unique(row_indices)                                                
    
    # Re-load the rhandsontable into server session
    new_df <- hot_to_r(input$hot)                                                                     # Others wrapped this inside as.data.frame() but it already is...

    # Iterate over every changed row
    for(row_ind in row_indices) {                                                                     
      #Name and Sequence
      sequence <- gsub("\\s", "", new_df$Sequence[row_ind])                                           # Spaces shouldn't count for length and should not cause line break
      name <- new_df$Name[row_ind]
      
      # Name pre-processing and validation
      validate_name <- unlist(strsplit(x = name, split = NULL))
      if(any(!(validate_name %in% c(letters, LETTERS, 0:9, "-", "_", " ")))){                         # Only accept letters, numbers, hyphen, underscore or spaces
        new_df$Message[row_ind] <- "Error: Name shoud only contain basic file name synthax"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)                                                # reset EcoRV sites and Cost
        new_df$Cost[row_ind] <- 0
      } else if(row_ind %in% which(duplicated(new_df$Name))) {                                        # if this row contains a duplicate, error message
        new_df$Message[row_ind] <- "Error: Name already used. Choose different one"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)                                                # reset EcoRV sites and Cost
        new_df$Cost[row_ind] <- 0
      }
      
      # Sequence pre-processing and validation
      if(sequence == "Pastesequencehere") next                                                        # Skip to next row if no sequence was pasted
      new_df$Sequence[row_ind] <- gsub("-", "**hyphen**", sequence)                                   # remove hyphen because they cause line break but mark them
      validate_seq <- unlist(strsplit(x = toupper(sequence), split = NULL))                           # Split into single characters
      len <- length(validate_seq); new_df$'Length [bp]'[row_ind] <- len                               # Depict length, no matter if valid sequence or not.
      
      if(any(!(validate_name %in% c(letters, LETTERS, 0:9, "-", "_", " ")))) next                     # skip if name not acceptable
      if(row_ind %in% which(duplicated(new_df$Name))) next                                            # skip if duplicated name is present
      
      if(any(!(validate_seq %in% c("A","C","G", "T")))){                                              # True if any character is not a nucleobase
        new_df$Message[row_ind] <- "Error: Input sequence contains non-nucleobase characters"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)                                                # reset EcoRV sites and Cost
        new_df$Cost[row_ind] <- 0
        next                                                                                          # skip to next row                                                            
      } else if(len < 50 | len > 2500) {                                                              # Only allow specific length.
        new_df$Message[row_ind] <- "Error: Input sequence length must lie between 50 and 2500"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)
        new_df$Cost[row_ind] <- 0
        next
      }
      
      # EcoRV
      sites <- str_count(sequence, "GATATC"); new_df$'EcoRV Sites'[row_ind] <- sites
      
      # Cost and Sum
      if(sites > 0 & sites < 3){
        new_df$Cost[row_ind] <- 0.1 * len
        new_df$Message[row_ind] <- ""                                                                   
      } else {
        new_df$Message[row_ind] <- "Error: No or too many EcoRV sites"
        new_df$Cost[row_ind] <- 0
      }
      
    } # row_indices for loop
    
    # Save result of row iteration
    reac_vals$table <- new_df
    
  }) # observeEvent
  
  
  # Save the table as dataframe
  observeEvent(input$save, {
    write.csv(file = "pauls-rhandsontable.csv", x = reac_vals$table, row.names = FALSE)             # create an output folder
  }) # observeEvent(save)
  
  
  # Clear Data Frame
  observeEvent(input$clear, {                                                                       # Reset table
    reac_vals$table <- reac_vals$default
  }) # observeEvent(clear)
  
  
  # Output rhandsontable
  output$hot <- renderRHandsontable({
    
    # Error highlighting 
    new_df <- reac_vals$table                                                                       # Rhandsontable is triggered when 
    rows_error <- grep("[[:alpha:]]", new_df$Message) - 1                                           # row indices for error highlighting.
    rows_good <- which(new_df$'EcoRV Sites' > 0 & new_df$'EcoRV Sites' < 3) - 1                     # row indices for legitimate highlight 
    
    
    # Rhandsontable
    rhandsontable(new_df, rows_error = rows_error, rows_good = rows_good, rowHeaders = F) %>%
      
      # Layout
      hot_cols(colWidths = c(200, 300, 50, 50, 50, 50, 300)) %>%
      hot_rows(rowHeights = 30) %>%
      
      hot_cols(renderer =                                                                                      # HTML/Java code for highlighting cells
                 "function(instance, td, row, col, prop, value, cellProperties) {
        Handsontable.renderers.NumericRenderer.apply(this, arguments);
        if (instance.params) {
          hrows = instance.params.rows_error
          hrows = hrows instanceof Array ? hrows : [hrows]
          grows = instance.params.rows_good
          grows = grows instanceof Array ? grows : [grows]
        }
        if (instance.params && grows.includes(row)) td.style.color = 'blue';
        if (instance.params && hrows.includes(row)) td.style.color = 'red';
    }") %>%
      
      hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE) %>%                                         # Don't allow user to add or remove rows and columns
      hot_col(c("Length [bp]", "EcoRV Sites", "Cost"), readOnly = TRUE) %>%                                    # Don't allow user input to these columns
      
      hot_col(col = "Vector", type = "dropdown", source = c("None", "Amp", "Cm", "Kan"), allowInvalid = FALSE) %>%     # Drop down menu for vectors. Don't allow any other input
      # hot_rows(rowHeights = 50) %>%                                                                              #-> dropdown wasn't shown fully because table was too short. Added two more rows so now we see whole menu
      hot_col("Cost", format = "$0,0.00", language = "de-DE")                                                  # Format of "Cost" cell. When it's a string it doesn't format it. Good
    
  }) # renderTable
  
  
  # Costs
  output$cost_sum <- renderText({
    
    # Sum of costs
    new_df <- reac_vals$table                                                                                  
    moneys <- gsub("€", "", new_df$Cost)                                                                      # Remove € to turn it into numeric.
    money_sum <- sum(as.numeric(moneys))
    
    paste("Sum of costs for Seqeunces:", money_sum, "€")
  }) # renderText
}


####################################
# Create the shiny app             #
####################################

shinyApp(ui = ui, server = server)