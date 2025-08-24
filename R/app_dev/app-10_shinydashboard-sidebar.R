#############################################
#                                           #
#         RHANDSONTABLE TESTS               #
#                                           #
#############################################



# Library
library(shiny); library(shinydashboard)
library(dplyr); library(stringr)
library(rhandsontable)

#---------------------------------------------------------------------------#

####################################
# User Interface                   #  
####################################

ui <- dashboardPage(
                
                
  # App title
  dashboardHeader(title = "Sidebar Dashboard",       # Header has small width so title can't be too long
                  
    # Menu for notifications
    dropdownMenuOutput("messageMenu")
  ), # dashboardHeader
  
  
  # Sidebar
  dashboardSidebar(
    
    sidebarMenu(
      menuItem("Dashboard", 
               tabName = "dashboard", 
               icon = icon("home", lib = "glyphicon")),
      menuItem("Widgets", icon = icon("th", lib = "glyphicon"), tabName = "widgets",
               badgeLabel = "new", badgeColor = "green")
    ), # sidebarMenu
    
    br(),
    "Maybe Some other content?",
    br(), hr(),
    actionButton("clear", "Clear Table", icon("repeat", lib = "glyphicon"))           # output variable but also input
    
  ), # dashboardSidebar  
   
  
  # Main Panel
  dashboardBody(
      
    tabItems(
      
      tabItem(tabName = "dashboard",
        box(width = 8, status = "info", solidHeader = TRUE,
            title = span(icon("th-list", lib = "glyphicon"), "Sequence Input"),
            
            # Table with sequence information
            rHandsontableOutput("hot"),                            # output variable but also input
            
        ), # box 1
        
        box(width = 4, status = "info", solidHeader = TRUE,
            title = span(icon("euro", lib = "glyphicon"), "Pricing Summary"),
            
            # Erroneous rows
            span("Rows with errors to be fixed:", verbatimTextOutput("fix")),
            # Output: Cost - Sum of costs for sequences
            span("Sum of costs for sequences:", verbatimTextOutput("cost_sum")),
            
            wellPanel(
              actionButton("save", "Save Result", icon("download-alt", lib = "glyphicon")),
            ) # well Panel
        ) # box 2
      ), # tabItem1
      
      tabItem(tabName = "widgets",
              h2("Widgets tab content")
      ) # tabItem2
    ) # tabItems
    
  ) # dashboardBody
                
  
) # dashboardPage


####################################
# Server                           #
####################################

server <- function(input, output) {
  
  # Default table
  df <- data.frame(Name = paste(rep("Seq ",5), 1:5), Sequence = "Paste sequence here",
                   Vector = "None", Length = as.integer(0),
                   Sites = as.integer(0), Cost = 0, Message = " ", stringsAsFactors = F)     
  colnames(df)[c(4,5)] <- c("Length [bp]", "EcoRV Sites")                                                   
  # Default notifications
  notifications <- data.frame(text = "Everything fine", icon = "thumbs-up",
                              status = "success", stringsAsFactors = F)
  # Assign table to reactive values to use in reactive environments
  reac_vals <- reactiveValues(table = df, default = df, notifications = notifications)
  
  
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
    if (nrow(new_df) > 384) {
      new_df <- new_df[1:384, ]                                                                       # Cut data frame if rows exceed 384 !! Add some sort of message
    }
    
    # Auto-fill empty cells
    empty_names <- which(is.na(new_df$Name))                                                          # Empty cells contain NA's. Every column needs to be dealt with separately because not all columns could be recving input in the paste
    new_df$Name[empty_names] <- paste(rep("Seq ",length(empty_names)), empty_names)
    new_df$Sequence[is.na(new_df$Sequence)] <- "Paste sequence here"
    new_df$Vector[is.na(new_df$Vector)] <- "None"
    new_df$'Length [bp]'[is.na(new_df$'Length [bp]')] <- as.integer(0)
    new_df$'EcoRV Sites'[is.na(new_df$'EcoRV Sites')] <- as.integer(0)
    new_df$Cost[is.na(new_df$Cost)] <- 0
    
    
    # Iterate over every changed row
    for(row_ind in row_indices) {                                                                     
      #Name and Sequence
      sequence <- gsub("\\s", "", new_df$Sequence[row_ind])                                           # Spaces shouldn't count for length and should not cause line break
      name <- new_df$Name[row_ind]
      
      # Name pre-processing and validation
      validate_name <- unlist(strsplit(x = name, split = NULL))
      if(length(validate_name) > 25){                         # Only accept letters, numbers, hyphen, underscore or spaces
        new_df$Name[row_ind] <- paste0(strtrim(name, 23), "...")                                      # Trim name but keep too long so error is maintained and user has to change it.
        new_df$Message[row_ind] <- "Error: Name length should not exceed 25 characters"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)                                                # reset EcoRV sites and Cost
        new_df$Cost[row_ind] <- 0        
      } else if(any(!(validate_name %in% c(letters, LETTERS, 0:9, "-", "_", " ")))){
        new_df$Message[row_ind] <- "Error: Name shoud only contain basic file name synthax"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)                                                # reset EcoRV sites and Cost
        new_df$Cost[row_ind] <- 0
      } else if(row_ind %in% which(duplicated(new_df$Name))) {                                        # if this row contains a duplicate, error message
        new_df$Message[row_ind] <- "Error: Name already used. Choose different one"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)                                                # reset EcoRV sites and Cost
        new_df$Cost[row_ind] <- 0
      } else {
        new_df$Message[row_ind] <- " "
      }
      
      # Sequence pre-processing and validation
      if(sequence == "Pastesequencehere") next                                                        # Skip to next row if no sequence was pasted
      new_df$Sequence[row_ind] <- gsub("-", "**hyphen**", sequence)                                   # remove hyphen because they cause line break but mark them
      validate_seq <- unlist(strsplit(x = toupper(sequence), split = NULL))                           # Split into single characters
      len <- length(validate_seq); new_df$'Length [bp]'[row_ind] <- len                               # Depict length, no matter if valid sequence or not.
      
      if(length(validate_name) > 25) next                                                             # skip if name too long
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
        new_df$Message[row_ind] <- " "                                                                   
      } else {
        new_df$Message[row_ind] <- "Error: No or too many EcoRV sites"
        new_df$Cost[row_ind] <- 0
      }
      
    } # row_indices for-loop
    
    # Add row if above is occupied
    if(sum(new_df$Sequence != "Paste sequence here") == nrow(new_df) &
       nrow(new_df) < 384){
      new_df <- rbind(new_df, reac_vals$default[1, ])
      new_df$Name[nrow(new_df)] <- paste("Seq", nrow(new_df))
    }
    
    # Save result of row iteration
    reac_vals$table <- new_df
    
  }) # observeEvent
  
  
  # Save the table as dataframe
  observeEvent(input$save, {
    file_path <- paste0(dirname(getwd()), "/output/pauls-rhandsontable.csv")                                                                        # wd is directory of file and this way we move up one directory
    write.csv(file = file_path, x = select(reac_vals$table, - Message), row.names = FALSE)         # Save without 'Message' column  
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
      
      hot_cols(renderer =                                                                           # HTML/Java code for highlighting cells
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
      
      # Don't allow user to add or remove rows and columns
      hot_col(c("Length [bp]", "EcoRV Sites", "Cost", "Message"), readOnly = TRUE) %>%                                                # Don't allow user input to these columns
      
      hot_col(col = "Vector", type = "dropdown", source = c("None", "Amp", "Cm", "Kan"), allowInvalid = FALSE) %>%         # Drop down menu for vectors. Don't allow any other input
      hot_col("Cost", format = "$0,0.00", language = "de-DE") %>%                                                          # Format of "Cost" cell. When it's a string it doesn't format it. Good
      
      hot_cell(1, 1, "Max 25 characters. Only basic file name synthax. No duplicates.") %>%                                 # comments in first row
      hot_cell(1, 2, "Max 50, min 2500 characters. Only nucleobases.") %>% 
      hot_cell(1, 3, "Double click for drop down or type in desired vector. Amp, Cm, Kan. None will be accepted as well.") %>%  #!! depending on how many vectors we can add them to the comment section.
      
      hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE)                                                         # Must be called at end. Otherwise it's overwritten
  }) # renderTable
  
  
  # Rows to fix
  output$fix <- renderText(                                                                                   #!!!# 
    sum(reac_vals$table$Message != " ")
  ) # renderText
  
  
  # Costs
  output$cost_sum <- renderText({
    
    # Sum of costs
    new_df <- reac_vals$table                                                                                  
    moneys <- gsub("€", "", new_df$Cost)                                                                      # Remove € to turn it into numeric.
    money_sum <- sum(as.numeric(moneys))
    
    paste(format(round(money_sum, 2), nsmall = 2), "€")                                                       #!!!#
  }) # renderText
  
  
  # Notification in Header
  output$messageMenu <- renderMenu({                                                                          #!!!#
    
    notifications <- reac_vals$notifications
    notefis <- apply(notifications, 1, function(row) {                                                       # Generate each of the messageItems here, in a list
      notificationItem(text = row[["text"]], icon = icon(row[["icon"]]), status = row[["status"]])
    })
    
    if(notifications$status == "danger"){
      badgeStatus = "danger"      
    } else if(notifications$status == "warning"){
      badgeStatus = "warning"
    } else {
      badgeStatus = "success"
    } 
    
    dropdownMenu(type = "notification", icon = icon("bell", lib = "glyphicon"), badgeStatus = badgeStatus, .list = notefis)
  }) # renderMenu
  
} # server


####################################
# Create the shiny app             #
####################################

shinyApp(ui = ui, server = server)