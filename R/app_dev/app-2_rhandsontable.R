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
    "Maybe Lab website?"
    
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
            span("Rows that require your attention:", verbatimTextOutput("fix")),
            # Output: Cost - Sum of costs for sequences
            span("Sum of costs for sequences:", verbatimTextOutput("cost_sum")),
            
            wellPanel(
              downloadButton("download", "Download Table"),
              actionButton("clear", "Clear Table", icon("repeat", lib = "glyphicon"))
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
                   Vector = "Kan", Length = as.integer(0),                                    
                   Sites = as.integer(0), Cost = 0, Message = NA, Error = NA, stringsAsFactors = F)  # Make NA so that empty comments don't appear in table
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
    empty_names                                                                    <- which(is.na(new_df$Name) | new_df$Name == "")                                      # Empty cells contain NA's (after pasting) or "" (when simply removing content). Every column needs to be dealt with separately because not all columns could be receiving input in the paste
    new_df$Name[empty_names]                                                       <- paste(rep("Seq ",length(empty_names)), empty_names)
    new_df$Sequence[is.na(new_df$Sequence) | new_df$Sequence == ""]                <- "Paste sequence here"
    new_df$Vector[is.na(new_df$Vector) | new_df$Vector == ""]                      <- "Kan"                                
    new_df$'Length [bp]'[is.na(new_df$'Length [bp]') | new_df$'Length [bp]' == ""] <- as.integer(0)
    new_df$'EcoRV Sites'[is.na(new_df$'EcoRV Sites') | new_df$'EcoRV Sites' == ""] <- as.integer(0)
    new_df$Cost[is.na(new_df$Cost) - new_df$Cost == ""]                            <- 0
    
    
    # Iterate over every changed row
    for(row_ind in row_indices) {                                                                     
      #Name and Sequence
      sequence <- gsub("\\s", "", new_df$Sequence[row_ind])                                          # Spaces shouldn't count for length and should not cause line break
      name <- new_df$Name[row_ind]
      
      # Name pre-processing and validation
      validate_name <- unlist(strsplit(x = name, split = NULL))
      if(length(validate_name) > 25){                                                                 # Only accept letters, numbers, hyphen, underscore or spaces
        new_df$Name[row_ind]          <- paste0(strtrim(name, 23), "...")                                      # Trim name but keep too long so error is maintained and user has to change it.
        new_df$Message[row_ind]       <- "Error"
        new_df$Error[row_ind]         <- "[Name]Name_length_should_not_exceed_25_characters"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)                                                # reset EcoRV sites and Cost
        new_df$Cost[row_ind]          <- 0        
      } else if(any(!(validate_name %in% c(letters, LETTERS, 0:9, "-", "_", " ")))){
        new_df$Message[row_ind]       <- "Error"                                                            
        new_df$Error[row_ind]         <- "[Name]Name_shoud_only_contain_basic_file_name_synthax"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)                                                # reset EcoRV sites and Cost
        new_df$Cost[row_ind]          <- 0
      } else if(row_ind %in% which(duplicated(new_df$Name))) {                                        # if this row contains a duplicate, error message
        new_df$Message[row_ind]       <- "Error"                                                            
        new_df$Error[row_ind]         <- "[Name]Name_already_used._Choose_different_one"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)                                                # reset EcoRV sites and Cost
        new_df$Cost[row_ind]          <- 0
      } else {
        new_df$Message[row_ind]       <- NA; new_df$Error[row_ind] <- NA
      }
      
      # Sequence pre-processing and validation
      if(sequence == "Pastesequencehere") next                                                        # Skip to next row if no sequence was pasted
      new_df$Sequence[row_ind] <- gsub("-", "**hyphen**", sequence)                                   # remove hyphen because they cause line break but mark them
      validate_seq             <- unlist(strsplit(x = toupper(sequence), split = NULL))                                    # Split into single characters
      len                      <- length(validate_seq); new_df$'Length [bp]'[row_ind] <- len                               # Depict length, no matter if valid sequence or not.
      
      if(length(validate_name) > 25) next                                                             # skip if name too long
      if(any(!(validate_name %in% c(letters, LETTERS, 0:9, "-", "_", " ")))) next                     # skip if name not acceptable
      if(row_ind %in% which(duplicated(new_df$Name))) next                                            # skip if duplicated name is present
      
      if(any(!(validate_seq %in% c("A","C","G", "T")))){                                              # True if any character is not a nucleobase
        new_df$Message[row_ind]       <- "Error"                                                            
        new_df$Error[row_ind]         <- "[Seq]Input_sequence_contains_non=nucleobase_characters"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)                                                # reset EcoRV sites and Cost
        new_df$Cost[row_ind]          <- 0
        next                                                                                          # skip to next row                                                            
      } else if(len < 50 | len > 2500) {                                                              # Only allow specific length.
        new_df$Message[row_ind]       <- "Error"                                                      
        new_df$Error[row_ind]         <- "[Seq]Input_sequence_length_must_lie_between_50_and_2500"
        new_df$'EcoRV Sites'[row_ind] <- as.integer(0)
        new_df$Cost[row_ind]          <- 0
        next
      }
      
      # EcoRV
      sites <- str_count(sequence, "GATATC"); new_df$'EcoRV Sites'[row_ind] <- sites
      
      # Cost and Sum
      if(sites > 0 & sites < 3){
        new_df$Cost[row_ind] <- 0.1 * len
        if(!is.na(new_df$Message[row_ind])) {                                                     # Don't override warnings
          if(new_df$Message[row_ind] != "Warning") {                                              # Requires two if statements because if NA is encountered the, 'if' statement receives a missing vlaue
            new_df$Message[row_ind] <- NA; new_df$Error[row_ind] <- NA
          }
        }
      } else {
        new_df$Message[row_ind] <- "Error"                                                        
        new_df$Error[row_ind] <- "No_or_too_many_EcoRV_sites"
        new_df$Cost[row_ind] <- 0
      }
    } # row_indices for-loop
    
    # Throw warning for duplicated sequences if no error present
    if(anyDuplicated(toupper(new_df$Sequence))) { #row_ind %in% which(duplicated(toupper(new_df$Sequence                                    
      duplicate_replace <- (duplicated(toupper(new_df$Sequence)) |
                            duplicated(toupper(new_df$Sequence), fromLast = TRUE)) &
                            is.na(new_df$Message) & new_df$Sequence != "Paste sequence here"
      new_df$Message[duplicate_replace] <- "Warning"                                                      
      new_df$Error[duplicate_replace] <- "[Seq]Sequence_already_used."
    }
    
    # Add row if above is occupied
    if(sum(new_df$Sequence != "Paste sequence here") == nrow(new_df) &
       nrow(new_df) < 384){
      new_df <- rbind(new_df, reac_vals$default[1, ])
      new_df$Name[nrow(new_df)] <- paste("Seq", nrow(new_df))
    }
    
    # Save result of row iteration
    reac_vals$table <- new_df
    
  }) # observeEvent
  

  # download the table as dataframe
  output$download <- downloadHandler(
    
    filename = function() {
      paste("DNA_synthesis_order", format(Sys.Date(), "%d-%m-20%y"), ".zip", sep = "_")
    },
    
    
    content = function(file) {
      
      if(is.null(reac_vals$show_alert)){ #!!
        reac_vals$show_alert <- "1"
      } else {
        reac_vals$show_alert <- switch(reac_vals$show_alert, "0" = "1", "1" = "0")
      }
      
      # read in vector sequences
      vector_db <- readr::read_csv(file = here::here('input/vector_sequences.csv'), na = "NA", col_types = readr::cols())
      
      # for diagnostics
      # output_df <- readr::read_csv(file = here::here('input/Test_df.csv'), col_types = readr::cols(), na = "NA") |>
      
      # take output table and filter errors
      output_df <- reac_vals$table |>
        dplyr::filter(!stringr::str_detect(Sequence, "Paste sequence here")) |>
        dplyr::filter(is.na(Message)) |>
        dplyr::filter("Length [bp]" > 49) |>
        
        # read in vector sequences and make new columns
        dplyr::left_join(vector_db, by = "Vector") |>
        dplyr::mutate(Vector        = base::replace(Vector, Vector == "None", "linear")) |>
        dplyr::mutate(Construct_seq = stringr::str_c(`Sequence`, Vector_seq ),
                      Name          = stringr::str_c(`Name`, Vector, sep = "_") )
      
      # make a csv version of the key columns in the temp output dir
      output_ordersheet <- output_df |>
        dplyr::select(!contains("Message")) |>
        dplyr::select(-Vector_seq, `Cost [Euro]` = Cost) |> 
        write.csv(row.names = FALSE, 
                  file      =  here::here("output" ,paste("DNA_synthesis_order_", format(Sys.Date(), "%d-%m-20%y"), ".csv", sep = "")))
      
      # make temp fasta files
      output_fasta  <- output_df |>
        dplyr::group_by(Name) |>
        dplyr::group_walk(~ seqinr::write.fasta(sequences = as.list(.x$Construct_seq), 
                                                names     = as.list(.y$Name), 
                                                file.out  = here::here("output", paste0(.y$Name,".fa")))) 
      
      # zip all temp files in the output dir
      zip::zip(zipfile           = file, 
               files             = list.files(path = here::here("output"), full.names = T), 
               compression_level = 1,
               mode              = "cherry-pick")
      
      # delete temp files
      do.call(file.remove, as.list(list.files(path = here::here("output"), full.names = T)))
      
    }
  )  # downloadHandler
  
  
  # Alert: Download Fasta?
  shiny::observeEvent(reac_vals$show_alert, {
    shinyalert::shinyalert(
      type = "success",
      title = "Thanks for using ECHIDNA",
      text = "Would you like to additionally download Fasta files?",
      closeOnClickOutside = T,
      showConfirmButton = T, showCancelButton = T,
      confirmButtonText = "Download Fasta", # Unfortunately no icon possible
      cancelButtonText = "No",
      imageUrl = "https://daattali.com/shiny/img/shinyalert.png", # Possible to insert an image. But only with URL, not file path
      callbackR = function(x) {
        if(x == TRUE){
          # Insert code for downloading fasta files
          print(reac_vals$table)
        }
      }) # shinyalert
  }) # ovserveEvent
  
  
  # Clear Data Frame
  observeEvent(input$clear, {                                                                       # Reset table
    reac_vals$table <- reac_vals$default
  }) # observeEvent(clear)
  
  
  # Output rhandsontable
  output$hot <- renderRHandsontable({
    
    # Data
    new_df <- reac_vals$table                                                                       # Rhandsontable is triggered when
    vector_names <- readr::read_csv(file = here::here('input/vector_sequences.csv'),                
                                    na = "NA", col_types = readr::cols())$Vector
    
    # Error highlighting
    rows_error_name <- which(grepl("Error", new_df$Message) & grepl("\\[Name\\]", new_df$Error)) - 1    # row indices for error highlighting.
    col_name        <- grep("Name", names(new_df)) - 1
    #
    rows_error_seq  <- which(grepl("Error", new_df$Message) & grepl("\\[Seq\\]", new_df$Error)) - 1
    col_seq         <- grep("Sequence", names(new_df)) - 1
    #
    rows_warn_seq   <- which(grepl("Warning", new_df$Message) & grepl("\\[Seq\\]", new_df$Error)) - 1     # all warnings are for sequences but this is for potential future warning additions                               
    #
    rows_good       <- which(new_df$'EcoRV Sites' > 0 & new_df$'EcoRV Sites' < 3) - 1                                                   # row indices for legitimate highlight 
    col_cost        <- grep("Cost", names(new_df)) - 1
    
    #Comments
    comment_mat <- matrix(nrow = nrow(new_df), ncol = ncol(new_df))                                 # Matrix used for comments in table
    comment_mat[, 7] <- gsub("_", " ",                                                              # Let comments appear over 'Message' column
                             gsub("=", "-",                                                         # Modify error message to appear nicely without/with correct symbols.
                                  gsub("\\[.*\\]", "", new_df$Error)))
    comment_mat[1, c(1,2,3)] <- c("\U2022 Max 25 characters.\n\U2022 Only basic file name synthax (no special characters).\n\U2022 No duplicates.",
                                  "\U2022 Min 50, max 2500 characters.\n\U2022 Only nucleobases.",
                                  "\U2022 Double click for drop down or type in desired vector.")   # comments in first row
    
    # Rhandsontable
    rhandsontable(new_df, comments = comment_mat, co_se = col_seq, co_na = col_name, co_co = col_cost,
                  ro_er_na = rows_error_name, ro_er_se = rows_error_seq, ro_wa_se = rows_warn_seq, ro_go = rows_good, rowHeaders = F) %>%
      
      # Layout
      hot_cols(colWidths = c(200, 300, 50, 50, 50, 70, 70, 0.1)) %>%                                # Don't show last column. It should just carry error messages
      hot_rows(rowHeights = 30) %>%
    
      hot_cols(renderer =                                                                           # HTML/Java code for highlighting cells
        "function(instance, td, row, col, prop, value, cellProperties) {
        Handsontable.renderers.NumericRenderer.apply(this, arguments);
        if (instance.params) {
          colsn = instance.params.co_na
          colsn = colsn instanceof Array ? colsn : [colsn]
          colss = instance.params.co_se
          colss = colss instanceof Array ? colss : [colss]
          colsc = instance.params.co_co
          colsc = colsc instanceof Array ? colsc : [colsc]
          erowsn = instance.params.ro_er_na
          erowsn = erowsn instanceof Array ? erowsn : [erowsn]
          erowss = instance.params.ro_er_se
          erowss = erowss instanceof Array ? erowss : [erowss]
          wrowss = instance.params.ro_wa_se
          wrowss = wrowss instanceof Array ? wrowss : [wrowss]
          grows = instance.params.ro_go
          grows = grows instanceof Array ? grows : [grows]
        }
        if (instance.params && erowsn.includes(row) && colsn.includes(col)) td.style.color = 'red';
        if (instance.params && erowss.includes(row) && colss.includes(col)) td.style.color = 'red';
        if (instance.params && wrowss.includes(row) && colss.includes(col)) td.style.color = 'darkorange';
        if (instance.params && grows.includes(row) && colsc.includes(col)) td.style.color = 'blue';
      }") %>%
      
      hot_col(col = "Vector", type = "dropdown", source = vector_names, allowInvalid = FALSE) %>%         # Drop down menu for vectors. Don't allow any other input
      hot_col("Cost", format = "$0,0.00", language = "de-DE") %>%                                                          # Format of "Cost" cell. When it's a string it doesn't format it. Good
      
      hot_col(c("Length [bp]", "EcoRV Sites", "Cost", "Message", "Error"), readOnly = TRUE) %>%                            # Don't allow user input to these columns
      hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE)                                                         # Must be called at end. Otherwise it's overwritten. Don't allow user to add or remove rows and columns
  }) # renderTable
  
  
  # Rows to fix
  output$fix <- renderText(                                                                                   #?? keep/change?
    sum(!is.na(reac_vals$table$Message))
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
  output$messageMenu <- renderMenu({                                                                          
    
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

  
} # Server


####################################
# Create the shiny app             #
####################################

shinyApp(ui = ui, server = server)