server <- function(input, output) {
  
  # Vector names
  vector_names         <- readr::read_csv(file = here::here('input/vector_sequences.csv'),                
                                  na = "NA", col_types = readr::cols()) |>
    dplyr::pull(Vector)
  # Default table
  df                   <- data.frame(Name = paste(rep("Seq ",5), 1:5), Sequence = "Paste sequence here",
                                     Vector = vector_names[1], Length = as.integer(0),
                                     Sites = "...", Cost = 0, Message = NA, Error = NA, stringsAsFactors = F)  # Make NA so that empty comments don't appear in table
  colnames(df)[c(4,5)] <- c("Length [bp]", "Compatible")
  # Assign table to reactive values to use in reactive environments
  reac_vals            <- shiny::reactiveValues(table = df, default = df, vectors = vector_names)

      
  shiny::observeEvent(input$hot$changes$changes, {                                                           # If table changes, execute the following.
    
    # Position of change
    changes          <- input$hot$changes$changes
    row_indices      <- c()
    for(i in 1:length(changes)) {
      row_indices[i] <- changes[[i]][[1]] + 1                                                         # Zero indexing in Java script of rhandsontables adjusted for R by adding 1
    }
    row_indices      <- unique(row_indices)                                                
    
    # Re-load the rhandsontable into server session
    new_df   <- rhandsontable::hot_to_r(input$hot)                                                    # Others wrapped this inside as.data.frame() but it already is...
    if(nrow(new_df) > 384) {
      new_df <- new_df[1:384, ]                                                                       # Cut data frame if rows exceed 384 !! Add some sort of message
    }
    
    # Auto-fill empty cells
    empty_names                                                              <- which(is.na(new_df$Name) | new_df$Name == "")  # Empty cells contain NA's (after pasting) or "" (when simply removing content). Every column needs to be dealt with separately because not all columns could be receiving input in the paste
    empty_seqs                                                               <- is.na(new_df$Sequence) | new_df$Sequence == ""
    new_df$Name[empty_names]                                                 <- paste(rep("Seq ",length(empty_names)), empty_names)
    new_df$Cost[empty_seqs | is.na(new_df$Cost)]                             <- 0 
    new_df$'Compatible'[empty_seqs |
                                    is.na(new_df$'Compatible')]  <- "..." 
    new_df$Sequence[empty_seqs]                                              <- "Paste sequence here"
    new_df$'Length [bp]'[empty_seqs | is.na(new_df$'Length [bp]')]           <- as.integer(0)
    new_df$Vector[is.na(new_df$Vector) | new_df$Vector == ""]                <- reac_vals$vectors[1]
    
    
    # Iterate over every changed row
    for(row_ind in row_indices) {                                                                     
      #Name and Sequence
      sequence <- gsub("\\s", "", new_df$Sequence[row_ind])                                           # Spaces shouldn't count for length and should not cause line break
      name <- new_df$Name[row_ind]
      
      # Name pre-processing and validation
      validate_name <- unlist(strsplit(x = name, split = NULL))
      if(length(validate_name) > 25){                                                                 # Only accept letters, numbers, hyphen, underscore or spaces
        new_df$Name[row_ind]                     <- paste0(strtrim(name, 23), "...")                  # Trim name but keep too long so error is maintained and user has to change it.
        new_df$Message[row_ind]                  <- "Error"
        new_df$Error[row_ind]                    <- "[Name]Name_length_should_not_exceed_25_characters."
        new_df$'Compatible'[row_ind] <- "..."                                             # reset Compatible and Cost
        new_df$Cost[row_ind]                     <- 0        
      } else if(any(!(validate_name %in% c(letters, LETTERS, 0:9, "-", "_", " ")))){
        new_df$Message[row_ind]                  <- "Error"                                                            
        new_df$Error[row_ind]                    <- "[Name]Name_shoud_only_contain_basic_file_name_synthax."
        new_df$'Compatible'[row_ind] <- "..."                                             # reset Compatible and Cost
        new_df$Cost[row_ind]                     <- 0
      } else if(row_ind %in% which(duplicated(new_df$Name))) {                                        # if this row contains a duplicate, error message
        new_df$Message[row_ind]                  <- "Error"                                                            
        new_df$Error[row_ind]                    <- "[Name]Name_already_used._Choose_different_one."
        new_df$'Compatible'[row_ind] <- "..."                                             # reset Compatible and Cost
        new_df$Cost[row_ind]                     <- 0
      } else {
        new_df$Message[row_ind] <- NA; new_df$Error[row_ind] <- NA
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
        new_df$Message[row_ind]                  <- "Error"                                                            
        new_df$Error[row_ind]                    <- "[Seq]Input_sequence_contains_non=nucleobase_characters."
        new_df$'Compatible'[row_ind] <- "..."                                             # reset Compatible and Cost
        new_df$Cost[row_ind]                     <- 0
        next                                                                                          # skip to next row                                                            
      } else if(len < 200 | len > 2500) {                                                              # Only allow specific length.
        new_df$Message[row_ind]                  <- "Error"                                                      
        new_df$Error[row_ind]                    <- "[Seq]Input_sequence_length_must_lie_between_200_and_2500."
        new_df$'Compatible'[row_ind] <- "..."
        new_df$Cost[row_ind]                     <- 0
        next
      }
      
      # Restriction enzyme sites
      sites <- c(x  = stringr::str_count(toupper(sequence), "x|x"),
                 x   = stringr::str_count(toupper(sequence), "x|x"),
                 x   = stringr::str_count(toupper(sequence), "x|x"),
                 x  = stringr::str_count(toupper(sequence), "x|x"))
      
      # GoldenBraid compatibility check
      if(min(sites) == 0){
        new_df$Cost[row_ind]            <- 0.1 * len
        new_df$'Compatible'[row_ind]    <- "True"
        new_df$Message[row_ind]         <- NA; new_df$Error[row_ind] <- NA            # Since duplicate warning comes later, we can always just assign NAs
      } else if(min(sites) == 1) {
        new_df$Cost[row_ind]            <- 0.1 * len + 20                             # Extra 20 € if sequence is difficult
        new_df$'Compatible'[row_ind]    <- "Partial"
        new_df$Message[row_ind]         <- "Warning"
        new_df$Error[row_ind]           <- "[Seq]Difficult_sequence._X_€_upcharge."  # Name column where highlighting should be                         
      } else {
        new_df$'Compatible'[row_ind]    <- "False"
        new_df$Message[row_ind]         <- "Error"                                                        
        new_df$Error[row_ind]           <- "[Seq]No_X_compatibility."
        new_df$Cost[row_ind]            <- 0
      }
    } # row_indices for-loop
    
    # Throw warning for duplicated sequences if no error or warning present
    Sequences  <- toupper(new_df$Sequence)
    duplicates <- (duplicated(Sequences) | duplicated(Sequences, fromLast = TRUE)) &        
                  Sequences != "PASTE SEQUENCE HERE" &                                       # If the row actually contains a sequence
                  !grepl("Difficult_sequence.", new_df$Error) &                              # if there is no error or compatibility warning message already.
                  !grepl("Error", new_df$Message)
    
    for(duplicate in which(duplicates)) {                                                    # iterate over all duplicates
      duplicate_rows                    <- which(Sequences == Sequences[duplicate])
      duplicate_rows                    <- duplicate_rows[!grepl(duplicate, duplicate_rows)] # drop the current row. Should not be listed
      new_df$Message[duplicate]         <- "Warning"                                                      
      new_df$Error[duplicate]           <- paste0("[Seq]Sequence_duplicated._Rows:_",                              
                                                  paste(duplicate_rows, collapse = ",_"))      
    } # duplicates for-loop
    
    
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
  output$download <- shiny::downloadHandler(
    
    filename = function() {
      paste("DNA_synthesis_order", format(Sys.Date(), "%d-%m-20%y"), ".zip", sep = "_")
    },
    
    
    content = function(file) {
      
      CSV_name = here::here("output", paste("DNA_synthesis_order_", format(Sys.time(), "%d-%m-20%y_%H-%M"), ".csv", sep = ""))
        
      # Trigger alert for Fasta download
      if(is.null(reac_vals$show_alert)){                 # this needs to change every time download button it presses. Could be any two values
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
        dplyr::filter(is.na(Message) | stringr::str_detect(Message, pattern="Warning")) |>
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
        # write.csv(file = file, row.names = FALSE)
        readr::write_csv(file = CSV_name)
      
      # make temp fasta files
      output_fasta  <- output_df |>
        dplyr::group_by(Name) |>
        dplyr::group_walk(~ seqinr::write.fasta(sequences = as.list(.x$Construct_seq),
                                                names     = as.list(.y$Name),
                                                file.out  = here::here("output", "fasta", paste0(.y$Name,".fa"))))

      # # zip all temp files in the output dir
      zip::zip(zipfile             = file,
               files               = c(here::here("output","fasta"),
                                       CSV_name),
               compression_level   = 1,
               mode                = "cherry-pick")
      

      # delete temp files
      # do.call(file.remove, as.list(c(list.files(path = here::here("output"), pattern = ".csv", recursive = T, full.names = T),
      #                                list.files(path = here::here("output","fasta"), pattern = ".fa", full.names = T))))
      do.call(file.remove, as.list(list.files(path = here::here("output","fasta"), pattern = ".fa", full.names = T)))
      
    }
  )  # downloadHandler
  
  
  
  # Alert: Download Fasta?
  shiny::observeEvent(reac_vals$show_alert, {
    shinyalert::shinyalert(
      type                = "success",
      title               = "Thanks for using X",
      text                = "Please email the CSV file to X",
      closeOnClickOutside = T,
      showConfirmButton   = F, showCancelButton = F,
      # confirmButtonText   = "Download Fasta",                                     
      # cancelButtonText    = "No",
      imageUrl            = "example_company.png",        # Possible to insert an image from www folder
      callbackR = function(x) {
        if(x == TRUE){
          
          # Insert code for downloading fasta files
          # print(reac_vals$table)

        }
      }) # shinyalert
  }) # ovserveEvent
  
  
  
  output$cm_gb <- downloadHandler(
    filename <- function() {paste("a_dummy", "gb", sep=".")    },
    content <- function(file) {file.copy(here::here('www/a_dummy.gb'), file)})
  output$kan_gb <- downloadHandler(
    filename <- function() {paste("b_dummy", "gb", sep=".")    },
    content <- function(file) {file.copy(here::here('www/b_dummy.gb'), file)})
  output$amp_gb <- downloadHandler(
    filename <- function() {paste("c_dummy", "gb", sep=".")    },
    content <- function(file) {file.copy(here::here('www/c_dummy.gb'), file)})
  
  output$cm_fa <- downloadHandler(
    filename <- function() {paste("a_dummy", "fa", sep=".")    },
    content <- function(file) {file.copy(here::here('www/a_dummy.fa'), file)})
  output$kan_fa <- downloadHandler(
    filename <- function() {paste("b_dummy", "fa", sep=".")    },
    content <- function(file) {file.copy(here::here('www/b_dummy.fa'), file)})
  output$amp_fa <- downloadHandler(
    filename <- function() {paste("c_dummy", "fa", sep=".")    },
    content <- function(file) {file.copy(here::here('www/c_dummy.fa'), file)})
  
  
  
  # Clear Data Frame
  shiny::observeEvent(input$clear, {                                                                       # Reset table
    reac_vals$table <- reac_vals$default
  }) # observeEvent(clear)
  
  
  
  
  # Output rhandsontable
  output$hot <- rhandsontable::renderRHandsontable({
    
    # Error highlighting 
    new_df          <- reac_vals$table                                                                      # Rhandsontable is triggered when this changes
    #
    rows_error_name <- which(grepl("Error", new_df$Message) & grepl("\\[Name\\]", new_df$Error)) - 1    # row indices for error highlighting.
    col_name        <- grep("Name", names(new_df)) - 1
    #
    rows_error_seq  <- which(grepl("Error", new_df$Message) & grepl("\\[Seq\\]", new_df$Error)) - 1
    col_seq         <- grep("Sequence", names(new_df)) - 1
    #
    rows_warn_seq   <- which(grepl("Warning", new_df$Message) & grepl("\\[Seq\\]", new_df$Error)) - 1     # all warnings are for sequences but this is for potential future warning additions                               
    #
    rows_good       <- which(new_df$'Compatible' %in% c("True", "Partial")) - 1                # row indices for legitimate highlight 
    col_cost        <- grep("Cost", names(new_df)) - 1
    #
    col_mess        <- grep("Message", names(new_df)) - 1
    
    #Comments
    comment_mat <- matrix(nrow = nrow(new_df), ncol = ncol(new_df))                                 # Matrix used for comments in table
    comment_mat[, 7] <- gsub("_", " ",                                                              # Let comments appear over 'Message' column
                             gsub("=", "-",                                                         # Modify error message to appear nicely without/with correct symbols.
                                  gsub("\\[.*\\]", "", new_df$Error)))                              
    comment_mat[1, c(1,2,3)] <- c("\U2022 Max 25 characters.\n\U2022 Only basic file name synthax (Space, hyphen, underscore).\n\U2022 No duplicates.",
                                  "\U2022 Min 200, max 2500 characters.\n\U2022 Only nucleobases.",
                                  "\U2022 Double click for drop down or type in desired vector.") # comments in first row
    
    # Rhandsontable
    rhandsontable::rhandsontable(new_df, comments = comment_mat, co_se = col_seq, co_na = col_name, co_co = col_cost, co_me = col_mess,
                                 ro_er_na = rows_error_name, ro_er_se = rows_error_seq, ro_wa_se = rows_warn_seq, ro_go = rows_good, rowHeaders = T) |>
      
      # Layout
      rhandsontable::hot_cols(colWidths = c(200, 300, 80, 50, 0.1, 70, 70, 0.1)) |>                                # Don't show last column. It should just carry error messages
      rhandsontable::hot_rows(rowHeights = 30) |>
    
      rhandsontable::hot_cols(renderer =                                                                           # HTML/Java code for highlighting cells
        "function(instance, td, row, col, prop, value, cellProperties) {
        Handsontable.renderers.NumericRenderer.apply(this, arguments);
        if (instance.params) {
          colsn = instance.params.co_na
          colsn = colsn instanceof Array ? colsn : [colsn]
          colss = instance.params.co_se
          colss = colss instanceof Array ? colss : [colss]
          colsc = instance.params.co_co
          colsc = colsc instanceof Array ? colsc : [colsc]
          colsm = instance.params.co_me
          colsm = colsm instanceof Array ? colsm : [colsm]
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
        if (instance.params && (erowsn.includes(row) | erowss.includes(row)) && colsm.includes(col)) td.style.color = 'red';
        if (instance.params && wrowss.includes(row) && colss.includes(col)) td.style.color = 'darkorange';
        if (instance.params && wrowss.includes(row) && colsm.includes(col)) td.style.color = 'darkorange';
        if (instance.params && grows.includes(row) && colsc.includes(col)) td.style.color = 'blue';
      }") |>
      
      rhandsontable::hot_col(col = "Vector", type = "dropdown", source = reac_vals$vectors, allowInvalid = FALSE) |>         # Drop down menu for vectors. Don't allow any other input
      rhandsontable::hot_col("Cost", format = "$0,0.00", language = "de-DE") |>                                                          # Format of "Cost" cell. When it's a string it doesn't format it. Good
      
      rhandsontable::hot_col(c("Length [bp]", "Compatible", "Cost", "Message", "Error"), readOnly = TRUE) |>                # Don't allow user input to these columns
      rhandsontable::hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE)                                                         # Must be called at end. Otherwise it's overwritten. Don't allow user to add or remove rows and columns
  }) # renderTable
  
  
  # Rows to fix
  output$fix <- shiny::renderText(                                                                                   #?? keep/change? 
    sum(!is.na(reac_vals$table$Message))
  ) # renderText
  
  
  # Costs
  output$cost_sum <- shiny::renderText({
    
    # Sum of costs
    new_df <- reac_vals$table                                                                                  
    moneys <- gsub("€", "", new_df$Cost)                                                                      # Remove € to turn it into numeric.
    money_sum <- sum(as.numeric(moneys))
    
    paste(format(round(money_sum, 2), nsmall = 2), "€")                                                       
  }) # renderText


  # Notification in Header
  output$messageMenu <- shinydashboard::renderMenu({                                                                          
    
    # Message of the day
    msgs <- readr::read_csv(file = here::here('input/messages.csv'), na = "NA", col_types = readr::cols())
    msgs <- msgs[sample(nrow(msgs), 1), ]                                                                       # sample one random row
    shinydashboard::dropdownMenu(type = "messages", 
                                 icon = shiny::icon("globe", lib = "glyphicon"),
                                 shinydashboard::messageItem(from    = "Message of the Day",
                                                             message = msgs[["message"]],                       # Unfortunately, long messages aren't depicted with linebreaks. \n doesn't work
                                                             icon    = shiny::icon(msgs[["icon"]], lib = "glyphicon", verify_fa = FALSE)))
                                                             # icon    = shiny::icon(msgs[["icon"]], lib = "glyphicon", verify_fa = FALSE), #this could also display links
                                                             # time    = format(Sys.Date(), "%d-%m-20%y")))       # this causes a warning because it uses a clock icon. Not exchangable
  }) # renderMenu  

  
} # Server

