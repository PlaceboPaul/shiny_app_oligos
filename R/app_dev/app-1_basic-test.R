#############################################
#                                           #
#               BASIC TESTS                 #
#                                           #
#############################################

# Implementing the same function as table 1 but with simple Shiny operations


# Library
library(shiny); library(shinythemes)
library(dplyr)
library(stringr)


# Random Sequence
# seq <- paste(c(sample(c("A", "T", "C", "G"), size = 20, replace = T), rep("GATATC", 3)), collapse = "")
# writeLines(text = seq, con = "test_sequences/test_sequence_0_ecoRV.txt")
# seq.read <- readLines("test_sequence.txt")
# sites <- str_count(seq.read, "GATATC")

####################################
# User Interface                   #  
####################################

ui <- fluidPage(theme = shinytheme("cerulean"),
  
  
  # App title
  titlePanel("Basic Test"),
  
  
  # Sidebar
  sidebarLayout(
    
    sidebarPanel(
      # Heading of sidebarPanel
      h3("Input"),
      
      # Input: File - Select a file
      fileInput("file1", "Choose Sequence",
                 multiple = TRUE,
                 accept = "text"),                                                                            # This should take a DNA seq so just 'txt' file or 'plain' I guess. Later 'fasta'
      
      # Input: Select - Desired Vector
      selectInput("vector", label = "Desired Vector:",                                                
                  choices = list("Amp" = "Amp", "Cm" = "Cm", "Kan" = "Kan"),
                  selected = "Amp"),
      
      # Help text
      helpText("Note: The sequence has to be in '.txt' format. Fasta files will be accepted soon too."),
      
      # Action Button
      actionButton("update", "Calculate")
      
      ), # sidebarPanel
    
  
    # Main Panel
    mainPanel(
      h2("Sequence Information"),
      # Table with sequence information
      tableOutput("tableout"),
      
    ) # mainPanel
  ) # siebarLayout
) # fluidPage


####################################
# Server                           #
####################################

server <- function(input, output) {
  
  
  # Dataframe generation upon action button
  datasetInput <- eventReactive(input$update, {                                                   # maybe separate file upload from other inputs so that file isn't reloaded upon every submit
    
    # Check if input$file1 contains something and proceed if TRUE
    req(input$file1)                                                                          
    
    # Load sequence
    seq <- readLines(input$file1$datapath)
    name <- gsub(pattern = "^.*/|\\..*$", replacement = "", x = input$file1$name)                 # trim off directory and file type. Actually directory trim is not needed
    len <- str_length(seq)
    
    # EcoRV sites
    sites <- str_count(seq, "GATATC")
    
    # Cost
    if(sites > 0 & sites < 3){
      cost <- paste(0.1 * len, "€")
    } else {
      cost <- "No or too many EcoRV sites"
    }
    
    # Data Frame
    df <- data.frame(Sequence = paste(name, ": ", substr(seq,1,10),"...",sep = ""), Length = len,             # Output table column names don't depict meta characters: "[], ()," or simple tabs within strings
                     Vector = input$vector, Sites = sites, Cost = cost, stringsAsFactors = F)     #--> maybe work with escape symbols. It shows a "." instead of \t
    colnames(df)[c(2,4)] <- c("Length [bp]", "EcoRV Sites")                                       # This is one way of doing so but in rhandsntable it'll probably be different again
    df                                                                                            # last element of datasetInput will be output by dataseInput()
  }) # eventReactive
  
  
  # Define output variable
  output$tableout <- renderTable({
    datasetInput()                                           
  }) # renderTable
  
}


####################################
# Create the shiny app             #
####################################

shinyApp(ui = ui, server = server)
