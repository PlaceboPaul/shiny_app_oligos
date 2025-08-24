# library(shinydashboard)

ui <- shinydashboard::dashboardPage(
  
  
  # App title
  shinydashboard::dashboardHeader(title = "<Service Name>",       # Header has small width so title can't be too long
    # Menu for notifications
    shinydashboard::dropdownMenuOutput("messageMenu")
  ), # dashboardHeader
  
  
  # Sidebar
  shinydashboard::dashboardSidebar(
    
    shinydashboard::sidebarMenu(
      shinydashboard::menuItem("About", icon = shiny::icon("home", lib = "glyphicon"), tabName = "About"),
      
      shinydashboard::menuItem("Vector maps", icon = shiny::icon("cd", lib = "glyphicon"), tabName = "vector_maps",  #glyphs here: https://getbootstrap.com/docs/3.4/components/#glyphicons
                               badgeLabel = "in progress", badgeColor = "orange"),
      
      shinydashboard::menuItem("Order page", 
                               tabName = "dashboard", 
                               icon = shiny::icon("list", lib = "glyphicon")),

      shinydashboard::menuItem("Help", icon = shiny::icon("question-sign", lib = "glyphicon"), tabName = "help")
    ), # sidebarMenu
    
    htmltools::br()
    # "Copyright D170 2022"  #can optionally add text here
    
  ), # dashboardSidebar  
  
  
  # Main Panel
  shinydashboard::dashboardBody(
    
    shinydashboard::tabItems(
      
      shinydashboard::tabItem(tabName = "About",
                              htmltools::h2("About <Service Name>"),
                              "We set out with a mission:...", htmltools::br(), htmltools::br(),
                              "No codon optimisation required.", htmltools::br(),
                              "No rejecting repetitive sequences.", htmltools::br(),
                              "No ifs, no buts, just exactly the DNA sequence you want",
                              htmltools::br(),
                              htmltools::br(),
                              "Place your order today!"),
      
      

      shinydashboard::tabItem(tabName = "dashboard",
        shinydashboard::box(width = 9, status = "info", solidHeader = TRUE,
                            title = htmltools::span(shiny::icon("th-list", lib = "glyphicon"), "Sequence Input"),
                            
                            # Table with sequence information
                            rhandsontable::rHandsontableOutput("hot"),                            # output variable but also input
            
        ), # box 1
        
        shinydashboard::box(width = 3, status = "info", solidHeader = TRUE,
            title = htmltools::span(shiny::icon("euro", lib = "glyphicon"), "Pricing Summary"),
            
            # Erroneous rows
            htmltools::span("Rows that require your attention:", shiny::verbatimTextOutput("fix")),
            # Output: Cost - Sum of costs for sequences
            htmltools::span("Sum of costs for sequences:", shiny::verbatimTextOutput("cost_sum")),
            
            shiny::wellPanel(
              shiny::downloadButton("download", "Download Table"),
              shiny::actionButton("clear", "Clear Table", shiny::icon("repeat", lib = "glyphicon"))
            ) # well Panel
        ) # box 2
      ), # tabItem1
      
      
      
      
      shinydashboard::tabItem(tabName = "vector_maps",
              htmltools::h2("Vector maps content"),
              
              "Download vector maps A, B, or C.",
              htmltools::br(), htmltools::br(),
              
              "Don't see a vector you need?",
              htmltools::tags$a(href="mailto:dummy@email.de?subject=Vectors&body=Dear Team,", "Contact us "),
              "to see if we can help you out - we'll do our best to accomodate you.",
              htmltools::br(), htmltools::br(),
              
              htmltools::tags$img(src='A.png', height=200), htmltools::br(),
              "Download A Vector", htmltools::br(),
              shiny::downloadButton("a_gb", "Genbank format"), shiny::downloadButton("a_fa", "FASTA format"),htmltools::br(),htmltools::br(), 
              
              htmltools::tags$img(src='B.png', height=200), htmltools::br(),
              "Download B Vector", htmltools::br(),
              shiny::downloadButton("b_gb", "Genbank format"), shiny::downloadButton("b_fa", "FASTA format"),htmltools::br(),htmltools::br(), 
              
              htmltools::tags$img(src='C.png', height=200), htmltools::br(),
              "Download C Vector", htmltools::br(),
              shiny::downloadButton("c_gb", "Genbank format"), shiny::downloadButton("c_fa", "FASTA format"),
              ),
      
      
      
      shinydashboard::tabItem(tabName = "help",
              htmltools::h2("Help tab content"),
              "Manual to follow, in the meantime you can",
              htmltools::tags$a(href="mailto:X?subject=X: help&body=Dear Team, I need some help", "contact us"), "."
              )
      
      
    ) # tabItems
    
  ) # dashboardBody
  
  
) # dashboardPage
