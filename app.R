#############################################
#                                           #
#         RHANDSONTABLE Shiny App           #
#                                           #
#############################################



# Libraries
if (!require(shiny,            quietly = TRUE))  install.packages("shiny")
if (!require(shinydashboard,   quietly = TRUE))  install.packages("shinydashboard")
if (!require(shinythemes,      quietly = TRUE))  install.packages("shinythemes")
if (!require(dplyr,            quietly = TRUE))  install.packages("dplyr")
if (!require(stringr,          quietly = TRUE))  install.packages("stringr")
if (!require(rhandsontable,    quietly = TRUE))  install.packages("rhandsontable")
if (!require(seqinr,           quietly = TRUE))  install.packages("seqinr")
if (!require(shinyalert,       quietly = TRUE))  install.packages("shinyalert")

shiny::shinyApp(ui, server, options = list(width=1800, height=900))
