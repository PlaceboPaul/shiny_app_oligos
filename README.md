# R Shiny App for Customer Interaction

Research Assistant at DKFZ, Heidelberg, 2022  


## Objective 
Build an [R-Shiny](https://shiny.posit.co/) web interface for a DNA oligomer distribution service. The Shiny app needs to accept DNA sequences as input and provide customizable plasmid vector options. After screening the input sequences for under certain compatibility criteria, the customer has to receive a price estimate and directions on how to contact and submit an order to the service.

## Project Structure
* `app.R`: Main Shiny app. Execute this file to launch app.  

* `R/`:
  * `shinyServer.R`: App backend.
  * `shinUi.R`: App user interface.
  * `app_dev/`: Folder containing previous app versions and tests along the way.  

* `tests/`: Test sequences for the order table.
* `input/`: Customizable information utilized the the app like vector types and welcome messages.
* `www/`: Images and vector sequences utilized by the app.

<details>
  <summary>app_dev/</summary>

- *app-1_basic-test.R*: Shiny App. Basic shiny functionalities to achieve the idea of Table 2.
  * Takes text file input. Use sequences from *test_sequences* folder
- *app-3_font-colors.R*: Shiny App. Error highlighting with font instead of background color.
- *app-4_error-column_reset-button_add-rows.R*: Shiny App. An extra column for error messsages. Additional rows appear when the others are full (Max. 10 rows).
  * Might provide a more clear overview of the table.
- *app-5_fixed-col-widths.R*: Shiny App. Columns and rows with fixed format.
  * Prevents table from elongating once a long sequence is entered. But it also makes Cost column longer from the start, which it would otherwise only do when an error appears.
  * Unfortunately, a single column can not have a fixed length with the rest still being adaptable to input.
- *app-6_font-size_comments_vector-col.R*: Shiny App. Increased font size. Comment added to first cell of 'Vector' column and also a new default depiction. Help text indicated handling of 'Vector' column.
- *app-7_single-inputs.R*: Shiny App. Old version where only one row input at a time could be utilized.
- *app-8_multi-paste.R*: Shiny App. Is able to utilize changes to multiple rows.
- *app-9_error-hover.R*: Shiny App. New ways of depicting errors by hovering over 'Message' column in respective row. This way we don't have to leave a lot of space to the right of the table to display large error messages.
- *app-10* and *app-11*: Shiny App. Implementation of shinydashboard package. One version with (10) and one without (11) sidebar layout. Currently, there is no usage for the sidebar menu.  

</details>

---

## App Features

### Front page
* A front page with toggle sidebar on the left side to access the other pages. 
* Welcome message and introduction to the service. 
* Notification icon in top right to alert customer.

### Interactive Rhandsometable
We employ [Rhandsontable](https://github.com/jrowen/rhandsontable) to enable dynamic user interactions with the order table.
* Screen the input sequences for errors or incompatibilities.
* Provide error or warning feedback. Display cost estimate
* Button to clean table
* Button to download
* Display "Thank you" message and logo after download and provide further instructions.

<p align="center">
  <img src="app_images/start_n_table.png"
       alt="Three segmentation methods" 
       width="400"/>
  <br/>
  <span style="font-size:small; color:gray;">Figure 1: Front page and interactive table</span>
</p>

### Vector information
Page in progress. Vector maps and optional download in gene bank or fasta foramt.

### Help page
Additional information about service and means of contacting service directly.

<p align="center">
  <img src="app_images/vectors_n_help.png"
       alt="Three segmentation methods" 
       width="400"/>
  <br/>
  <span style="font-size:small; color:gray;">Figure 2: Vector information and help hapge</span>
</p>
