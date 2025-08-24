# Rhandsontable Experiments
library(rhandsontable)


#Shiny rhandsontable
changes <- hot$changes$changes                          # a list with 1 entry, another list
changes[[1]][[1]]                                       # 1,1 = row index; 1,2 = col index; 1,3 = old value; 1,4 = replacement
                                                          #-> indices start at 0 for some reason so you gotta add 1 for subsetting
                                                          # i should maybe always only execute a row that was changed instead of the whole DF so it's more computationally efficient
## Test Table/DF
testdf.1 = data.frame(integer = 1:10,
                      numeric = rnorm(10),
                      logical = rep(TRUE, 10), 
                      character = LETTERS[1:10],
                      factor = factor(letters[1:10], levels = letters[10:1], ordered = TRUE),
                      factor_allow = factor(letters[1:10], levels = letters[10:1], ordered = TRUE),
                      date = seq(from = Sys.Date(), by = "days", length.out = 10),
                      stringsAsFactors = FALSE)
# Output to the 'Viewer' panel in RStudio
rhandsontable(testdf.1, width = 600, height = 300, stretchH = "all") %>%                  # stretch columns to full width.
  hot_col("factor_allow", allowInvalid = TRUE) %>%                                        # Facors don't allow inut of values that are not on level list. With 'allowInvalid=T' it does allow them and marks in red
  hot_validate_numeric(cols = 1, min = -50, max = 50, exclude = c(30, 40)) %>%            # int, num, and date allow invalid by default and mark them in red. chr allows everything becaue all can be character. Exclude doesn't work
  #--> choices works here too
  hot_validate_character(cols = "character", choices = LETTERS[1:10])                     # only lets you input the ones from choices.

######################

testdf.2 = data.frame(val = 1:10, bool = TRUE, big = LETTERS[1:10],                           
                      small = letters[1:10],
                      dt = seq(from = Sys.Date(), by = "days", length.out = 10),
                      stringsAsFactors = FALSE)

rhandsontable(testdf.2, rowHeaders = T) %>% #, width = 800, height = 1000) %>%            # I think width and height don't make difference in Viewer panel but maybe in app. rowHeaders = T by default
  hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE) %>%                        # don't allow user to edit columns and rows. e.g. remove or add new ones
  hot_cols(colWidths = c(50,100,50,100,200)) %>%                                          # change widths of cols. If only one value given, then this is for all cols
  # hot_rows(rowHeights = 50) %>%
  hot_row(c(1,7), readOnly = T) %>%                                                     # specific rows read only
  hot_col(c("val", "dt"), readOnly = T) %>%
  hot_cell(5, "big", readOnly = T, comment = "Only singe cell comments possible") %>%     # Also via a comment matrix. See rhandsomtable html
  hot_col(col = "big", type = "dropdown", source = c("wo","po","go"), allowInvalid = F) %>%                           # now it marks red whenever sth not from source is inputted
  hot_col(col = "small", type = "autocomplete", source = letters, strict = T)             # strict says if values not from source vector are allowed or not. If TRUE, red marking if not on list

######################
name <- "AAAAAAAAAAAAABBBBBBBBBBBBC"
testdf.3 = data.frame(Sequence = name, int = 1:10, float = rnorm(10), cur = rnorm(10) * 1E5,
                      lrg = rnorm(10) * 1E8, pct = rnorm(10), euro = rnorm(10) * 1E5)

rhandsontable(testdf.3, readOnly = F, width = 550, height = 300, row_highlight = 2, col_highlight = 3) %>%                      # readOnly=T so no changes made
  hot_col("float", format = "0.0") %>%
  hot_col("cur", format = "$0,0.00", readOnly = T) %>%                                    # only specific columns readOnly
  hot_col("lrg", format = "0a") %>%
  hot_col("pct", format = "0.0%") %>%
  hot_col("euro", format = "$0,0.00", language = "de-DE") %>%                             # language changes output of currency
  hot_cols(renderer =                                                                     # HTML/Java code for highlighting cells
             "function(instance, td, row, col, prop, value, cellProperties) {
                Handsontable.renderers.NumericRenderer.apply(this, arguments);
                if (instance.params) {
                    hcols = instance.params.col_highlight
                    hcols = hcols instanceof Array ? hcols : [hcols]
                    hrows = instance.params.row_highlight
                    hrows = hrows instanceof Array ? hrows : [hrows]
                }
                if (instance.params && hcols.includes(col)) td.style.color = 'red';
                if (instance.params && hrows.includes(row)) td.style.background = 'yellow';
                td.style.fontSize = '20px';
            }")
  # hot_cols(renderer =                                                                     # HTML/Java code for highlighting cells
  #            "function(instance, td, row, col, prop, value, cellProperties) {
  #               Handsontable.renderers.NumericRenderer.apply(this, arguments);
  #               if (instance.params) {
  #                   hcols = instance.params.col_highlight
  #                   hcols = hcols instanceof Array ? hcols : [hcols]
  #                   hrows = instance.params.row_highlight
  #                   hrows = hrows instanceof Array ? hrows : [hrows]
  #               }
  #               if (instance.params && hcols.includes(col)) td.style.background = 'red';
  #               if (instance.params && hrows.includes(row)) td.style.background = 'yellow';
  #           }")

#####################

testdf.4 = data.frame(val = 1:10, big = LETTERS[1:10])
col_highlight = c(0, 1)
row_highlight = c(3)

rhandsontable(testdf.4, col_highlight = col_highlight, row_highlight = row_highlight) %>%
  hot_cols(renderer = "
            function(instance, td, row, col, prop, value, cellProperties) {
                Handsontable.renderers.NumericRenderer.apply(this, arguments);
                if (instance.params) {
                    hcols = instance.params.col_highlight
                    hcols = hcols instanceof Array ? hcols : [hcols]
                    hrows = instance.params.row_highlight
                    hrows = hrows instanceof Array ? hrows : [hrows]
                }
                if (instance.params && hcols.includes(col)) td.style.background = 'red';
                if (instance.params && hrows.includes(row)) td.style.background = 'yellow';
            }")
#####################
