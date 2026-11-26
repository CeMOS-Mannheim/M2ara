mainTab <- function(defaults) {
  #### Main tab ####
  tabPanel("Main",
           tags$head(
             tags$style('
    ul.nav-pills{
      display: flex !important;
      font-size: 80%
    }')
           ),
    tabsetPanel(type = "pills",
                # curve and peak plot
                tabPanel("Curve",
                         fluidRow(
                           column(2,
                                  div(
                                    selectInput(inputId = "errorbars",
                                                label = "Errorbars",
                                                choices = c("None" = "none",
                                                            "Std. Dev." = "sd",
                                                            "SEM" = "sem"),
                                                selected = defaults$errorbars,
                                                multiple = FALSE),
                                    style = "width:70%"
                                  )
                           ),
                           column(1,
                                  downloadButton(outputId = "downloadPlot",
                                                 label = "Save plot",
                                                 style='padding:6px; font-size:80%; margin-top:28px',
                                                 icon = icon("download"))
                           ),
                           column(2,
                                  downloadButton(outputId = "exportRun",
                                                 label = "Export results (ZIP)",
                                                 style='padding:6px; font-size:80%; margin-top:28px',
                                                 icon = icon("file-zipper"))
                           ),
                           column(3,
                                  div(
                                    checkboxInput(inputId = "showPeaks",
                                                  label = "Show peaks",
                                                  value = defaults$showPeaks),
                                    style = "margin-top: 28px"
                                  )
                           ),
                           column(3,
                                  div(
                                    checkboxInput(inputId = "normalizeCompare",
                                                  label = "Normalize curves",
                                                  value = FALSE),
                                    style = "margin-top: 28px"
                                  )
                           ),
                           column(2,
                                  sliderInput(inputId = "zoom",
                                              label = "m/z range",
                                              min = 0.1,
                                              max = 25,
                                              value = defaults$zoom,
                                              ticks = FALSE))
                         ),
                         column(6,
                                plotlyOutput('curve') %>%
                                  withSpinner(color="#0dc5c1")),
                         column(6,
                                uiOutput('peakUi') %>%
                                  withSpinner(color="#0dc5c1")),
                ),
                tabPanel("Metrics",
                         fluidRow(
                           column(2,
                                  div(
                                    selectInput(inputId = "metric",
                                                label = "Metric",
                                                choices = c("CRS",
                                                            "FZ",
                                                            "FV",
                                                            "FS",
                                                            "log2FC",
                                                            "pEC50"),
                                                selected = if (!is.null(defaults$metric)) defaults$metric else "CRS",
                                                multiple = FALSE),
                                    style = "width:70%"
                                  )
                           )
                         ),
                         column(12,
                                plotlyOutput("scorePlot") %>%
                                  withSpinner(color="#0dc5c1"))
                )
    ),
    hr(),
    fluidRow(
      column(12,
             fluidRow(
               column(12, style = "padding: 4px 0; display: flex;
                                   align-items: center; gap: 8px;",
                      actionButton(inputId = "clearSelection",
                                   label = "Deselect all",
                                   icon = icon("square-check"),
                                   style = 'padding:2px 8px; font-size:75%'),
                      # search and filter belong to the app, so their text survives
                      # when the table is rendered again (e.g. after fitting
                      # another model)
                      div(style = "margin-left: auto; display: flex; align-items: center; gap: 4px;",
                          tags$label("Search", `for` = "mzTableSearch",
                                     style = "margin: 0; font-weight: normal; font-size: 75%;"),
                          div(style = "width: 150px;",
                              textInput(inputId = "mzTableSearch", label = NULL,
                                        width = "100%",
                                        placeholder = "m/z, model ...")),
                          actionButton(inputId = "mzTableSearchClear", label = NULL,
                                       icon = icon("xmark"),
                                       style = 'padding:2px 6px; font-size:75%',
                                       title = "Clear the search"),
                          actionButton(inputId = "mzTableFilterClear", label = NULL,
                                       icon = icon("filter-circle-xmark"),
                                       style = 'padding:2px 6px; font-size:75%',
                                       title = "Clear all column filters")
                      )
               )
             ),
             # one field per column, like the filter row of the table before:
             # "306" contains, "> 0.7" larger, "800-1000" between
             fluidRow(
               column(12, style = "display: flex; gap: 4px; align-items: flex-end; padding: 0 0 4px 0;",
                      lapply(resultFilterColumns(), function(column) {
                        div(style = "flex: 1 1 0; min-width: 60px;",
                            tags$label(column, `for` = paste0("mzFilter_", column),
                                       style = paste("margin: 0; font-weight: normal;",
                                                     "font-size: 70%; color: #555;")),
                            textInput(inputId = paste0("mzFilter_", column),
                                      label = NULL, width = "100%",
                                      placeholder = "All"))
                      })
               )
             ),
             fluidRow(
               reactable::reactableOutput("mzTable") %>%
                 withSpinner(color="#0dc5c1")
             )
      )
    ),
    width = 9)
}
