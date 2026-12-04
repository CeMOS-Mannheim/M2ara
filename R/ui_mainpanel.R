appMainPanel <- function(defaults) {
  m <- mainPanel(
    shiny::tabsetPanel(type = "tabs",
                       mainTab(defaults),
                       qcTab(defaults),
                       pcaTab(defaults),
                       clustTab(defaults),
                       #### Settings ####
                       tabPanel("Settings",
                                div(class = "m2ara-group", style = "margin-bottom: 10px;",
                                    div(class = "m2ara-group-title", "Settings"),
                                    fluidRow(
                                      column(3,
                                             createActionButton(inputId = "saveSettings",
                                                                label = "Save settings",
                                                                icon = "floppy-disk"),
                                             tags$div(
                                               tags$small(textOutput("settingsInfo")),
                                               style = "margin-top: 4px; color: #777;"
                                             )
                                      ),
                                      column(3,
                                             numericInput(inputId = "halfWindowSize",
                                                          label = "Peak window size",
                                                          value = defaults$halfWindowSize,
                                                          min = 1,
                                                          max = 100,
                                                          width = "100%")
                                      ),
                                      column(3,
                                             selectInput(inputId = "peakMethod",
                                                         label = "Peak method",
                                                         choices = c("SuperSmoother", "MAD"),
                                                         selected = defaults$peakMethod,
                                                         width = "100%")
                                      ),
                                      column(3,
                                             checkboxInput(inputId = "checkEmpty",
                                                          label = "Exclude empty spectra",
                                                          value = defaults$checkEmpty)
                                      )
                                    )
                                ),
                                div(class = "m2ara-group", style = "margin-bottom: 10px;",
                                    div(class = "m2ara-group-title", "Curve fitting"),
                                    fluidRow(
                                      column(4,
                                             selectInput(inputId = "fitModel",
                                                         label = "Model",
                                                         choices = c("prefer 4PL" = "prefer4PL",
                                                                     "best fit (AIC)" = "best"),
                                                         selected = defaults$fitModel,
                                                         width = "100%") %>%
                                               helper(type = "markdown", content = "fitmodel")
                                      )
                                    )
                                ),
                                div(class = "m2ara-group", style = "margin-bottom: 10px;",
                                    div(class = "m2ara-group-title", "Cache and sharing"),
                                    fluidRow(
                                      column(3,
                                             div(class = "m2ara-action",
                                                 actionButton("clearCache",
                                                              "Clear result cache",
                                                              icon = icon("trash"),
                                                              style = 'padding:6px; font-size:80%'),
                                                 tags$div(
                                                   tags$small(textOutput("cacheInfo")),
                                                   style = "margin-top: 4px; color: #777;"
                                                 ))
                                      ),
                                      column(3,
                                             div(class = "m2ara-action",
                                                 actionButton("forceProcess",
                                                              "Read files again (ignore cache)",
                                                              icon = icon("rotate"),
                                                              style = 'padding:6px; font-size:80%'))
                                      ),
                                      column(3,
                                             div(class = "m2ara-action",
                                                 actionButton("copyLink",
                                                              "Copy link to this view",
                                                              icon = icon("link"),
                                                              style = 'padding:6px; font-size:80%'))
                                      ),
                                      column(3,
                                             div(class = "m2ara-action",
                                                 tags$div(style = "display: flex; gap: 4px;",
                                                          tags$input(id = "m2araOpenInput", type = "text",
                                                                     `aria-label` = "Open shared view",
                                                                     placeholder = "paste a share link",
                                                                     style = "flex: 1; font-size: 80%;"),
                                                          tags$button(id = "m2araOpenButton", type = "button",
                                                                      class = "btn btn-default btn-sm", "Open")))
                                      )
                                    )
                                ),
                                div(class = "m2ara-group", style = "margin-bottom: 10px;",
                                    div(class = "m2ara-group-title", "Log"),
                                    fluidRow(
                                      column(3,
                                             div(class = "m2ara-action",
                                                 downloadButton("downloadLog",
                                                                "Download log",
                                                                icon = icon("file-lines"),
                                                                style = 'padding:6px; font-size:80%'),
                                                 tags$div(
                                                   tags$small(textOutput("logInfo")),
                                                   style = "margin-top: 4px; color: #777;"
                                                 ))
                                      ),
                                      column(9,
                                             tags$p(
                                               style = "font-size: 85%; color: #777; margin-bottom: 0;",
                                               paste("M2ara writes one log file per start: the settings",
                                                     "it loaded, what a run did and why it stopped.",
                                                     "It contains no data, only what the app did - attach",
                                                     "it to a bug report.")
                                             ))
                                    )
                                )
                       ),
                       #### Manual tab ####
                       tabPanel("Manual",
                                withMathJax(htmltools::HTML(
                                  markdown::markdownToHTML(
                                    system.file("manual.md", package = "M2ara"),
                                    fragment.only = TRUE
                                  )
                                )))
    )
  )
  return(m)
}
