volumePlotTab <- function() {
  list(
    fluidRow(
      tabPanel(
        "VolumePlots",
        column(
          width = 3,
          dateInput(
            "volumePlotStart",
            "Start Date:",
            format = "dd/mm/yyyy",
            value = Sys.Date() - 365
          ),
          dateInput(
            "volumePlotEnd",
            "End Date:",
            format = "dd/mm/yyyy",
            value = Sys.Date()
          ),
          actionButton(inputId="volumePlotRefresh", label = "Refresh Plot")
        ),
        column(
          width = 3,
          checkboxGroupInput(
            "volumePlotOrganCheckbox",
            "Organs to Plot",
            choices = organFactors,
            selected = organFactors
          ),
        ),
        column(
          width = 3,
          checkboxGroupInput(
            "volumePlotModalityCheckbox",
            "Modalities to Plot",
            choices = modalityFactors,
            selected = modalityFactors
          ),
        ),
        column(
          width = 3,
          radioButtons(
            "volumePlotDurationRadio",
            "Duration of Plot",
            choices = c(
              "Weekly" = "week",
              "Monthly" = "month",
              "Quarterly" = "quarter",
              "Yearly" = "year"),
            selected = "month"
          )
        ),
        column(
          width = 3,
        ),
        column(
          width = 6,
          tariffComponent()
        )
      )
    ),
    fluidRow(box(
      width = 12,
      plotlyOutput("plotVolume"),
      tableOutput("volumeSummaryTable")
    )),
    detectHeightJS("volumeplots", "plotVolume")
  )
}

volumePlotServer <- function(input, output, session, api, tariff, plots)
{
  filteredRxDoneData <- reactive({
    rxDoneData |>
      filter(Organ %in% input$volumePlotOrganCheckbox) |>
      filter(RxModality %in% input$volumePlotModalityCheckbox) |>
      filter(RxDate >= input$volumePlotStart) |>
      filter(RxDate <= input$volumePlotEnd)
  })
  
  # Note plotly vs. plot gives you the tool tip text
  output$plotVolume <- renderPlotly({
    filteredRxDoneData <- filteredRxDoneData()

    # We need to call this as if the duration radiobutton changes, it otherwise doesn't trigger a replot
    p <- makeRxVolumePlot(filteredRxDoneData, input$volumePlotDurationRadio)
    p <- p + subset(filteredRxDoneData)

    # Work out the tariff
    tariff$theTotalTariff <<- calculateTotalTariff(filteredRxDoneData)

    height <- detectedHeight(input, "plotVolume")

    plots$activePlot <- ggplotly(p, height = height)

    plots$activePlot
  })

  observeEvent(input$volumePlotRefresh, {
    plots$activePlot <- ggplot()
  })

  observe({
    updateCheckboxGroupInput(session, "volumePlotOrganCheckbox", "Organs to Plot",
    choices = api$organFactors,
    selected = api$organFactors
  )
  })

  output$volumeSummaryTable <- renderTable({
    
    volumeData <- filteredRxDoneData()
    
    organCounts <- volumeData |>
      count(Organ, name = "Treated")
    
    bind_rows(
      tibble(
        Organ = "All Organs",
        Treated = nrow(volumeData)
      ),
      organCounts
    ) |>
      rename(
        `Organ Treated` = Organ,
        `Number Treated` = Treated
      )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s",
  align = "lc", width = "50%")
  
  # ? Not sure what this for ?
  finalVolumePlotInput <- reactive({
    volumePlot
  })
}
