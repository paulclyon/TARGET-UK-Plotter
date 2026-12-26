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
    fluidRow(box(width = 12, plotlyOutput("plotVolume", height = "450px"))),
    fluidRow(box(width = 12, title = "Treatment volume by organ and year",
                 tableOutput("volumeSummaryTable"))),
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
    
    volumeData <- filteredRxDoneData() |>
      filter(!is.na(RxDate)) |>
      mutate(Year = as.character(lubridate::year(RxDate)))
    
    req(nrow(volumeData) > 0)
    
    years <- sort(unique(volumeData$Year))
    
    # One row per organ, one column per year, plus a row total
    byOrgan <- volumeData |>
      count(Organ, Year, name = "Treated") |>
      tidyr::pivot_wider(
        names_from  = Year,
        values_from = Treated,
        values_fill = 0L
      ) |>
      arrange(Organ) |>
      select(Organ, all_of(years)) |>
      mutate(Total = as.integer(rowSums(across(all_of(years)))))
    
    # Column totals (per year and grand total), shown as the last row
    totals <- byOrgan |>
      summarise(across(all_of(c(years, "Total")), sum)) |>
      mutate(Organ = "All Organs")
    
    bind_rows(byOrgan, totals) |>
      select(Organ, everything()) |>
      rename(`Organ Treated` = Organ)
    
  }, striped = TRUE, bordered = TRUE, spacing = "s",
  align = "l", width = "80%")

}
