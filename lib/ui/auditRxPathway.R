# Audit of the time to treatment referral pathway
auditRxPathwayTab <- function(id = NULL) {
  # if using as a module call NS for ids; otherwise leave as-is
  ns <- if (!is.null(id)) shiny::NS(id) else identity
  
  list(
    tags$head(
      tags$link(rel = "stylesheet", href = "styles.css")
    ),
    fluidRow(tabPanel(
      "AuditPathway",
      column(
        width = 4,
        dateInput(
          "auditDate1",
          "Treatment Start Date:",
          format = "dd/mm/yyyy",
          value = Sys.Date() - 365
        ),
        dateInput(
          "auditDate2",
          "Treatment End Date:",
          format = "dd/mm/yyyy",
          value = Sys.Date()
        ),
        checkboxInput("auditFinancialYearStart", "Financial Year Start", FALSE),
        checkboxInput("auditPrimaryCancersOnly", "Primary Cancers Only", FALSE),
        checkboxInput("auditSplitPrimarySecondary", "Split 1o & 2o Cancers", FALSE)
        
      ),
      column(
        width = 3,
        checkboxGroupInput(
          "organAuditCheckbox",
          "Organs to Audit",
          choices = organFactors,
          selected = organFactors
        ),
      ),
      column(
        width = 3,
        checkboxInput("auditRxPathwayAnonymised", "Anonymise Report", value = TRUE),
        div(
          class = "report-buttons",
          actionButton(ns("buttonRunAuditPathwayReport"), "Generate Audit", class = "btn-primary"),
          downloadButton(ns("buttonAuditPathwayToPDF"), "Report to PDF"),
          downloadButton(ns("buttonAuditPathwayToDoc"), "Report to Doc")
        )
      )
    )),
    wellPanel(
      style = "background: white",
      fluidRow(fluidPage(
        htmlOutput("summaryRefAudit")
      ))
    )
  )
}

# Helper function
getAuditParams <- function(input, currentAuditParams) {
  params <- currentAuditParams()
  
  if (is.null(params)) {
    params <- list(
      audit_start_date              = input$auditDate1,
      audit_end_date                = input$auditDate2,
      audit_financial_year          = input$auditFinancialYearStart,
      audit_primary_cancers_only    = input$auditPrimaryCancersOnly,
      audit_split_primary_secondary = input$auditSplitPrimarySecondary,
      audit_organs                  = input$organAuditCheckbox,
      audit_rx_pathway_anonymised   = input$auditRxPathwayAnonymised
    )
    currentAuditParams(params)
  }
  params
}

auditServer <- function(input, output, session, api, plots)
{
  auditRefresh <- reactiveVal(0)
  rmdAuditFile <- c(Sys.getenv("AUDIT_PATHWAY_RMD"))
  mdAuditFile <- c(Sys.getenv("AUDIT_PATHWAY_MD"))
  currentAuditParams <- reactiveVal(NULL)
  
  # Disable the buttons initially
  shinyjs::disable("buttonAuditPathwayToDoc")
  shinyjs::disable("buttonAuditPathwayToPDF")
  shinyjs::disable("buttonRunAuditPathwayReport")

  #finalRefAuditInput <- reactive({
  #  tryCatch(
  #    {
  #      # Clear the old HTML file if it exists...
  #      if (file.exists(mdAuditFile)) {
  #        showNotification(paste("Cleaning out the old HTML file '", mdAuditFile, "'", sep = ""))
  #        file.remove(mdAuditFile)
  #      }
  #
  #      # This does the knitting bit ready to make the HTML by running the knit function
  #      # This makes the MD file which is basically just HTML in a file, which we then return as includeMarkdown()
  #      sapply(rmdAuditFile, knit, quiet = T)
  #      htmltools::includeMarkdown(mdAuditFile)
  #    },
  #    error = function(errorMessage) {
  #      logger(conditionMessage(errorMessage), T)
  #      showNotification(conditionMessage(errorMessage))
  #      # Choose a return value in case of error
  #      NA
  #    }
  #  )
  #})

  observe({
    updateCheckboxGroupInput(session, "organAuditCheckbox", "Organs to Audit",
      choices = api$organFactors,
      selected = api$organFactors
    )
  })
  
  observeEvent(list(input$auditDate1, input$auditDate2, input$organAuditCheckbox, 
                    input$auditRxPathwayAnonymised, input$auditFinancialYearStart,
                    input$auditPrimaryCancersOnly, input$auditSplitPrimarySecondary),
               { shinyjs::enable("buttonRunAuditPathwayReport") },
               ignoreInit = TRUE
  )
  
  
  observeEvent(input$buttonRunAuditPathwayReport, {
    
    currentAuditParams(list(
      audit_start_date               = input$auditDate1,
      audit_end_date                 = input$auditDate2,
      audit_financial_year           = input$auditFinancialYearStart,
      audit_primary_cancers_only     = input$auditPrimaryCancersOnly,
      audit_split_primary_secondary  = input$auditSplitPrimarySecondary,
      audit_organs                   = input$organAuditCheckbox,
      audit_rx_pathway_anonymised    = input$auditRxPathwayAnonymised
    ))
    
    auditRefresh(auditRefresh() + 1)
    
    shinyjs::enable("buttonAuditPathwayToDoc")
    shinyjs::enable("buttonAuditPathwayToPDF")
    
    showNotification(
      paste0("Generating the audit from file '",
             Sys.getenv("AUDIT_PATHWAY_RMD"), "'...")
    )
    
    plots$activePlot <- NA
  })
  
  output$summaryRefAudit <- renderUI(
  {
    auditRefresh()   # <-- forces re-render every button click
    params <- currentAuditParams()
    req(params)

    # Render into a temporary dir so we don't overwrite app files
    tempReportDir <- tempdir()
    tempRmd <- file.path(tempReportDir, "report.Rmd")
    file.copy(rmdAuditFile, tempRmd, overwrite = TRUE)
  
    params <- currentAuditParams()
    req(params)
  
    # Render to HTML
    render_result <- tryCatch({
      rmarkdown::render(tempRmd,
                        output_format = "html_document",
                        output_dir = tempReportDir,
                        params = params,
                        envir = new.env(parent = globalenv()),
                        quiet = TRUE)
    }, error = function(e) { 
      print(e)
      logger(conditionMessage(e), TRUE); 
      showNotification(conditionMessage(e), type = "error", duration = NULL); 
      return(NULL)
    })
  
    if (is.null(render_result) || !file.exists(render_result)) {
      return(tags$div("Failed to render audit - see notifications for details."))
    }
  
    # Read the rendered HTML and embed in an iframe via srcdoc (avoids includeHTML warning)
    html_text <- paste(readLines(render_result, warn = FALSE), collapse = "\n")
  
    tags$iframe(
      srcdoc = html_text,
      width = "100%",
      height = "900px",
      style = "border:0;")
    }
  )

  output$buttonAuditPathwayToDoc <- downloadHandler(
    filename = Sys.getenv("AUDIT_PATHWAY_DOC"),
    content = function(file) {
      # Copy the report file to a temporary directory before processing it, in
      # case we don't have write permissions to the current working dir (which
      # can happen when deployed).
      tempReportDir <- tempdir()

      tempReport <- file.path(tempReportDir, "report.Rmd")
      file.copy(rmdAuditFile, tempReport, overwrite = TRUE)

      # Set up parameters to pass to Rmd document
      params <- getAuditParams(input, currentAuditParams)
      req(params)

      shinyCatch(
        message(paste(
          "Generating the audit DOC from file '", Sys.getenv("AUDIT_PATHWAY_RMD"),
          sep = ""
        )),
        prefix = ""
      )

      rmarkdown::render(tempReport,
        output_format = "html_document",
        output_dir = tempReportDir,
        params = params,
        envir = new.env(parent = globalenv())
      )

      shinyCatch(
        message("Converting to Microsoft doc"),
        prefix = ""
      )
      pandoc::pandoc_convert(file = file.path(tempReportDir, "report.html"), from = "html", to = "docx", output = file)
      shinyCatch(message(paste0("Created ",file)), prefix = "")
    }
  )

  output$buttonAuditPathwayToPDF <- downloadHandler(
    filename = Sys.getenv("AUDIT_PATHWAY_PDF"),
    content = function(file) {
      tempReportDir <- tempdir()
      tempReport <- file.path(tempReportDir, "report.Rmd")
      file.copy(rmdAuditFile, tempReport, overwrite = TRUE)
      
      params <- getAuditParams(input, currentAuditParams)
      req(params)
      
      shinyCatch(message(paste0("Generating audit PDF from '", Sys.getenv("AUDIT_PATHWAY_RMD"), "'")), prefix = "")
      
      html_file <- rmarkdown::render(
        tempReport,
        output_format = "html_document",
        output_dir    = tempReportDir,
        params        = params,
        envir         = new.env(parent = globalenv())
      )
      
      shinyCatch(message("Converting to PDF via Chrome"), prefix = "")
      
      # pagedown uses Chrome's print engine - fully respects CSS @media print
      pagedown::chrome_print(
        input  = html_file,
        output = file,
        options = list(
          paperWidth  = 8.27,   # A4 portrait width
          paperHeight = 11.69,  # A4 portrait height
          marginTop    = 0.4,
          marginBottom = 0.4,
          marginLeft   = 0.4,
          marginRight  = 0.4,
          printBackground   = TRUE,
          preferCSSPageSize = TRUE
        )
      )
      shinyCatch(message(paste0("Created ",file)), prefix = "")
    }
  
  )
}
