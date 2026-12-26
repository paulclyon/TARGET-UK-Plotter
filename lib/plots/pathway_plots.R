# ---------------------------------------------------------------------------
# Time to Treatment plot style
#   TRUE  = "modern": one panel per interval (Ref to DTT, DTT to Treatment,
#           Ref to Treatment, clock stops), with rings drawn around the points
#           affected by a clock stop (purple = pre-DTT, blue = post-DTT).
#   FALSE = "classic": every series overlaid on a single panel.
# This is read each time the plot is built, so it can be changed at run time
# (e.g. useModernRxDonePlot <<- isTRUE(input$modernRxDonePlot) in app.R).
# ---------------------------------------------------------------------------
useModernRxDonePlot <- TRUE

# Populate monthlyRxWaitData which is basically a list of patients on the waiting list each month
processMonthlyRxWaitingList <- function(startDate, endDate, organs) {
  id <- showNotification("Generating treatment waiting list...", type="message", duration=NULL) # Don't auto expire
  
  rxWaitData.filtered <- rxWaitData %>% filter(Organ %in% organs)
  rxDoneData.filtered <- rxDoneData %>% filter(Organ %in% organs)
  
  # Guard: if no data for these organs, leave monthlyRxWaitData as-is and return (this is needed for first rendering when data frame is still empty)
  if (nrow(rxWaitData.filtered) == 0 && nrow(rxDoneData.filtered) == 0) {
    removeNotification(id)
    return(invisible(NULL))
  }
  
  firstRefDate <- min(c(rxWaitData.filtered$RefDate, rxDoneData.filtered$RefDate), na.rm = T)
  lastRefDate <- max(c(rxWaitData.filtered$RefDate, rxDoneData.filtered$RefDate), na.rm = T)
  
  if (isConvertibleToDate(endDate)) lastRefDate <- min(lastRefDate, convertToDate(endDate))
  
  # Combine the rxDone and rxWait data frames into allDates data frame
  allRefDates <- c(rxDoneData$RefDate, rxWaitData$RefDate)
  allRxDates <- c(rxDoneData$RxDate, rep(NA, length(rxWaitData$RefDate)))
  allOrgans <- c(rxDoneData$Organ, rxWaitData$Organ)
  allDates <- data.frame(refDate = allRefDates, rxDate = allRxDates, Organ = allOrgans)
  
  # Loose records with ref date of NA or outside the end date bound provided, if provided
  allDates <- allDates %>% filter(!is.na(refDate))
  if (isConvertibleToDate(endDate)) allDates <- allDates %>% filter(refDate <= convertToDate(endDate))
  
  # Filter out only the organs we are interested in
  if (length(organs) > 0) {
    allDates <- allDates %>% filter(Organ %in% organs)
  }
  
  # Go through each month for which we have referral data one by one
  monthlyWaitingListDates <- c()
  monthlyCounts <- c()
  type <- c()
  
  monthlyWaitingTotal <- c()
  monthlyRefAndRxd <- c()
  
  if (nrow(allDates) > 0) {
    waitingListCount <- 0
    monthSpan <- interval(firstRefDate, lastRefDate) %/% months(1) + 1
    for (m in 1:monthSpan) {
      lastMonthsDate <- convertToDate(format(min(allDates$refDate) %m+% months(m - 1), "01-%m-%Y"))
      thisMonthsDate <- convertToDate(format(min(allDates$refDate) %m+% months(m), "01-%m-%Y"))
      refCount <- 0
      rxCount <- 0
      
      for (j in seq_len(nrow(allDates))) {
        if (allDates$refDate[j] >= lastMonthsDate && allDates$refDate[j] < thisMonthsDate) {
          refCount <- refCount + 1
          waitingListCount <- waitingListCount + 1
        }
        if (!is.na(allDates$rxDate[j]) && allDates$rxDate[j] >= lastMonthsDate && allDates$rxDate[j] < thisMonthsDate) {
          rxCount <- rxCount + 1
          waitingListCount <- waitingListCount - 1
        }
      }
      monthlyWaitingListDates <- c(monthlyWaitingListDates, rep(convertToDate(lastMonthsDate), 2))
      monthlyCounts <- c(monthlyCounts, c(refCount, rxCount))
      type <- c(type, c("Referred", "Treated"))
      
      monthlyWaitingTotal <- c(monthlyWaitingTotal, c(0, waitingListCount))
    }
  }
  
  monthlyRxWaitData <<- data.frame(
    MonthStart = asDateWithOrigin(monthlyWaitingListDates),
    Counts = monthlyCounts,
    Type = type,
    OnWaitingList = monthlyWaitingTotal
  )
  
  # We could filter upfront like endDate, but it won't account for referrals
  # made before the cut-off start date. This is an important offset as it
  # affects everything moving forward and would underrepresent the true
  # waiting list. Hence, we only filter the ones at the start once we have
  # the referral data.
  startPlotDate <- floor_date(convertToDate(startDate), unit = "month") - as.difftime(1, units = "days")
  removeNotification(id)
  if (isConvertibleToDate(startDate)) monthlyRxWaitData <<- monthlyRxWaitData %>% filter(MonthStart >= startPlotDate)
}

makeRxDonePlot <- function(startDate, endDate, organs,
                           modern = isTRUE(get0("useModernRxDonePlot", ifnotfound = TRUE))) {
  # Filter the dates and organs
  rxDoneData.filtered <- rxDoneData
  
  if (isConvertibleToDate(startDate)) {
    rxDoneData.filtered <- rxDoneData.filtered %>% filter(RxDate >= convertToDate(startDate))
  }
  
  if (isConvertibleToDate(endDate)) {
    rxDoneData.filtered <- rxDoneData.filtered %>% filter(RxDate <= convertToDate(endDate))
  }
  
  if (length(organs) > 0) {
    rxDoneData.filtered <- rxDoneData.filtered %>% filter(Organ %in% organs)
  }
  
  if (is.null(nrow(rxDoneData.filtered))) {
    rxdonePlot <<- NA
    return(rxdonePlot)
  }
  
  rxdonePlot <<- commonRxDonePlot(rxDoneData.filtered, modern = modern) +
    labs(title = paste0("Time to Treatment (Generated ", format(Sys.time(), "%a %b %d %Y %X"), ")")) +
    theme(plot.title = element_text(size = 10))
  
  rxdonePlot
}

commonRxDonePlotClassic <- function(filteredData, pointSize = 1, legend.position = "bottom") {
  donePlot <- ggplot(filteredData, aes(x = RxDate, text = paste(ID, " (", Organ, ")\n", ClockStopWhy, sep = ""))) +
    geom_point(aes(y = Ref_DTT, color = "Ref to DTT"), size = pointSize) +
    geom_point(aes(y = DTT_Rx, color = "DTT to Rx"), size = pointSize) +
    geom_point(aes(y = Ref_RxDone, color = "Ref to Rx"), size = pointSize) +
    geom_point(aes(y = ClockStopDaysPreDTT, color = "Clock Stops Pre-DTT"), size = pointSize) +
    geom_point(aes(y = ClockStopDaysPostDTT, color = "Clock Stops Post-DTT"), size = pointSize) +
    theme(legend.position = legend.position) +
    scale_color_manual(values = c(
      "Ref to DTT"           = "red",
      "DTT to Rx"            = "yellow",
      "Ref to Rx"            = "green",
      "Clock Stops Pre-DTT"  = "purple",
      "Clock Stops Post-DTT" = "cyan",
      "Operator1"            = "blue",
      "Waiting List"         = "orange"
    )) +
    guides(color = guide_legend("Treated Patients:\n", position = "right"), ) +
    labs(y = "Number of Days") +
    scale_x_date(date_breaks = "month", date_labels = "%b-%y") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  donePlot
}

# `text` is a plotly-only aesthetic (used for the hover tooltips), so ggplot2
# warns "Ignoring unknown aesthetics: text" when the layers are built. It is
# harmless; mute just that one message.
muteTextAesWarning <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl("unknown aesthetics: text", conditionMessage(w), fixed = TRUE)) {
      invokeRestart("muffleWarning")
    }
  })
}

# Modern version of the Time to Treatment plot (matches the audit report)
commonRxDonePlotModern <- function(filteredData, pointSize = 1, legend.position = "bottom") {
  panelLevels <- c("Ref to DTT", "DTT to Treatment", "Ref to Treatment",
                   "Clock stops (days stopped)")
  
  plotData <- filteredData |>
    dplyr::transmute(
      ID, Organ,
      Why      = dplyr::coalesce(as.character(ClockStopWhy), ""),
      RxDate   = as.Date(RxDate),
      stopPre  = dplyr::coalesce(abs(ClockStopDaysPreDTT), 0) > 0,
      stopPost = dplyr::coalesce(abs(ClockStopDaysPostDTT), 0) > 0,
      `Ref to DTT`           = Ref_DTT,
      `DTT to Treatment`     = DTT_Rx,
      `Ref to Treatment`     = Ref_RxDone,
      `Clock Stops Pre-DTT`  = abs(ClockStopDaysPreDTT),
      `Clock Stops Post-DTT` = abs(ClockStopDaysPostDTT)
    ) |>
    tidyr::pivot_longer(-c(ID, Organ, Why, RxDate, stopPre, stopPost),
                        names_to = "series", values_to = "days") |>
    # negative intervals are data errors; zero-day clock stops are not stops
    dplyr::filter(!is.na(days), days >= 0, !(grepl("Clock", series) & days == 0)) |>
    dplyr::mutate(
      panel   = factor(dplyr::if_else(grepl("Clock", series), panelLevels[4], series),
                       levels = panelLevels),
      tooltip = paste0(ID, " (", Organ, ")\n", Why)
    )
  
  if (nrow(plotData) == 0) {
    return(ggplot() + labs(y = "Number of Days"))
  }
  
  # rings round the points affected by a clock stop
  ringsPre  <- dplyr::filter(plotData, stopPre,
                             series %in% c("Ref to DTT", "Ref to Treatment"))
  ringsPost <- dplyr::filter(plotData, stopPost,
                             series %in% c("DTT to Treatment", "Ref to Treatment"))
  
  # the three waiting-time panels share one y range; clock stops have their own
  waitMax <- max(plotData$days[!grepl("Clock", plotData$series)], 0)
  sameScale <- tibble::tibble(
    panel  = factor(panelLevels[1:3], levels = panelLevels),
    RxDate = min(plotData$RxDate),
    days   = waitMax
  )
  
  muteTextAesWarning(ggplot(plotData, aes(x = RxDate, y = days)) +
                       geom_blank(data = sameScale, aes(x = RxDate, y = days), inherit.aes = FALSE) +
                       geom_point(aes(colour = series, text = tooltip), size = 1 * pointSize) +
                       geom_point(data = ringsPre, aes(text = tooltip),
                                  shape = 1, size = 3.2 * pointSize, stroke = 0.5, colour = "purple") +
                       geom_point(data = ringsPost, aes(text = tooltip),
                                  shape = 1, size = 4.2 * pointSize, stroke = 0.5, colour = "deepskyblue") +
                       facet_wrap(~panel, ncol = 1, scales = "free_y") +
                       scale_colour_manual(
                         name = "Treated Patients:",
                         values = c("Ref to DTT" = "red", "DTT to Treatment" = "goldenrod2",
                                    "Ref to Treatment" = "green3", "Clock Stops Pre-DTT" = "purple",
                                    "Clock Stops Post-DTT" = "deepskyblue")
                       ) +
                       scale_x_date(date_breaks = "month", date_labels = "%b-%y") +
                       labs(subtitle = "Circles mark clock stops: purple = pre-DTT, blue = post-DTT",
                            x = "Treatment Date", y = "Number of Days") +
                       theme(axis.text.x = element_text(angle = 45, hjust = 1),
                             legend.position = legend.position))
}

# Dispatcher used by the GUI (makeRxDonePlot) and the report: picks the
# classic or modern style from the useModernRxDonePlot switch at the top.
commonRxDonePlot <- function(filteredData, pointSize = 1, legend.position = "bottom",
                             modern = isTRUE(get0("useModernRxDonePlot", ifnotfound = TRUE))) {
  if (modern) {
    commonRxDonePlotModern(filteredData, pointSize, legend.position)
  } else {
    commonRxDonePlotClassic(filteredData, pointSize, legend.position)
  }
}

makeRxWaitPlot <- function(startDate, endDate, organs) {
  # Filter the dates and organs
  rxWaitData.filtered <- rxWaitData
  
  if (isConvertibleToDate(startDate)) {
    rxWaitData.filtered <- rxWaitData.filtered %>% filter(RefDate >= convertToDate(startDate))
  }
  
  if (isConvertibleToDate(endDate)) {
    rxWaitData.filtered <- rxWaitData.filtered %>% filter(RefDate <= convertToDate(endDate))
  }
  
  if (length(organs) > 0) {
    rxWaitData.filtered <- rxWaitData.filtered %>% filter(Organ %in% organs)
  }
  
  if (is.null(nrow(rxWaitData.filtered))) {
    rxwaitPlot <<- ggplot()
    return(rxwaitPlot)
  }
  
  # FIXME: the issue is here if two are referred on same day then they are plotted exactly on top of each other
  # There are different librarys to handle it including jitter, but I had no success
  # The next best work around is to make opacification 0.3 with alpha,
  # so you know if there is one hiding, but tooltiptext doesn't show other PtID
  rxwaitPlot <<- rxWaitData.filtered |>
    ggplot(aes(
      x = RefDate,
      text = paste(ID, " (", Organ, ")\n", ClockStopWhy, sep = "")
    )) +
    geom_point(aes(y = Ref_DTT, colour = "Days to DTT", alpha = 0.2), size = 1) +
    geom_point(aes(y = DaysWaiting, colour = "Days Waiting", alpha = 0.2), size = 1) +
    geom_point(aes(y = ClockStopDaysPreDTT, color = "Clock Stops Pre-DTT"), size = 1) +
    geom_point(aes(y = ClockStopDaysPostDTT, color = "Clock Stops Post-DTT"), size = 1) +
    theme(legend.position = "bottom") +
    scale_color_manual(values = c(
      "Days to DTT"          = "blue",
      "Days Waiting"         = "red",
      "Clock Stops Pre-DTT"  = "purple",
      "Clock Stops Post-DTT" = "cyan"
    )) +
    guides(color = guide_legend("Patients with DTT:\n")) +
    labs(y = "Number of Days") +
    labs(title = paste0("Time on Waiting List (Generated ", format(Sys.time(), "%a %b %d %Y %X"), ")")) +
    theme(plot.title = element_text(size = 10)) +
    scale_x_date(date_breaks = "month", date_labels = "%b-%y") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  rxwaitPlot
}

# Plot type is a switch to make this more efficient!
makeOperatorPlot <- function(startDate, endDate, organs) {
  # Create a custom color scale/palette
  # There are 11 colours in the Spectral palette but if we have more than 11 operators,
  # we need to interpolate new colours hence the colour ramp
  opColors <- colorRampPalette(brewer.pal(11, "Spectral"))(length(operator1Factors))
  names(opColors) <- operator1Factors
  opColScale <- scale_fill_manual(name = "Operators", values = opColors)
  
  # The operatorPlot gets subsetted to a single operator in app.R
  operatorPlot <<- ggplot(rxDoneData, aes(
    x = lubridate::floor_date(RxDate, "month"), fill = Operator1,
    text = paste(
      ID, "-", RxDate, "\n",
      paste("Operators: ", Operator1, Operator2, Operator3), "\n",
      paste("Anaesthetists: ", Anaesthetist1, Anaesthetist2, Anaesthetist3)
    )
  )) +
    geom_bar() +
    theme(axis.text.x = element_text(angle = 45, vjust = 0.5, hjust = 1)) +
    # We want an integer y-axis with up to 100  ticks after which y>100 is tickless
    scale_y_continuous(breaks = seq(0, 100, by = 1)) +
    labs(x = "Date", y = "Ablation Count") +
    labs(title = paste0("Primary Operator Logbook (Generated ", format(Sys.time(), "%a %b %d %Y %X"), ")")) +
    theme(plot.title = element_text(size = 10)) +
    theme(legend.position = "bottom") +
    opColScale
  
  operatorPlot
}

makeWaitingListPlot <- function(startDate, endDate, organs) {
  processMonthlyRxWaitingList(startDate, endDate, organs)
  
  if (is.null(monthlyRxWaitData) || nrow(monthlyRxWaitData)==0) {
    monthlyWaitingPlot <<- ggplot()
    return(monthlyWaitingPlot)
  }
  
  monthlyWaitingPlotColors <<- c(
    "Waiting Total"    = "red",
    "Referred"         = "orange",
    "Treated"          = "green"
  )
  
  monthlyRxWaitData <- monthlyRxWaitData |> dplyr::filter(!is.na(MonthStart))
  
  # FIXME: Works well but when running from the app (not command line)
  # I get the following warning which I don't know how to fix:
  #  Warning: 'bar' objects don't have these attributes: 'mode'
  
  monthlyWaitingPlot <<- ggplot() +
    geom_line(
      data = filter(monthlyRxWaitData, Type == "Treated"),
      aes(x = MonthStart, y = OnWaitingList, color = "Waiting Total")
    ) +
    geom_point(
      data = filter(monthlyRxWaitData, Type == "Treated"),
      aes(x = MonthStart, y = OnWaitingList, color = "Waiting Total"), size = 1
    ) +
    geom_bar(
      data = monthlyRxWaitData,
      aes(fill = Type, x = MonthStart, y = Counts),
      stat = "identity",
      alpha = 0.75,
      just = 0,
      position = "dodge2"
    ) +
    scale_fill_manual(values = c("gray", "lightgreen")) +
    scale_x_date(date_breaks = "month", date_labels = "%b-%y") +
    geom_vline(
      xintercept = Sys.Date(),
      color = "purple", linetype = "dotted", size = 0.5
    ) +
    guides(color = guide_legend("Waiting List by Month:\n")) +
    labs(title = paste0("Monthly Treatment Waiting List (Generated ", format(Sys.time(), "%a %b %d %Y %X"), ")")) +
    theme(plot.title = element_text(size = 10)) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  monthlyWaitingPlot
}