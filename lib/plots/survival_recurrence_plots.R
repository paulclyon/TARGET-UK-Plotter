filterPatientData <- function(
    strStart,
    strEnd,
    selectedOrgans,
    selectedDiagnosisType,
    selectedSubtypes,
    selectedGenders,
    selectedModality = "All",
    minTumourSize = NULL,
    maxTumourSize = NULL
)
{
  start <- as.Date(strStart, format="%d/%m/%Y")
  end   <- as.Date(strEnd, format="%d/%m/%Y")
  
  filteredData <- cancerPerPatientData |>
    filter(between(FirstRxDate, start, end)) |>
    filter(Gender %in% selectedGenders)
  
  if (!("All" %in% selectedOrgans))
  {
    filteredData <- filteredData |>
      filter(Organ %in% selectedOrgans)
  }
  
  if (selectedDiagnosisType != "All")
  {
    filteredData <- switch(
      substring(selectedDiagnosisType,1,1),
      "P" = filteredData |> filter(DiagnosisType=="P", Diagnosis1o %in% selectedSubtypes),
      "S" = filteredData |> filter(DiagnosisType=="S", Diagnosis2o %in% selectedSubtypes),
      "B" = filteredData |> filter(DiagnosisType=="B", DiagnosisBn %in% selectedSubtypes),
      "U" = filteredData |> filter(DiagnosisType=="U", DiagnosisUn %in% selectedSubtypes),
      filteredData   # fallback: no recognised diagnosis code, leave data untouched rather than silently becoming NULL
    )
  }
  
  if (!is.null(minTumourSize) &&
      !is.null(maxTumourSize))
  {
    filteredData <- filteredData |>
      filter(is.na(MaxTumourSize) |
               between(MaxTumourSize,
                       minTumourSize,
                       maxTumourSize))
  }
  
  if (!("All" %in% selectedModality))
  {
    filteredData <- filteredData |>
      filter(
        Reduce(
          `|`,
          lapply(selectedModality, function(m)
            grepl(m, RxModalities, fixed = TRUE)
          )
        )
      )
  }
  
  filteredData
}

applyIgnoreFirstLTP <- function(filteredData)
{
  for (i in which(
    !is.na(filteredData$TimeLTPF) &
    filteredData$StatusLTPF == 2))
  {
    ptID    <- filteredData$ID[i]
    ptOrgan <- filteredData$Organ[i]
    
    ltpDates <- cancerPerLesionData$LTPDate[
      cancerPerLesionData$PtID == ptID &
        !is.na(cancerPerLesionData$LTPDate)
    ]
    
    if (length(ltpDates) == 0)
      next
    
    firstLtpDt <- min(ltpDates)
    
    laterRxCount <- length(unique(
      cancerPerLesionData$RxNo[
        cancerPerLesionData$PtID == ptID &
          cancerPerLesionData$Organ == ptOrgan &
          !is.na(cancerPerLesionData$RxDate) &
          cancerPerLesionData$RxDate > firstLtpDt
      ]
    ))
    
    if (laterRxCount == 1)
    {
      filteredData$StatusLTPF[i] <- 1
      
      if (filteredData$Deceased[i] == 0)
      {
        filteredData$StatusLTPFOS[i]  <- 1
        filteredData$StatusLTPFCSS[i] <- 1
      }
    }
  }
  filteredData
}

noDataPlot <- function(msg = "No data available for selected filters")
{
  ggplot() +
    annotate(
      "text",
      x = 0.5,
      y = 0.5,
      label = msg,
      size = 6,
      hjust = 0.5
    ) +
    theme_void()
}

makeSurvivalPlot <- function(strStart, strEnd, minMonthsFollowup = 0, maxYearsFollowup = 5, selectedOrgans, selectedDiagnosisType, selectedSubtypes, selectedGenders, selectedModality = "All", survivalType, ignoreFirstLTP = FALSE, minTumourSize = NULL, maxTumourSize = NULL, publicationReady = FALSE)
{
    
  # Filter the data using helper function
  filteredSurvivalData <- filterPatientData(
    strStart,
    strEnd,
    selectedOrgans,
    selectedDiagnosisType,
    selectedSubtypes,
    selectedGenders,
    selectedModality,
    minTumourSize,
    maxTumourSize
  )

  # This is the bit where we think about the number of Rx (ablations) before we call LR
  # So if LTPCountMax is just 1, we dont count it as real LR if ignoreFirstLTP is TRUE
  # A way to do this is to change the StatusLTPF/LTPFOS/LTPFCSS column status to 1 for all those recurring after just 1 Rx, if not deceased, as follows
  if (ignoreFirstLTP)
    filteredSurvivalData <- applyIgnoreFirstLTP(filteredSurvivalData)
  
  # Get rid of anything which doesn't have the necessary recurrence data, so that we know if its going to be an empty fit before we fit it
  #filteredSurvivalData <- filteredSurvivalData |>
  #  filter(!is.na(TimeLTPF), !is.na(StatusLTPF))
  # -- this is specific to the radiobutton
  
  # If no rows to plot, let the user know there is no data
  if (nrow(filteredSurvivalData) == 0) {
    return(list(noDataPlot(), NULL))
  }
  
  # Censoring = 1=censored, 2=dead - 
  # The sample is censored in that you only know that the individual survived up to the loss to followup,
  # but you don't know anything about survival after that. I used to have 0=alive, but this isn't recognised
  # See https://thriv.github.io/biodatasci2018/r-survival.html
  #survivalFit         <- survfit(Surv(Time, Status)~1,     data = filteredSurvivalData)
  #survivalFit         <- survfit(Surv(Time, Status)~Sex,   data = filteredSurvivalData)
  
  # Switch on the radiobutton for Survival Type
  if (survivalType == 0)  # This is plain old overall survival
  {
    survivalFit        <- ggsurvfit::survfit2(Surv(TimeSurvival, StatusOverallSurvival)~Organ, 
                                              data = filteredSurvivalData,
                                              start.time = 0) # The start.time avoids error messages when the last imaging date is before 1st Rx date (captured elswhere as data integrity)
    titleStr           <- "Overall Survival"
    
  }
  else if (survivalType == 1) # This is cancer specific survival
  {
    survivalFit        <- ggsurvfit::survfit2(Surv(TimeSurvival, StatusCancerSpecificSurvival)~Organ,
                                              data = filteredSurvivalData,
                                              start.time = 0) # The start.time avoids error messages when the last imaging date is before 1st Rx date (captured elswhere as data intergrity)
    titleStr           <- "Cancer Specific Survival"
    
  }
  else if (survivalType == 2)  # This is LTPF overall survival
  {
    survivalFit        <- ggsurvfit::survfit2(Surv(TimeLTPFOS, StatusLTPFOS)~Organ,
                                              data = filteredSurvivalData,
                                              start.time = 0) # The start.time avoids error messages when the last imaging date is before 1st Rx date (captured elswhere as data intergrity)
    
    if (isTRUE(publicationReady))
    {
      titleStr          <- "LTP-Free Overall Survival"
      if (ignoreFirstLTP) titleStr <- paste0(titleStr, "*")
    }
    else
    {
      titleStr         <- paste0("LTP-Free Overall Survival (ignore first LTP=",ignoreFirstLTP,")")
    }
  }
  else if (survivalType == 3)  # This is LTPF cancer specific survival
  {
    survivalFit        <- ggsurvfit::survfit2(Surv(TimeLTPFCSS, StatusLTPFCSS)~Organ,
                                              data = filteredSurvivalData,
                                              start.time = 0) # The start.time avoids error messages when the last imaging date is before 1st Rx date (captured elswhere as data intergrity)

    if (isTRUE(publicationReady))
    {
      titleStr         <- "LTP-Free Cancer Specific Survival"
      if (ignoreFirstLTP) titleStr <- paste0(titleStr, "*")
    }
    else
    {
      titleStr         <- paste0("LTP-Free Cancer Specific Survival (ignore first LTP=",ignoreFirstLTP,")")
    }
  }
  
  # When only one organ is present, ggsurvfit's default single-level set the colour to red not boring gray!
  organLevels <- unique(filteredSurvivalData$Organ)
  organLevels <- organLevels[!is.na(organLevels)]
  singleGroupColour <- if (length(organLevels) == 1) {
    setNames("red", organLevels[1])
  } else {
    NULL
  }
  
  # So if there is only one organ there is no strata name, but we want strata name to be e.g. kidney, so force it for curve colour
  if (length(organLevels) == 1 && is.null(survivalFit$strata)) {
    survivalFit$strata <- structure(
      length(survivalFit$n),
      names = organLevels[1]
    )
  }
  
  # Original method but don't know how to change risk table to just e.g. 5 follow-up years
  #survivalPlot         <- ggsurvplot(survivalFit,
  #                                   ylab = "Probability",
  #                                   xlab = titleStr,   risk.table = TRUE,
  #                                   ggtheme = theme(plot.title = element_text(hjust = 0.5)))
  #survivalPlot$plot    <- survivalPlot$plot + coord_cartesian(xlim = c(0, maxYearsFollowup))
  #survivalPlot
  
  # Newwer method, which requires survfit2 wrapper rather than survfit, and allows maxYears on plot + table
  year_breaks <- seq(0, maxYearsFollowup, by = 1)
  survivalPlot <- survivalFit |>
    ggsurvfit(linewidth = 1) +
    add_confidence_interval() +
    add_censor_mark() +
    add_risktable(
      times = year_breaks,
      risktable_height = 0.35,   # was 0.25 (default) — bump up to give the table more room
      risktable_stats = c(
        "n.risk",
        "{scales::percent(estimate, accuracy = 0.1)}",
        "{scales::percent(conf.low, accuracy = 0.1)}",
        "{scales::percent(conf.high, accuracy = 0.1)}"
      ),
      stats_label = list(
        "n.risk" = "At risk",
        "{scales::percent(estimate, accuracy = 0.1)}" = "%",
        "{scales::percent(conf.low, accuracy = 0.1)}" = "Lower 95%",
        "{scales::percent(conf.high, accuracy = 0.1)}" = "Upper 95%"
      ),
      size = 5,
      theme = theme(
        axis.text.y  = element_text(size = 14, face = "bold"),
        axis.title.y = element_blank(),
        axis.text.x  = element_text(size = 12),
        axis.title.x = element_blank()   # or size it up if you want to keep "time"
      )
    ) +
    #add_quantile(y_value = 0.6, color = "gray50", linewidth = 0.75) +
    {
      if (!is.null(singleGroupColour)) {
        scale_color_manual(values = singleGroupColour)
      }
    } +
    scale_ggsurvfit() +
    coord_cartesian(xlim = c(-0.4, maxYearsFollowup + 0.3), expand = FALSE) +
    labs(title = titleStr, y = "Probability", x = "Time (Years)") +
    theme(
      plot.margin = margin(10, 20, 10, 10),  # Give a little breathing space so we don't clip values in the risk table
      axis.text = element_text(size = 14),   # axis tick labels
      axis.title = element_text(size = 16)   # axis titles
    )
  
  list(survivalPlot, survivalFit)
}

# This can do both per-patient and per-tumour LTP analysis
makeRecurrencePlot <- function(strStart, strEnd, minMonthsFollowup = 0, maxYearsFollowup = 100, selectedOrgans, selectedDiagnosisType, selectedSubtypes, selectedGenders, selectedModality = "All", ignoreFirstLTP = FALSE, minTumourSize = NULL, maxTumourSize = NULL, ltpAnalysisUnit = "patient", publicationReady = FALSE)
{
  # Filter the using helper function
  filteredSurvivalData <- filterPatientData(
    strStart,
    strEnd,
    selectedOrgans,
    selectedDiagnosisType,
    selectedSubtypes,
    selectedGenders,
    selectedModality,
    minTumourSize,
    maxTumourSize
  )
  
  # This is the bit where we think about the number of Rx (ablations) before we call LR
  # So if LTPCountMax is just 1, we dont count it as real LR if ignoreFirstLTP is TRUE
  # A way to do this is to change the StatusLTPF column status to 1 for all those recurring after just 1 Rx, as follows
  if (ignoreFirstLTP)
    filteredSurvivalData <- applyIgnoreFirstLTP(filteredSurvivalData)
  
  # Switch between per-patient and per-lesion LTP analysis
  # Per-patient: time-to-LTP measured from date of first Rx across all referrals (current approach)
  # Per-lesion:  time-to-LTP measured from the Rx date of the specific referral where LTP occurred,
  #              requires ltp.list to have been populated in the EDC imaging follow-up matrix
  if (ltpAnalysisUnit == "patient")
  {
    # Per-patient analysis (existing behaviour)
    
    # Get rid of anything which doesn't have the necessary recurrence data, so that we know if its going to be an empty fit before we fit it
    filteredSurvivalData <- filteredSurvivalData |>
      filter(!is.na(TimeLTPF), !is.na(StatusLTPF), TimeLTPF >= 0)
    
    # If no rows to plot, let the user know there is no data
    if (nrow(filteredSurvivalData) == 0) {
      return(list(noDataPlot(), NULL))
    }
    
    # Censoring = 1=censored, 2=recurred (almost treat as if death) - 
    # The sample is censored in that you only know that the individual survived up to the loss to followup,
    # but you don't know anything about survival after that. I used to have 0=alive, but this isn't recognised
    # See https://thriv.github.io/biodatasci2018/r-survival.html
    # StatusLTPF == 2 evaluates to FALSE for all censored rows (value=1) and TRUE for event rows (value=2), regardless of whether any events are present
    recurrenceFit <- ggsurvfit::survfit2(Surv(TimeLTPF, StatusLTPF == 2) ~ Organ,
                                         data = filteredSurvivalData,
                                         start.time = 0) # The start.time avoids error messages when the last imaging date is before 1st Rx date (captured elswhere as data intergrity)
    if (isTRUE(publicationReady))
    {
      titleStr    <- "Local Tumour Progression Free Analysis (Per Patient)"
      if (ignoreFirstLTP) titleStr <- paste0(titleStr, "*")
    }
    else
    {
      titleStr    <- paste0("Local Tumour Progression Free Analysis (Per Patient, ignore first LTP=",ignoreFirstLTP,")")
    }
  }
  else
  {
    # Per-lesion analysis
    # cancerPerLesionData is pre-built in postProcessData() and contains all malignant referral episodes
    # with TimeLTPEpisode and StatusLTPEpisode pre-computed, ready for Kaplan-Meier fitting
    # Episodes with a confirmed LTP event (ltp.list populated) have StatusLTPEpisode=2
    # Episodes without a confirmed LTP event are censored at last imaging date with StatusLTPEpisode=1
    if (!is.data.frame(cancerPerLesionData) || nrow(cancerPerLesionData) == 0)
    {
      return(list(noDataPlot(), NULL))
    }
    
    # Apply filters to per-lesion data matching those applied to per-patient data above
    start <- as.Date(strStart, "%d/%m/%Y")
    end   <- as.Date(strEnd, "%d/%m/%Y")
    filteredPerLesionData <- cancerPerLesionData[
      cancerPerLesionData$RxDate >= start & cancerPerLesionData$RxDate <= end, ]
    
    keep_ids <- unique(sub("-[0-9]+$", "", filteredSurvivalData$ID))
    filteredPerLesionData <- filteredPerLesionData[
      filteredPerLesionData$PtID %in% keep_ids, ]
    
    filteredPerLesionData <- filteredPerLesionData[
      filteredPerLesionData$Gender %in% selectedGenders, ]
    
    if (!("All" %in% selectedOrgans))
    {
      filteredPerLesionData <- filteredPerLesionData[filteredPerLesionData$Organ %in% selectedOrgans, ]
    }
    
    if (selectedDiagnosisType == "All")
    {
      # no diagnosis filter here
    }
    else if (selectedDiagnosisType == "1o & 2o")
    {
      filteredPerLesionData <- filteredPerLesionData[
        filteredPerLesionData$Diagnosis1o %in% selectedSubtypes |
          filteredPerLesionData$Diagnosis2o %in% selectedSubtypes, ]
    }
    else
    {
      filteredPerLesionData <- switch(substring(selectedDiagnosisType, 1, 1),
                                      "P" = filteredPerLesionData[filteredPerLesionData$Diagnosis1o %in% selectedSubtypes, ],
                                      "S" = filteredPerLesionData[filteredPerLesionData$Diagnosis2o %in% selectedSubtypes, ],
                                      "U" = filteredPerLesionData[filteredPerLesionData$DiagnosisUn %in% selectedSubtypes, ],
                                      filteredPerLesionData
      )
    }
    
    if (!("All" %in% selectedModality) &&
        "RxModality" %in% names(filteredPerLesionData))
    {
      filteredPerLesionData <- filteredPerLesionData[
        Reduce(
          `|`,
          lapply(selectedModality, function(m)
            grepl(m,
                  filteredPerLesionData$RxModality,
                  fixed = TRUE)
          )
        ),
      ]
    }
    
    # Filter by tumour size if specified — episodes with no recorded size are kept
    if (!is.null(minTumourSize) && !is.null(maxTumourSize))
      filteredPerLesionData <- filteredPerLesionData[
        is.na(filteredPerLesionData$TumourSize) |
          (filteredPerLesionData$TumourSize >= minTumourSize &
             filteredPerLesionData$TumourSize <= maxTumourSize), ]
    
    # Get rid of anything which doesn't have the necessary recurrence data
    filteredPerLesionData <- filteredPerLesionData[
      !is.na(filteredPerLesionData$TimeLTPEpisode) &
        !is.na(filteredPerLesionData$StatusLTPEpisode), ]
    
    # So the LTPCount is encoded 0: No LTP, 1: 1st LTP, 2: 2nd LTP, 3: >2nd LTP
    # Note that LTPCount is effectively like a cumulative global: i.e. allow up to 2 recurrences before calling LTP
    # For per-lesion: censor an episode's LTP if the patient had a subsequent ablation after it
    # i.e. the LTP was "managed" by re-treatment rather than being terminal
    # laterRxCount == 0: no re-treatment after LTP → terminal event, keep
    # laterRxCount == 1: one re-treatment → managed LTP, censor
    # laterRxCount >= 2: two or more re-treatments → recurrent/terminal, keep
    if (ignoreFirstLTP) {
      for (i in which(!is.na(filteredPerLesionData$LTPDate) & 
                      filteredPerLesionData$StatusLTPEpisode == 2)) {
        ptID  <- filteredPerLesionData$PtID[i]
        ltpDt <- filteredPerLesionData$LTPDate[i]
        
        # CRITICAL: use full cancerPerLesionData not filteredPerLesionData
        # so that subsequent Rx count is not affected by size/organ filters
        laterRxCount <- length(unique(
          cancerPerLesionData$RxNo[
            cancerPerLesionData$PtID == ptID & 
              !is.na(cancerPerLesionData$RxDate) &
              cancerPerLesionData$RxDate > ltpDt
          ]
        ))
        
        if (laterRxCount == 1) {
          filteredPerLesionData$StatusLTPEpisode[i] <- 1
        }
      }
    }
    
    # If no rows to plot, let the user know there is no data
    if (nrow(filteredPerLesionData) == 0)
    {
      return(list(noDataPlot(), NULL))
    }
    
    logger(paste("LTP perLesion analysis: Total No. Filtered Lesions=", nrow(filteredPerLesionData),
                 ", events=", sum(filteredPerLesionData$StatusLTPEpisode == 2, na.rm=TRUE),
                 ", censored=", sum(filteredPerLesionData$StatusLTPEpisode == 1, na.rm=TRUE)), logOnlyAsDebug=TRUE)
    
    # Censoring = 1=censored, 2=recurred (almost treat as if death) - 
    # The sample is censored in that you only know that the individual survived up to the loss to followup,
    # but you don't know anything about survival after that. I used to have 0=alive, but this isn't recognised
    # See https://thriv.github.io/biodatasci2018/r-survival.html
    # StatusLTPEpisode == 2 evaluates to FALSE for all censored rows (value=1) and TRUE for event rows (value=2), regardless of whether any events are present
    recurrenceFit <- ggsurvfit::survfit2(
      Surv(TimeLTPEpisode, StatusLTPEpisode == 2) ~ Organ,
           data = filteredPerLesionData,
           start.time = 0) # The start.time avoids error messages when the last imaging date is before 1st Rx date (captured elswhere as data intergrity)
    if (isTRUE(publicationReady))
    {
      titleStr    <- "Local Tumour Progression Free Analysis (Per Lesion)"
      if (ignoreFirstLTP) titleStr <- paste0(titleStr, "*")
    }
    else
    {
      titleStr    <- paste0("Local Tumour Progression Free Analysis (Per Lesion, ignore first LTP=",ignoreFirstLTP,")")
    }
    
  }
  
  # Original method but don't know how to change risk table to just e.g. 5 follow-up years
  #recurrencePlot       <- ggsurvplot(recurrenceFit,
  #                                   ylab = "Probability",
  #                                   xlab = "Time to Local Tumour Progression (Years)",   risk.table = TRUE,
  #                                   ggtheme = theme(plot.title = element_text(hjust = 0.5)))
  #recurrencePlot$plot <- recurrencePlot$plot + coord_cartesian(xlim = c(0, maxYearsFollowup))
  #recurrencePlot
  
  # When only one organ is present, ggsurvfit's default single-level set the colour to red not boring gray!
  organLevels <- unique(filteredSurvivalData$Organ)
  organLevels <- organLevels[!is.na(organLevels)]
  singleGroupColour <- if (length(organLevels) == 1) {
    setNames("blue", organLevels[1])
  } else {
    NULL
  }
  
  # So if there is only one organ there is no strata name, but we want strata name to be e.g. kidney, so force it for curve colour
  if (length(organLevels) == 1 && is.null(recurrenceFit$strata)) {
    recurrenceFit$strata <- structure(
      length(recurrenceFit$n),
      names = organLevels[1]
    )
  }
  
  # Newwer method, which requires survfit2 wrapper rather than survfit, and allows maxYears on plot + table
  year_breaks <- seq(0, maxYearsFollowup, by = 1)
  recurrencePlot <- recurrenceFit |>
    ggsurvfit(linewidth = 1) +
    add_confidence_interval() +
    add_censor_mark() +
    add_risktable(
      times = year_breaks,
      risktable_height = 0.35,   # was 0.25 (default) — bump up to give the table more room
      risktable_stats = c(
        "n.risk",
        "{scales::percent(estimate, accuracy = 0.1)}",
        "{scales::percent(conf.low, accuracy = 0.1)}",
        "{scales::percent(conf.high, accuracy = 0.1)}"
      ),
      stats_label = list(
        "n.risk" = "At risk",
        "{scales::percent(estimate, accuracy = 0.1)}" = "%",
        "{scales::percent(conf.low, accuracy = 0.1)}" = "Lower 95%",
        "{scales::percent(conf.high, accuracy = 0.1)}" = "Upper 95%"
      ),
      size = 5,
      theme = theme(
        axis.text.y  = element_text(size = 14, face = "bold"),
        axis.title.y = element_blank(),
        axis.text.x  = element_text(size = 12),
        axis.title.x = element_blank()   # or size it up if you want to keep "time"
      )
    ) +
    #  #add_quantile(y_value = 0.6, color = "gray50", linewidth = 0.75) +
    {
      if (!is.null(singleGroupColour)) {
        scale_color_manual(values = singleGroupColour)
      }
    } +
    scale_ggsurvfit() +
    coord_cartesian(xlim = c(-0.4, maxYearsFollowup + 0.3), expand = FALSE) +
    labs(title = titleStr, y = "Probability", x = "Time (Years)") +
    theme(
      plot.margin = margin(10, 70, 10, 10),  # Give a little breathing space so we don't clip values in the risk table
      axis.text = element_text(size = 14),   # axis tick labels
      axis.title.y = element_blank()
      )
  list(recurrencePlot, recurrenceFit)
}


# Gaps in imaging cover for one patient (all times in months since first ablation).
# Only the first `windowMonths` of follow-up are assessed; later scans are bonus data.
findFollowupGaps <- function(scanMonths, endMonths, checkTail,
                             maxGap, tolerance, windowMonths)
{
  allowed  <- maxGap + tolerance
  m        <- sort(unique(c(0, scanMonths[!is.na(scanMonths) & scanMonths >= 0])))  # ablation = baseline
  lastScan <- max(m)
  prv      <- m[-length(m)]
  nxt      <- m[-1]
  
  # Gaps that were eventually closed by a later scan
  bad        <- prv < windowMonths & (nxt - prv) > allowed
  closedFrom <- (prv + allowed)[bad]
  closedTo   <- nxt[bad]
  
  # Gap still open at the end of the assessed period
  tailOverdue <- 0
  tailCurrent <- FALSE
  tailPoint   <- NA_real_
  if (isTRUE(checkTail) && !is.na(endMonths)) {
    winEnd <- min(endMonths, windowMonths)
    if (lastScan < winEnd && (winEnd - lastScan) > allowed) {
      tailOverdue <- winEnd - (lastScan + allowed)
      tailCurrent <- endMonths < windowMonths                     # still inside follow-up window
      tailPoint   <- if (tailCurrent) endMonths else windowMonths - 0.01
    }
  }
  
  list(from = closedFrom, to = closedTo,
       tailOverdue = tailOverdue, tailCurrent = tailCurrent, tailPoint = tailPoint,
       lastScan = lastScan)
}

makeImagingFollowupHeatmap <- function(
    strStart,
    strEnd,
    minMonthsFollowup = 0,
    maxYearsFollowup = 5,
    selectedOrgans,
    selectedDiagnosisType,
    selectedSubtypes,
    selectedGenders,
    selectedModality = "All",
    minTumourSize = NULL,
    maxTumourSize = NULL,
    publicationReady = FALSE,
    interactive = FALSE,
    mrnColumn = "MRN",
    dischargeMonths = 12,
    windowGraceMonths = 1,
    adequacyRule = c("duration", "strict"),
    sortBy = c("need", "ablation"),
    deathDateColumn = NULL,
    asOfDate = Sys.Date(),
    gradientSteps = 16,
    spacerRows = 7,
    rowPx = 3.5              # pixels per heatmap row (interactive plot)
)
{
  sortBy       <- match.arg(sortBy)
  adequacyRule <- match.arg(adequacyRule)
  asOfDate     <- as.Date(asOfDate)
  nSub         <- max(2L, as.integer(gradientSteps))
  spacerRows   <- max(1L, as.integer(spacerRows))
  
  filteredSurvivalData <- filterPatientData(
    strStart, strEnd, selectedOrgans, selectedDiagnosisType,
    selectedSubtypes, selectedGenders, selectedModality,
    minTumourSize, maxTumourSize
  )
  if (nrow(filteredSurvivalData) == 0) return(noDataPlot())
  
  filteredSurvivalData$PtIDchr <- if ("PtID" %in% names(filteredSurvivalData)) {
    as.character(filteredSurvivalData$PtID)
  } else {
    sub("-[0-9]+$", "", as.character(filteredSurvivalData$ID))
  }
  
  selectedPtIDs <- unique(filteredSurvivalData$PtIDchr)
  selectedPtIDs <- selectedPtIDs[!is.na(selectedPtIDs)]
  
  if (length(imaging.followup.list) == 0) return(noDataPlot())
  
  # ---- Scans, timed from ONE origin per patient (their earliest ablation) ----
  scansRaw <- dplyr::bind_rows(imaging.followup.list) %>%
    mutate(PtID          = as.character(PtID),
           imaging.date  = as.Date(imaging.date),
           ablation.date = as.Date(ablation.date)) %>%
    filter(PtID %in% selectedPtIDs, !is.na(imaging.date), !is.na(ablation.date))
  
  originByPt <- scansRaw %>%
    group_by(PtID) %>%
    summarise(origin = min(ablation.date), .groups = "drop")
  
  scansAll <- scansRaw %>%
    left_join(originByPt, by = "PtID") %>%
    mutate(months.post.ablation = as.numeric(imaging.date - origin) / 30.4375)
  
  minInterval <- floor(minMonthsFollowup / 3)
  maxInterval <- ceiling(maxYearsFollowup * 12 / 3) - 1
  intervals   <- seq(minInterval, maxInterval)
  cellStart   <- intervals * 3
  nInt        <- length(intervals)
  
  winBins            <- ceiling(dischargeMonths / 3)
  adequateFromMonths <- dischargeMonths - 3
  winLimit           <- dischargeMonths + windowGraceMonths
  
  # ---- Per-patient info aligned to selectedPtIDs ----
  ptInfo <- filteredSurvivalData[!duplicated(filteredSurvivalData$PtIDchr), ]
  ptInfo <- ptInfo[match(selectedPtIDs, ptInfo$PtIDchr), ]
  nPt    <- length(selectedPtIDs)
  
  ptOrigin <- originByPt$origin[match(selectedPtIDs, originByPt$PtID)]
  noOrigin <- is.na(ptOrigin)
  ptOrigin[noOrigin] <- as.Date(ptInfo$FirstRxDate)[noOrigin]
  
  endMonths <- as.numeric(asOfDate - ptOrigin) / 30.4375
  deceased  <- if ("Deceased" %in% names(ptInfo)) ptInfo$Deceased == 1 else rep(FALSE, nPt)
  deceased[is.na(deceased)] <- FALSE
  
  if (!is.null(deathDateColumn) && deathDateColumn %in% names(ptInfo)) {
    deathMonths <- as.numeric(as.Date(ptInfo[[deathDateColumn]]) - ptOrigin) / 30.4375
    hasDeath    <- !is.na(deathMonths)
    endMonths[hasDeath] <- pmin(endMonths[hasDeath], deathMonths[hasDeath])
    deceased <- deceased & !hasDeath
  }
  
  # ---- Scan summary per patient ----
  scanSummary <- scansAll %>%
    filter(months.post.ablation >= 0) %>%
    group_by(PtID) %>%
    summarise(nScans    = n(),
              firstDate = min(imaging.date),
              lastDate  = max(imaging.date),
              firstM    = min(months.post.ablation),
              lastM     = max(months.post.ablation),
              lastWinM  = suppressWarnings(max(months.post.ablation[months.post.ablation <= winLimit])),
              hasFinal  = any(months.post.ablation >= adequateFromMonths &
                                months.post.ablation <= winLimit),
              .groups = "drop")
  mi <- match(selectedPtIDs, scanSummary$PtID)
  
  nScans    <- scanSummary$nScans[mi];  nScans[is.na(nScans)] <- 0
  firstM    <- scanSummary$firstM[mi]
  lastM     <- scanSummary$lastM[mi]
  firstDate <- scanSummary$firstDate[mi]
  lastDate  <- scanSummary$lastDate[mi]
  lastWinM  <- scanSummary$lastWinM[mi];  lastWinM[!is.finite(lastWinM)] <- NA
  hasFinal  <- scanSummary$hasFinal[mi];  hasFinal[is.na(hasFinal)] <- FALSE
  
  # ---- Bin-based overdue logic ----
  lastBin  <- ifelse(is.na(lastWinM), -1, floor(lastWinM / 3))
  curBin   <- floor(endMonths / 3)
  inside   <- !is.na(endMonths) & endMonths < dischargeMonths
  canCheck <- !deceased & nScans > 0 & !is.na(endMonths)
  
  adequate <- if (adequacyRule == "strict") hasFinal else (!is.na(lastM) & lastM >= adequateFromMonths)
  
  overdueNow <- canCheck & inside  & (lastBin < curBin - 1)
  notDone    <- canCheck & !inside & !adequate
  flagged    <- overdueNow | notDone
  overdueNow[is.na(overdueNow)] <- FALSE
  notDone[is.na(notDone)]       <- FALSE
  flagged[is.na(flagged)]       <- FALSE
  
  gapMonths <- ifelse(flagged, endMonths - ifelse(is.na(lastWinM), 0, lastWinM), 0)
  
  # ---- Base status codes (one per 3-month bin) ----
  # 0 not yet reached | 1 no scan recorded | 2 imaging (in window) | 3 last scan, now overdue (gradient)
  # 4 overdue, no scan in window (solid red) | 5 no follow-up imaging | 6 imaging after window
  imgDf <- scansAll %>%
    filter(months.post.ablation >= minMonthsFollowup,
           months.post.ablation <= maxYearsFollowup * 12) %>%
    mutate(interval = floor(months.post.ablation / 3),
           inWin    = months.post.ablation <= winLimit) %>%
    group_by(PtID, interval) %>%
    summarise(inWin = any(inWin), .groups = "drop")
  
  imgWin   <- matrix(FALSE, nPt, nInt)
  imgBonus <- matrix(FALSE, nPt, nInt)
  ri <- match(imgDf$PtID, selectedPtIDs)
  ci <- match(imgDf$interval, intervals)
  ok <- !is.na(ri) & !is.na(ci)
  imgWin[cbind(ri[ok & imgDf$inWin],    ci[ok & imgDf$inWin])]    <- TRUE
  imgBonus[cbind(ri[ok & !imgDf$inWin], ci[ok & !imgDf$inWin])]   <- TRUE
  
  cellMat <- matrix(cellStart, nPt, nInt, byrow = TRUE)
  endMat  <- matrix(endMonths, nPt, nInt)
  future  <- !is.na(endMat) & cellMat >= endMat
  
  status <- matrix(1L, nPt, nInt)
  status[future]   <- 0L
  status[imgBonus] <- 6L
  status[imgWin]   <- 2L
  noRec <- matrix(nScans == 0, nPt, nInt) & cellMat < dischargeMonths & !future
  status[noRec] <- 5L
  status[is.na(status)] <- 1L
  
  gradRows <- integer(0); gradCols <- integer(0)
  for (k in which(flagged)) {
    if (lastBin[k] >= 0) {
      col <- match(lastBin[k], intervals)
      if (!is.na(col)) { status[k, col] <- 3L; gradRows <- c(gradRows, k); gradCols <- c(gradCols, col) }
    } else {
      endBin <- if (inside[k]) curBin[k] else winBins - 1
      col <- match(endBin, intervals)
      if (!is.na(col)) status[k, col] <- 4L
    }
  }
  
  # Thin grey "no scan recorded since" line
  lineEnd   <- pmin(ceiling(endMonths / 3) * 3, (maxInterval + 1) * 3)
  lineStart <- rep(NA_real_, nPt)
  for (k in which(flagged)) {
    lineStart[k] <- if (lastBin[k] >= 0) (lastBin[k] + 1) * 3
    else ((if (inside[k]) curBin[k] else winBins - 1) + 1) * 3
  }
  for (k in which(nScans == 0 & !is.na(endMonths)))
    lineStart[k] <- min(dischargeMonths, ceiling(endMonths[k] / 3) * 3)
  lineStart[is.na(lineEnd) | lineEnd <= lineStart] <- NA
  
  statusText <- ifelse(nScans == 0, "No follow-up imaging",
                       ifelse(overdueNow, paste0("OVERDUE NOW: no scan since ",
                                                 ifelse(is.na(lastWinM), "ablation",
                                                        paste0(round(lastWinM, 1), " months"))),
                              ifelse(notDone, "Lost to follow-up", "Follow-up adequate")))
  
  # ---- Groups: 1 no follow-up imaging, 2 lost to follow-up, 3 adequate ----
  group <- ifelse(nScans == 0, 1L, ifelse(flagged, 2L, 3L))
  ord <- if (sortBy == "need") {
    order(group, !overdueNow, -gapMonths, ptOrigin, na.last = TRUE)
  } else {
    order(ptOrigin, na.last = TRUE)
  }
  
  nNoRec   <- sum(group == 1L)
  nLost    <- sum(group == 2L)
  nCurrent <- sum(overdueNow)
  
  # ---- Compact summary (computed BEFORE reordering) ----
  withScan <- nScans > 0
  pastDis  <- !is.na(endMonths) & endMonths >= dischargeMonths
  nPast    <- sum(pastDis)
  nPastAdq <- sum(group == 3L & pastDis)
  
  summaryLines <- c(
    "<b>Summary</b>",
    paste0("Any imaging: ", sum(withScan), " of ", nPt, " (", round(100 * mean(withScan)), "%)"),
    paste0("Median first scan: ",
           ifelse(any(withScan), formatC(median(firstM[withScan]), format = "f", digits = 1), "n/a"),
           " months"),
    paste0("Adequate past ", dischargeMonths, " months: ", nPastAdq, " of ", nPast,
           " (", ifelse(nPast > 0, round(100 * nPastAdq / nPast), 0), "%)")
  )
  
  rangeText <- paste0("Ablations ", format(as.Date(strStart, format = "%d/%m/%Y"), "%d %b %Y"),
                      " to ", format(as.Date(strEnd, format = "%d/%m/%Y"), "%d %b %Y"))
  subtitle <- paste0(rangeText, " | ", nPt, " patients | ", nNoRec, " no follow-up imaging | ", nLost,
                     " lost to follow-up (", nCurrent, " overdue now)")
  
  # ---- Fine-resolution colour matrix ----
  zFine <- status[, rep(seq_len(nInt), each = nSub), drop = FALSE]
  for (j in seq_along(gradRows))
    zFine[gradRows[j], ((gradCols[j] - 1) * nSub + 1):(gradCols[j] * nSub)] <- 7L + (0:(nSub - 1))
  
  # ---- Reorder by patient priority ----
  gOrd          <- group[ord]
  selectedPtIDs <- selectedPtIDs[ord]
  ptInfo        <- ptInfo[ord, ]
  ptOrigin      <- ptOrigin[ord]
  status        <- status[ord, , drop = FALSE]
  zFine         <- zFine[ord, , drop = FALSE]
  nScans        <- nScans[ord]
  firstM        <- firstM[ord];  lastM <- lastM[ord]
  firstDate     <- firstDate[ord];  lastDate <- lastDate[ord]
  statusText    <- statusText[ord]
  lineStart     <- lineStart[ord]
  lineEnd       <- lineEnd[ord]
  
  # ---- Row layout with spacer rows between groups ----
  layoutIdx <- integer(0)
  sepRows   <- numeric(0)
  grpLab    <- list()
  if (sortBy == "need") {
    gTxt <- c("No follow-up imaging", "Lost to follow-up", "Follow-up adequate")
    for (g in 1:3) {
      idx <- which(gOrd == g)
      if (length(idx) == 0) next
      s <- length(layoutIdx)
      layoutIdx <- c(layoutIdx, rep(NA_integer_, spacerRows), idx)
      lineRow   <- s + spacerRows - 1                          # black line, bottom of the gap
      sepRows   <- c(sepRows, lineRow)
      grpLab[[length(grpLab) + 1]] <- list(
        txt = paste0("\u25BC ", gTxt[g], " (", length(idx), ")"),
        mid = lineRow,                                         # label sits on the line
        n   = length(idx))
    }
  } else {
    layoutIdx <- seq_len(nPt)
  }
  nRow <- length(layoutIdx)
  isSp <- is.na(layoutIdx)
  
  yIDs <- character(nRow)
  yIDs[!isSp] <- selectedPtIDs[layoutIdx[!isSp]]
  yIDs[isSp]  <- paste0("\u00A0spacer", seq_len(sum(isSp)))
  
  zE <- matrix(0L, nRow, ncol(zFine))
  zE[!isSp, ] <- zFine[layoutIdx[!isSp], , drop = FALSE]
  
  # ---- Colours and labels ----
  rampCols    <- grDevices::colorRampPalette(c("#2E9E5B", "#F2C230", "#E5172B"))(nSub)
  baseColours <- c("#FFFFFF", "#EEF1F5", "#2E9E5B", "#E5172B", "#E5172B", "#FDE68A", "#3B7DD8")
  allColours  <- c(baseColours, rampCols)
  nCol        <- length(allColours)
  statusLabels <- c("Not yet reached",
                    "No scan recorded",
                    paste0("Imaging done (first ", dischargeMonths, " months)"),
                    "Overdue (fades green to red)",
                    "Overdue (no scan in follow-up window)",
                    "No follow-up imaging",
                    paste0("Imaging after ", dischargeMonths, " months"))
  legendCodes <- c(1L, 2L, 3L, 5L, 6L)
  
  xFine    <- rep(cellStart, each = nSub) + (rep(seq_len(nSub), times = nInt) - 0.5) * 3 / nSub
  lineX    <- dischargeMonths + windowGraceMonths
  minLabel <- if (windowGraceMonths > 0)
    paste0(dischargeMonths, "m Min Imaging Follow-up (+", windowGraceMonths, "m tolerance)")
  else
    paste0(dischargeMonths, "-month Minimum Imaging Follow-up")
  softRed  <- "rgba(214,40,57,0.55)"
  
  # ---------- Interactive plotly version ----------
  if (isTRUE(interactive))
  {
    mrn   <- if (mrnColumn %in% names(ptInfo)) as.character(ptInfo[[mrnColumn]]) else selectedPtIDs
    organ <- if ("Organ" %in% names(ptInfo)) as.character(ptInfo$Organ) else rep(NA_character_, nPt)
    
    fmtScan <- function(d, m) paste0(format(d, "%d %b %Y"), " (", round(m, 1), " months)")
    
    header <- paste0(
      "<b>MRN ", mrn, "</b>", ifelse(is.na(organ), "", paste0(" | ", organ)),
      "<br>Ablation: ", format(ptOrigin, "%d %b %Y"),
      "<br>Scans: ", nScans,
      ifelse(nScans > 0,
             paste0("<br>First: ", fmtScan(firstDate, firstM),
                    "<br>Last: ",  fmtScan(lastDate,  lastM)),
             ""),
      "<br><b>", statusText, "</b>"
    )
    textBase <- matrix(
      paste0(rep(header, times = nInt),
             "<br>---<br>Months ", rep(cellStart, each = nPt), "-", rep(cellStart + 3, each = nPt),
             ": ", statusLabels[pmax(1L, pmin(length(statusLabels), status + 1L))]),
      nrow = nPt
    )
    textFine <- textBase[, rep(seq_len(nInt), each = nSub), drop = FALSE]
    textE <- matrix("", nRow, ncol(zFine))
    textE[!isSp, ] <- textFine[layoutIdx[!isSp], , drop = FALSE]
    textE[is.na(textE) | textE == ""] <- " "
    
    colorscale <- do.call(c, lapply(seq_len(nCol), function(i)
      list(list((i - 1) / nCol, allColours[i]), list(i / nCol, allColours[i]))))
    
    xRange <- c(minInterval * 3, (maxInterval + 1) * 3)
    p <- plotly::plot_ly(
      x = xFine, y = yIDs, z = zE,
      type = "heatmap",
      text = textE,
      hoverinfo = "text",
      zmin = -0.5, zmax = nCol - 0.5,
      colorscale = colorscale,
      xgap = 0, ygap = if (nPt <= 250) 1 else 0,
      showscale = FALSE, showlegend = FALSE,
      height = nRow * rowPx + 100 + 200
    )
    
    lsRow <- lineStart[layoutIdx[!isSp]]
    leRow <- lineEnd[layoutIdx[!isSp]]
    has   <- !is.na(lsRow)
    
    for (cd in legendCodes) {
      p <- plotly::add_trace(
        p, x = -1000, y = yIDs[1],
        type = "scatter", mode = "markers", inherit = FALSE,
        marker = list(symbol = "square", size = 10, color = allColours[cd + 1],
                      line = list(color = "#9AA3AF", width = 1)),
        name = statusLabels[cd + 1], hoverinfo = "none", showlegend = TRUE
      )
    }
    
    shapes <- list()
    annots <- list()
    
    rowPos <- which(!isSp) - 1          # 0-based row positions on the category axis
    for (i in which(has))
      shapes[[length(shapes) + 1]] <- list(
        type = "line", xref = "x", yref = "y",
        x0 = lsRow[i], x1 = leRow[i], y0 = rowPos[i], y1 = rowPos[i],
        layer = "above", line = list(color = "#C5CCD6", width = 1.5))
    
    plotH   <- nRow * rowPx
    belowY  <- -(75 / plotH)      # 75px below the bottom of the heatmap (clears the axis title)
    
    
    for (bx in cellStart[-1])
      shapes[[length(shapes) + 1]] <- list(
        type = "line", xref = "x", yref = "paper", x0 = bx, x1 = bx, y0 = 0, y1 = 1,
        layer = "above", line = list(color = "white", width = 1))
    
    if (lineX > xRange[1] && lineX < xRange[2]) {
      shapes[[length(shapes) + 1]] <- list(
        type = "line", xref = "x", yref = "paper",
        x0 = lineX, x1 = lineX, y0 = 0, y1 = 1,
        layer = "above", line = list(color = softRed, width = 1.2))
      annots[[length(annots) + 1]] <- list(
        x = lineX, y = 0, xref = "x", yref = "paper",
        xanchor = "left", yanchor = "bottom", yshift = 3, borderpad = 0,
        showarrow = FALSE,
        text = paste0(" ", minLabel),
        font = list(size = 11, color = "#C0505A"))
    }
    
    # Compact summary box, right-aligned to the plot's right edge, below the axis title
    annots[[length(annots) + 1]] <- list(
      x = 1.0, xref = "paper", y = belowY, yref = "paper",
      xanchor = "right", yanchor = "top", showarrow = FALSE, align = "left",
      text = paste(summaryLines, collapse = "<br>"),
      font = list(size = 11, color = "#374151"),
      bordercolor = "#D1D5DB", borderwidth = 1, borderpad = 6, bgcolor = "#F9FAFB")
    
    for (y in sepRows)
      shapes[[length(shapes) + 1]] <- list(
        type = "line", xref = "paper", yref = "y", x0 = 0, x1 = 1, y0 = y, y1 = y,
        layer = "above", line = list(color = "black", width = 1))
    
    # Group labels, normal orientation, in the gap above each group
    for (g in grpLab)
      annots[[length(annots) + 1]] <- list(
        x = 0, xref = "paper", y = g$mid, yref = "y",
        xanchor = "left", yanchor = "bottom", xshift = 2, yshift = 3,
        showarrow = FALSE, align = "left", text = paste0("<b>", g$txt, "</b>"),
        font = list(size = 11, color = "#374151"))
    
    return(
      p %>%
        plotly::layout(
          title = list(
            text = paste0("<b>Follow-up imaging after ablation</b><br><sup>", subtitle, "</sup>"),
            x = 0.01, xanchor = "left",
            y = 0.98
          ),
          xaxis = list(title = list(text = "Months after ablation", standoff = 8),
                       range = xRange, tick0 = xRange[1], dtick = 6,
                       showgrid = FALSE, zeroline = FALSE),
          yaxis = list(title = "Patients (most in need at top)", type = "category",
                       categoryorder = "array", categoryarray = yIDs,
                       autorange = "reversed", showticklabels = FALSE,
                       showgrid = FALSE, zeroline = FALSE),
          shapes = shapes, annotations = annots,
          legend = list(orientation = "v", x = 0, y = belowY, xanchor = "left", yanchor = "top",
                        font = list(size = 11), tracegroupgap = 0),
          margin = list(l = 50, r = 30, t = 100, b = 200),
          font = list(family = "Helvetica, Arial, sans-serif", size = 13),
          hoverlabel = list(align = "left"),
          paper_bgcolor = "white", plot_bgcolor = "white"
        ) %>%
        plotly::config(displaylogo = FALSE,
                       modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
    )
  }
  
  # ---------- Static ggplot version ----------
  heatmap.df <- data.frame(
    PtID   = factor(rep(yIDs, times = ncol(zE)), levels = rev(yIDs)),
    mid    = rep(xFine, each = nRow),
    status = factor(as.vector(zE), levels = 0:(nCol - 1))
  )
  
  p <- ggplot(heatmap.df, aes(x = mid, y = PtID, fill = status)) +
    geom_tile(width = 3 / nSub * 1.05, height = 1, colour = NA) +
    scale_fill_manual(values = setNames(allColours, 0:(nCol - 1)),
                      breaks = as.character(legendCodes),
                      labels = statusLabels[legendCodes + 1],
                      drop = FALSE, name = NULL) +
    scale_x_continuous(
      name = "Months after ablation",
      breaks = seq(minInterval * 3, (maxInterval + 1) * 3, by = 6),
      limits = c(minInterval * 3, (maxInterval + 1) * 3),
      expand = c(0, 0)
    ) +
    scale_y_discrete(name = "Patients (most in need at top)", expand = c(0, 0)) +
    labs(title = "Follow-up imaging after ablation", subtitle = subtitle,
         caption = paste(gsub("<[^>]+>", "", summaryLines), collapse = "\n")) +
    theme_minimal(base_size = 13) +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
          panel.grid = element_blank(),
          plot.title = element_text(face = "bold"),
          plot.caption = element_text(hjust = 1, size = 9, lineheight = 1.1),
          legend.position = "bottom") +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE))
  
  for (bx in cellStart[-1])
    p <- p + geom_vline(xintercept = bx, colour = "white", linewidth = 0.3)
  
  segDf <- data.frame(
    PtID = factor(yIDs[!isSp], levels = rev(yIDs)),
    x0 = lineStart[layoutIdx[!isSp]], x1 = lineEnd[layoutIdx[!isSp]])
  segDf <- segDf[!is.na(segDf$x0), ]
  if (nrow(segDf) > 0)
    p <- p + geom_segment(data = segDf, aes(x = x0, xend = x1, y = PtID, yend = PtID),
                          inherit.aes = FALSE, colour = "#C5CCD6", linewidth = 0.4)
  
  if (lineX > minInterval * 3 && lineX < (maxInterval + 1) * 3)
    p <- p +
    geom_vline(xintercept = lineX, colour = "#D62839", alpha = 0.55, linewidth = 0.5) +
    annotate("text", x = lineX, y = -Inf, label = paste0(" ", minLabel),
             hjust = 0, vjust = -0.6, size = 3.2, colour = "#C0505A")
  
  for (y in sepRows)
    p <- p + geom_hline(yintercept = nRow - y, colour = "black", linewidth = 0.4)
  
  # Group labels in the gap above each group (same positions as the interactive plot)
  for (g in grpLab)
    p <- p + annotate("text",
                      x = minInterval * 3, y = nRow - g$mid + 0.4,
                      label = gsub("<[^>]+>", "", g$txt),
                      hjust = 0, vjust = 0, size = 3.3,
                      fontface = "bold", colour = "#374151")
  
  p <- p + coord_cartesian(clip = "off")
  
  gapIdx <- which(gOrd %in% c(1L, 2L))
  attr(p, "summaryLines") <- summaryLines
  attr(p, "groupCounts")  <- c(noImaging = nNoRec, lost = nLost, overdueNow = nCurrent, total = nPt)
  attr(p, "followupGaps") <- data.frame(
    PtID       = selectedPtIDs[gapIdx],
    MRN        = if (mrnColumn %in% names(ptInfo)) as.character(ptInfo[[mrnColumn]])[gapIdx]
    else selectedPtIDs[gapIdx],
    group      = ifelse(gOrd[gapIdx] == 1L, "none", "lost"),
    overdueNow = grepl("OVERDUE NOW", statusText[gapIdx]),
    stringsAsFactors = FALSE
  )
  p
}