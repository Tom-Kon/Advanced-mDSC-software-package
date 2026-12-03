source("../mDSC simulation/libraries.R")
source("../mDSC simulation/configapp.R")

ui <- navbarPage(
  id = "tabs",
  title = "mDSC deconvolution procedure simulator",
  inverse = FALSE,  # if you want a dark navbar style; remove if not needed
  tabPanel(
    title = "Parameter Input",
    id = "paraminput",
    icon = icon("gears", class = "fa-solid"),
    fluidPage(
      configUI1()
    )
  ),
  tabPanel(
    title = "Experimental results Input",
    id = "expresinput",
    icon = icon("gears", class = "fa-solid"),
    fluidPage(
      fluidRow(configUI2(), configUI3(), configUI4()),
      fluidRow(configUI5()),
    )
  ),
  tabPanel(
    id = "graphs",
    title = "Graphs",
    icon = icon("chart-line", class = "fa-solid"),
    fluidPage(
      titlePanel("Output graphs"),
      fluidRow(
        column(12, wellPanel(
          selectInput("plot_choice", "Select Plot:", 
                      choices = c("MHF", "Overlay", "THF", "RHF","NRHF", "Signal closeup"), 
                      selected = "Overlay"),
        ))
      ),
      fluidRow(
        column(12, plotlyOutput("plot", height = "90vh"))
      )
    )
  )
)


server <- function(input, output, session) {
  
  # Create a reactiveValues object to store inputs
  reactive_inputs <- reactiveValues()
  
  # This part is separate and independent of your server logic
  observe({
    # Handle all inputs
    reactive_inputs$savetitle <- input$savetitle
    reactive_inputs$saveplots <- input$saveplots
    reactive_inputs$sampling <- as.numeric(input$sampling)
    reactive_inputs$startTemp <- as.numeric(input$startTemp)
    reactive_inputs$endTemp <- as.numeric(input$endTemp)
    reactive_inputs$period <- as.numeric(input$period)
    reactive_inputs$heatRate <- as.numeric(input$heatRate)/60
    reactive_inputs$Atemp <- as.numeric(input$Atemp)
    reactive_inputs$phase <- as.numeric(input$phase)
    reactive_inputs$loessAlpha <- as.numeric(input$loessAlpha)
    reactive_inputs$deltaRHFPreTg <- as.numeric(input$deltaRHFPreTg)
    reactive_inputs$deltaRHFPostTg <- as.numeric(input$deltaRHFPostTg)
    reactive_inputs$StartRHFPreTg <- as.numeric(input$StartRHFPreTg)
    reactive_inputs$deltaCpPreTg <- as.numeric(input$deltaCpPreTg)
    reactive_inputs$deltaCpPostTg <- as.numeric(input$deltaCpPostTg)
    reactive_inputs$StartCpTempPreTg <- as.numeric(input$StartCpTempPreTg)
    reactive_inputs$locationTgTHF <- as.numeric(as.numeric(unlist(trimws(strsplit(input$locationTgTHF, ",")))))
    reactive_inputs$locationTgRHF <- as.numeric(as.numeric(unlist(trimws(strsplit(input$locationTgRHF, ",")))))
    reactive_inputs$deltaCpTg <- as.numeric(input$deltaCpTg)
    reactive_inputs$MeltEnth <- as.numeric(input$MeltEnth)
    reactive_inputs$phase_melt <- as.numeric(input$phase_melt)
    reactive_inputs$locationMelt <- as.numeric(as.numeric(unlist(trimws(strsplit(input$locationMelt, ",")))))
    reactive_inputs$periodSignal <- as.numeric(input$periodSignal)
    reactive_inputs$Crystalenth <- as.numeric(input$Crystalenth)
    reactive_inputs$locationcrystal <- as.numeric(as.numeric(unlist(trimws(strsplit(input$locationcrystal, ",")))))
    reactive_inputs$EnthrecEnth <- as.numeric(input$EnthrecEnth)
    reactive_inputs$locationEnthRec <- as.numeric(as.numeric(unlist(trimws(strsplit(input$locationEnthRec, ",")))))
  })
  
  observeEvent(input$calculate, {
    source("Time point generation.R")
    source("Signal generation.R")
    source("Equally-spaced y-values.R")
    source("Equally-spaced y-values.R")
    source("Final calculations.R")
    source("Plot generation and control.R")
    

      reactive_inputs$subtitle <- paste0(
        "Sampling: ", reactive_inputs$sampling, " pts/sec. Period: ", reactive_inputs$period, " sec. ", 
        "Melting period: ", reactive_inputs$periodSignal, " sec. Heating rate: ", reactive_inputs$heatRate * 60, " °C/min. ",
        "MHF phase: ", reactive_inputs$phase, " rad. LOESS alpha: ", reactive_inputs$loessAlpha, ".\n Temp. amplitude: ", reactive_inputs$Atemp, " °C.",
        "Melting amplitude: ", reactive_inputs$MeltEnth, " W/g. Other parameters (such as start temp.) are visible on the plot.")

    
    
    df1 <- timegeneration(
      sampling = reactive_inputs$sampling,
      startTemp = reactive_inputs$startTemp,
      endTemp = reactive_inputs$endTemp,
      period = reactive_inputs$period,
      heatRate = reactive_inputs$heatRate)
    
    df2 <- signalgeneration(    
      sampling = reactive_inputs$sampling,
      startTemp = reactive_inputs$startTemp,
      endTemp = reactive_inputs$endTemp,
      period = reactive_inputs$period,
      heatRate = reactive_inputs$heatRate,
      Atemp = reactive_inputs$Atemp,
      phase = reactive_inputs$phase,
      deltaRHFPreTg = reactive_inputs$deltaRHFPreTg,
      deltaRHFPostTg = reactive_inputs$deltaRHFPostTg,
      StartRHFPreTg = reactive_inputs$StartRHFPreTg,
      deltaCpPreTg = reactive_inputs$deltaCpPreTg,
      deltaCpPostTg = reactive_inputs$deltaCpPostTg,
      StartCpTempPreTg = reactive_inputs$StartCpTempPreTg,
      locationTgTHF = reactive_inputs$locationTgTHF,
      locationTgRHF = reactive_inputs$locationTgRHF,
      deltaCpTg = reactive_inputs$deltaCpTg,
      MeltEnth = reactive_inputs$MeltEnth,
      phase_melt = reactive_inputs$phase_melt,
      locationMelt = reactive_inputs$locationMelt,
      Crystalenth = reactive_inputs$Crystalenth,
      locationcrystal = reactive_inputs$locationcrystal,
      EnthrecEnth = reactive_inputs$EnthrecEnth,
      locationEnthRec = reactive_inputs$locationEnthRec,
      periodSignal = reactive_inputs$periodSignal,
      df1 = df1)
    
    reactive_inputs$df2 <- df2
    resampled_points <- equalyval(df2 = df2)
    
    finaldf <- finalcalc(
      sampling = reactive_inputs$sampling,
      startTemp = reactive_inputs$startTemp,
      endTemp = reactive_inputs$endTemp,
      period = reactive_inputs$period,
      heatRate = reactive_inputs$heatRate,
      Atemp = reactive_inputs$Atemp,
      resampled_points = resampled_points,
      loessAlpha = reactive_inputs$loessAlpha,
      df1 = df1,
      df2 = df2)
    
    reactive_inputs$finaldf <- finaldf
    
    write.xlsx(df2, "test.xlsx")

    if (reactive_inputs$saveplots == TRUE) {    
    MHFplots(reactive_inputs$finaldf, reactive_inputs$subtitle, reactive_inputs$savetitle)
    overlayplot(reactive_inputs$finaldf, reactive_inputs$subtitle, reactive_inputs$savetitle)
    smoothedTHFplot(reactive_inputs$finaldf, reactive_inputs$subtitle, reactive_inputs$savetitle)
    smoothedRHFplot(reactive_inputs$finaldf, reactive_inputs$subtitle, reactive_inputs$savetitle)
    smoothedNRHFplot(reactive_inputs$finaldf, reactive_inputs$subtitle, reactive_inputs$savetitle)
    }
  })
  
  # Render the plot using the reactive sample_results
  output$plot <- renderPlotly({
    req(reactive_inputs$finaldf)  # Ensure results exist
    res <- reactive_inputs$finaldf

    plot_obj <- switch(input$plot_choice,
                       "MHF" = MHFplots(res, reactive_inputs$subtitle, reactive_inputs$savetitle),
                       "Overlay" = overlayplot(res, reactive_inputs$subtitle, reactive_inputs$savetitle),
                       "THF" = smoothedTHFplot(res, reactive_inputs$subtitle, reactive_inputs$savetitle),
                       "RHF" = smoothedRHFplot(res, reactive_inputs$subtitle, reactive_inputs$savetitle),
                       "NRHF" = smoothedNRHFplot(res, reactive_inputs$subtitle, reactive_inputs$savetitle),
                       "Signal closeup" = tempsignaloverlay(reactive_inputs$df2, reactive_inputs$subtitle, reactive_inputs$savetitle))
    
    ggplotly(plot_obj, tooltip = c("x", "y", "text"))
  })
}

shinyApp(ui = ui, server = server)

