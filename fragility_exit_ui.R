output$fragility_exits_ui <- renderUI({
page_sidebar(

  sidebar = sidebar(width = 400, fillable_mobile = TRUE,
                    h3("Input",style = "background-color: #0d2b56;color: white !important; text-align: center;"),
                    selectInput(inputId="Data_input", label = "Input data", choices=datavariable, selected="VDemCY"),
                    selectInput(inputId="Year_input", label="Reference period", choices =YearList$WGI), 
                    selectInput(inputId="PCA_input", label="Input indicators",choices=PCA_Varlist$WGI, multiple = TRUE, selected=default_indicators$WGI),
                    selectInput(inputId="PCA_standardization", label="PCA standardization", choices=standardization_choices, selected=default_standardization),
                    #hr(),
                    selectInput(inputId="Country_select_type", label="Country group", choices=geo_group),
                    selectInput(inputId="Country_select", label="Selected country", choices=Map_data$WGI$`Country.Territory`, selected =Map_data$WGI$`Country.Territory`[1] , width="100%"),
                    uiOutput("Income_note_ui"),

                   # hr(),
                    radioButtons(inputId="Cutoff_type", label="Fragility threshold", choices=cutoff_choices, selected=default_cutoff),
                    uiOutput("Cutoff_note_ui"),
                    # Grey out single radio options from the server (used to
                    # disable "Absolute" while "Annual" PCA is selected).
                    tags$script(HTML("
                      Shiny.addCustomMessageHandler('toggleRadioOption', function(msg) {
                        var el = document.querySelector('input[name=\"' + msg.id + '\"][value=\"' + msg.value + '\"]');
                        if (!el) return;
                        el.disabled = msg.disabled;
                        var lab = el.closest('label') || el.parentElement;
                        if (lab) lab.style.opacity = msg.disabled ? 0.4 : 1;
                      });")),
                    radioButtons(inputId="Index_type", label="Type of indicators", choices = c("Raw", "Composite"), selected="Composite", inline=TRUE),
                    selectInput(inputId="Output_indicator", label="Output indicator", choices=outputvariable, selected=default_output_indicator),
                    sliderInput(input="Percentile_Value", label="Sucess threshold (percentiles)", min=min(Yearlydata$Percent), max=max(Yearlydata$Percent), value=c(30,35), dragRange = TRUE, sep="",step=5, width="100%" ),
                    #hr(),
                    sliderInput(input="Criterium_Value", label="Success threshold (year)", min=1, max=length(YearList$WGI), value=5,  sep="",step = 5, width="100%" ),
                    
                    #hr(),
                    span(style="font-size:16px; font-weight:1000; color: white !important;", "Fragility Level (Map)"),
                    
                    sliderInput(input="Medium_Treshold", label="Very High Fragility", min=min(Yearlydata$Percent), max=max(Yearlydata$Percent), value=15,  sep="",step=5 , width="100%"),
                    sliderInput(input="High_Treshold", label="High Fragility", min=min(Yearlydata$Percent), max=max(Yearlydata$Percent), value=25,  sep="",step=5 , width="100%"),
                    sliderInput(input="Very_High_Treshold", label="Medium Fragility", min=min(Yearlydata$Percent), max=max(Yearlydata$Percent), value=35,  sep="",step=5, width="100%" ),
                    #hr()
                    
  ),

  fluidRow(
    h3("Output",style = "background-color: #0d2b56;color: white !important; text-align: center;"),
    column(6, uiOutput("Groupinfobox")), column(6, uiOutput("Mapbox")),
    column(6, uiOutput("PCAinfobox")),column(6, uiOutput("ExitTransBox")),
    h3("Table Output",style = "background-color: #0d2b56;color: white !important; text-align: center;"),
     column(12, uiOutput("SuccessTab"))
    #)
  )  
)
  
  
  
})




output$PCAinfobox <- renderUI({
  div(class = "graphclass",
      highchartOutput("PCAGraph"))
})
output$ExitTransBox <- renderUI({
  div(class = "graphclass",
      highchartOutput("TrendGraph"))
})

output$Mapbox <- renderUI({
  div(class = "graphclass", highchartOutput("GeoMap"))
})

output$Groupinfobox <- renderUI({
  div(class = "graphclass", highchartOutput("PieMap"))
})

output$SuccessTab <- renderUI({
  div(class = "graphclass",
      tabsetPanel(
        #tabPanel("Output Table",  dataTableOutput("Output_data")),
        tabPanel("Success Table", dataTableOutput("success_data")),
        tabPanel(
          "Fragility State Table",
          dataTableOutput("fragility_data")
        ),
        tabPanel("PCA Output Data", dataTableOutput("PCAoutputdata")),
        tabPanel("Percentile Data", dataTableOutput("Percoutputdata"))
      ))
  
})


indexdata <- reactive({
  temp <- Index_data[[input$Data_input]]
  
  return(temp)
})

mapdata <- reactive({
  temp <- Map_data[[input$Data_input]]
  return(temp)
})

InputYear <- reactive({
  temp <- YearList[[input$Data_input]]
  return(temp)
})

# Years shown under the selected PCA standardization ("Pooled 1971-2022"
# hides years after 2022).
WindowYear <- reactive({
  window_years(InputYear(), input$PCA_standardization)
})

# Effective cut-off type. A single absolute threshold is not meaningful on
# composite scores rescaled each year, so "Annual" + Composite always uses
# relative (year-specific) cut-offs.
absolute_locked <- reactive({
  identical(input$PCA_standardization, "annual") && identical(input$Index_type, "Composite")
})
cutoff_absolute <- reactive({
  identical(input$Cutoff_type, "absolute") && !absolute_locked()
})

observe({
  locked <- absolute_locked()
  if (locked && identical(isolate(input$Cutoff_type), "absolute")) {
    updateRadioButtons(session = session, inputId = "Cutoff_type", selected = "relative")
  }
  session$sendCustomMessage("toggleRadioOption",
                            list(id = "Cutoff_type", value = "absolute", disabled = locked))
})

output$Cutoff_note_ui <- renderUI({
  msg <- if (absolute_locked()) {
    "Absolute is not available with Annual PCA: annual scores are rescaled every year and cannot be compared across years."
  } else if (cutoff_absolute()) {
    paste0("One threshold computed over all country-years ", min(WindowYear()), "–", max(WindowYear()), " and applied to every year.")
  } else {
    "Thresholds computed separately for each year (e.g. the worst 30% of countries in that year)."
  }
  helpText(style = "color: #cccccc !important;", msg)
})

output$Income_note_ui <- renderUI({
  req(input$Country_select_type == "Income.group")
  helpText(style = "color: #cccccc !important;", income_note)
})

# Year-specific World Bank income group for the selected year
mapdata_year <- reactive({
  map_for_year(mapdata(), Income_yearly, input$Year_input)
})

# Choices for "Selected country" given the grouping
group_choices <- function(type) {
  if (identical(type, "Income.group")) {
    sort(unique(Income_yearly$Income.group))
  } else {
    sort(unique(mapdata()[[type]]))
  }
}

# The first value of PCA_standardization arrives when the sidebar is rendered;
# the Data_input observer already sets the year list then, so only react to
# later changes (otherwise a stale initial year would be kept).
std_seen <- reactiveVal(FALSE)
observeEvent(input$PCA_standardization, {
  if (!std_seen()) { std_seen(TRUE); return() }
  yrs <- WindowYear()
  updateSelectInput(session = session,
                    inputId = "Year_input",
                    choices = yrs,
                    selected = keep_or_default(input$Year_input, yrs, max(yrs)))
})

InputPACVar <- reactive({
  temp <- PCA_Varlist[[input$Data_input]]
  return(temp)
})

Percentile_type_reac <- reactive({
  if (input$Index_type == "Raw") {
    temp <- InputPACVar()
    temp[temp %in% input$PCA_input]
  } else{
    outputvariable
    
  }
})

observeEvent(input$PCA_input, {
  new_choices <- Percentile_type_reac()
  updateSelectInput(session = session,
                    inputId = "Output_indicator",
                    choices = new_choices,
                    selected = keep_or_default(input$Output_indicator, new_choices, new_choices[1]))
})



observeEvent(input$Data_input, {
  #Criterium_Value
  country <- group_choices(input$Country_select_type)

  #print(unlist(country))
  updateSelectInput(session = session,
                    inputId = "Year_input",
                    choices = WindowYear(),
                    selected = WindowYear()[1])
  # Preferred default indicators for this source (falls back to its first 3
  # variables for any source without an explicit preference, e.g. FSI).
  preferred_selected <- default_indicators[[input$Data_input]]
  if (is.null(preferred_selected)) preferred_selected <- InputPACVar()[1:3]
  updateSelectInput(
    session = session,
    inputId = "PCA_input",
    choices = InputPACVar(),
    selected = preferred_selected
  )
  # Index_type (Raw/Composite) is intentionally left as-is here (not reset)
  # so a Composite/Varying setup persists across Input-data switches instead
  # of snapping back to Raw every time.
  new_output_choices <- if (input$Index_type == "Raw") InputPACVar() else outputvariable
  updateSelectInput(session = session,
                    inputId = "Output_indicator",
                    choices = new_output_choices,
                    selected = keep_or_default(input$Output_indicator, new_output_choices, new_output_choices[1]))
  updateSliderInput(
    session = session,
    inputId = "Criterium_Value",
    min = 1,
    max = length(WindowYear())
  )
  updateSelectInput(session = session,
                    inputId = "Country_select",
                    choices = country)
  
  
})
observeEvent(input$Percentile_Value, {
  updateRadioButtons(
    session = session,
    inputId = "Percentile_success",
    choices = paste0(input$Percentile_Value, "th percentile"),
    inline = TRUE
  )
  
  
})

observeEvent(input$Medium_Treshold, {
  updateSliderInput(
    session = session,
    inputId = "High_Treshold",
    min = input$Medium_Treshold,
    max = max(Yearlydata$Percent)
  )
  
  
})

observeEvent(input$High_Treshold, {
  updateSliderInput(
    session = session,
    inputId = "Very_High_Treshold",
    min = input$High_Treshold,
    max = max(Yearlydata$Percent)
  )
  
  
})

observeEvent(input$Index_type, {
  new_choices <- Percentile_type_reac()
  updateSelectInput(session = session,
                    inputId = "Output_indicator",
                    choices = new_choices,
                    selected = keep_or_default(input$Output_indicator, new_choices, new_choices[1]))


})

observeEvent(input$Country_select_type, {
  country <- group_choices(input$Country_select_type)
  updateSelectInput(session = session,
                    inputId = "Country_select",
                    choices = country)
})

observeEvent(input$downdata,{
 
  showModal(DownloadModal(divid='downdata', csvid='CSV', xlsxid='XLSX'))
})

# output$CSV<-downloadHandler(
#   
#   filename = function(){
#     
#     if(input$downdata=="PCA"){
#       paste0("PCA-", Sys.Date(), ".csv")
#     }else{
#       if(input$downdata=="PERC"){
#         paste0("PERC-", Sys.Date(), ".csv")
#       }else{
#         if(input$downdata=="FRAG"){
#           paste0("FRAG-", Sys.Date(), ".csv")
#         }else{
#           if(input$downdata=="SUCC"){
#             paste0("SUCC-", Sys.Date(), ".csv")
#           }
#         }
#       } 
#     }
#     
#   },
#   content = function(file){
#     if(input$downdata=="PCA"){
#       data<-PCAoutputdata_func()
#     }else{
#       if(input$downdata=="PERC"){
#            data<-Percoutputdata_func()
#       }else{
#         if(input$downdata=="FRAG"){
#           data<-fragility_data_func()
#         }else{
#           if(input$downdata=="SUCC"){
#             data<-exitdrop_func()
#           }
#         }
#       }
#     }
#     
#     
#     write.csv(data,file, row.names = FALSE)
#   }
# )
# 
# 
# output$XLSX<-downloadHandler(
#   
#   filename = function(){
#     if(input$downdata=="PCA"){
#       paste0("PCA-", Sys.Date(), ".xlsx")
#     }else{
#       if(input$downdata=="PERC"){
#         paste0("PERC-", Sys.Date(), ".xlsx")
#       }else{
#         if(input$downdata=="FRAG"){
#           paste0("FRAG-", Sys.Date(), ".xlsx")
#         }else{
#           if(input$downdata=="SUCC"){
#             paste0("SUCC-", Sys.Date(), ".xlsx")
#           }
#         }
#       } 
#     }
#   },
#   content = function(file){
#     if(input$downdata=="PCA"){
#       data<-PCAoutputdata_func()
#     }else{
#       if(input$downdata=="PERC"){
#         print("toto")
#         data<-Percoutputdata_func()
#         print(data)
#       }else{
#         if(input$downdata=="FRAG"){
#           data<-fragility_data_func()
#         }else{
#           if(input$downdata=="SUCC"){
#             data<-exitdrop_func()
#           }
#         }
#       }
#     }
#     write.xlsx(data,file, colNames = TRUE)
#   }
# )


# ---- Helpers ----
data_to_download <- reactive({
  req(input$downdata)  # stoppe tant que c'est NULL
  switch(input$downdata,
         "PCA"  = PCAoutputdata_func(),
         "PERC" = Percoutputdata_func(),
         "FRAG" = fragility_data_func(),
         "SUCC" = exitdrop_func(),
         NULL   # valeur par défaut si inconnu
  )
})

file_prefix <- reactive({
  req(input$downdata)
  switch(input$downdata,
         "PCA" = "PCA", "PERC" = "PERC", "FRAG" = "FRAG", "SUCC" = "SUCC",
         "DATA"
  )
})

# ---- CSV ----
output$CSV <- downloadHandler(
  filename = function() sprintf("%s-%s.csv", file_prefix(), Sys.Date()),
  contentType = "text/csv",
  content = function(file) {
    df <- data_to_download()
    #print(df)
    shiny::validate(shiny::need(!is.null(df), "Aucune donnée à exporter."))
    utils::write.csv(df, file, row.names = FALSE)
    # ou readr::write_csv(df, file) si tu préfères
  }
)

# ---- XLSX ----
output$XLSX <- downloadHandler(
  filename = function() sprintf("%s-%s.xlsx", file_prefix(), Sys.Date()),
  contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
  content = function(file) {
    df <- data_to_download()
    shiny::validate(shiny::need(!is.null(df), "Aucune donnée à exporter."))
    # openxlsx::write.xlsx ou writexl::write_xlsx (choisis un seul paquet)
    openxlsx::write.xlsx(df, file) 
    # writexl::write_xlsx(df, path = file)
  }
)



fragility_data_func<-reactive({
  
  varchar<-Percentile_type_reac()
  varcharT<-names(varchar)[varchar==input$Output_indicator]
  
  selectcol<-c("Country.Territory","Success_group","Indicator")
  renamecol<-c("Country name","Fraigility State",varcharT)
  #print(eval(renamecol))
  if(input$Country_select_type!="Country.Territory") {
    selectcol<-c("Country.Territory",input$Country_select_type,"Success_group","Indicator")
    namechsr<-names(geo_group)[geo_group==input$Country_select_type]
    renamecol<-c("Country name",namechsr, "Fraigility State", varcharT)
    
  }
  temp <- success_grouping() |>
    select(all_of(selectcol)) |>
    arrange(Success_group) |>
    rowwise() |>
    mutate(Success_group = names(class_group)[Success_group], Indicator = round(Indicator, 2)) |>
    arrange(Indicator) |>
    rename_with(~ all_of(renamecol), all_of(selectcol))
  
  return(temp)
})  

# observeEvent(input$Year_input,{
#   #selectcol<-c("Country.Territory", "Year", input$Output_indicator)
#   
#   temp<-Percoutputdata_func()
#   print(temp)
# })

Percoutputdata_func<-reactive({
  selectcol<-c("Country.Territory", "Year", input$Output_indicator)
  temp<-PCA_reactive_df()
  temp<-temp[["ind"]]|>as_tibble()|>
    select(all_of(selectcol))
  res_df<-percentile_table(temp, input$Output_indicator, absolute = cutoff_absolute())
  return(res_df|>
           ungroup())
})


PCAoutputdata_func<-reactive({
  temp<-PCA_reactive_df()
  
  selectcol<-c("Country.Territory", "Year", "Factor1", "Factor2", "NFactor1", "NFactor2")
  temp<-temp[["ind"]]|>as_tibble() |>
    select(all_of(selectcol))|>
    rename(`Country Name`=`Country.Territory`,
           `Loading Factor 1`=Factor1,
           `Loading Factor 2`=Factor2,
           `Loading Factor 1 Normalized`=NFactor1,
           `Loading Factor 2 Normalized`=NFactor2)
  return(temp)
}) 


# Group_list_func<-reactive({
#   mapdf<-
#   return(mapdf)
#
# })
PCA_reactive_df <- reactive({
  
  
  if (length(input$PCA_input) >= 3) {
    # print(head(indexdata()))
    # print(input$PCA_input)
    # print(InputYear())
    # Annual: one PCA per year (original). Pooled: one PCA over all
    # country-years of the window (see script/standardization.R).
    temp <- run_pca(
      data = indexdata(),
      years = InputYear(),
      pcavar = input$PCA_input,
      mode = input$PCA_standardization,
      reverse_vars = reverse_coded_vars
    )
    
    return(temp)
  }
  
})

Percentile_func <- reactive({
  result <- list()
  temp <- PCA_reactive_df()
  temp <- temp[["ind"]] |> as_tibble() |>
    gather(key = "Index",
           value = "value",
           -`Country.Territory`,
           -Year) |>
    filter(Index == input$Output_indicator)
  
  # Reverse-coded raw indicators (e.g. political violence, regime corruption)
  # run "high = more fragile" on their native V-Dem scale. Flip sign so the
  # plotted trend line and threshold lines read "low = more fragile"
  # consistently with the other raw indicators and the Composite index (see
  # exitdrop_func / success_grouping, which use the same convention).
  if (input$Output_indicator %in% reverse_coded_vars) {
    temp <- temp |> mutate(value = -value)
  }
  
  
  
  percent <- as.numeric(input$Percentile_Value) / 100
  
  # Relative: cut-off lines per year. Absolute: one line over all
  # country-years in the window.
  percent_df <- cutoff_lines(temp, probs = percent, absolute = cutoff_absolute(),
                             years = sort(unique(temp$Year)))
  result$source_df <- temp
  result$percent_df <- percent_df
  return(result)
})



success_grouping <- reactive({
  mapdf <- mapdata_year()
  temp <- PCA_reactive_df()
  temp <- temp[["ind"]] |> as_tibble() |>
    gather(key = "Index",
           value = "value",
           -`Country.Territory`,
           -Year) |>
    filter(Index == input$Output_indicator)

  # See exitdrop_func: flip sign for reverse-coded raw indicators so the
  # Map/Distribution/Fragility State Table classify consistently.
  if (input$Output_indicator %in% reverse_coded_vars) {
    temp <- temp |> mutate(value = -value)
  }

  # Map classes use exactly the slider percentiles: Very high <= first
  # slider, High <= second, Medium <= third, Low above. (Before Dec 2026 the
  # app counted P5..P95 cut-offs exceeded, which shifted every class up by
  # one step, e.g. "15" behaved like P20.)
  per_temp <- map_classes(
    temp,
    year = as.numeric(input$Year_input),
    pcts = c(input$Medium_Treshold, input$High_Treshold, input$Very_High_Treshold),
    absolute = cutoff_absolute()
  )

  tempmap <- left_join(per_temp, mapdf, by = "Country.Territory")
  return(tempmap)
})
#---------------------------- Graphics ---------------------------

output$PCAGraph <- renderHighchart({
  tryCatch({
    pca_list <- InputPACVar()
    
    #print( pca_list)
    temp <- PCA_reactive_df()
    
    #ffff<<-temp
    temp_eig <- temp[["eig"]] |> as_tibble()
    
    
    temp_eig <- temp_eig |>
      filter(Year == as.numeric(input$Year_input)) |> select(all_of(starts_with("eig")))
    
    
    temp_var <- temp[["var"]] |> as_tibble() |>
      filter(Year == as.numeric(input$Year_input)) |>
      ungroup() |> select(c(Factor1, Factor2, CFactor1, CFactor2, PCAVAR))
    
    temp_PCA <- temp_var |> select(c(Factor1, Factor2, PCAVAR)) |> mutate(VarLabel =
                                                                            names(pca_list)[pca_list %in% PCAVAR])
    
    temp_PCA <- bind_rows(temp_PCA, temp_PCA |> mutate(Factor1 = 0, Factor2 =
                                                         0)) |>
      mutate(Factor1 = as.numeric(Factor1),
             Factor2 = as.numeric(Factor2))
    
    # print(temp_PCA)
    
    p <- highchart()|>
      #hc_size(width = 100, height = 600)|>
      hc_chart(
               # marginTop = 60,
               #   marginRight = 10,
               #   marginBottom = 60,
               #   marginLeft = 10,
                 backgroundColor = "#ffffff",
                 shadow = TRUE) |>
      hc_xAxis(
        plotLines = list(
          list(
            label = list(text = ""),
            color = "black",
            width = 2,
            value = 0,
            dashStyle = 'ShortDot'
          )
        ),
        max = 1,
        min = -1,
        title = list(text = paste0(
          "Axe 1", " (", round(unlist(temp_eig$eig1), 1), "%", ")"
        ))
      ) |>
      hc_yAxis(
        plotLines = list(
          list(
            label = list(text = ""),
            color = "black",
            width = 2,
            value = 0,
            dashStyle = 'ShortDot'
          )
        ),
        max = 1,
        min = -1,
        title = list(text = paste0(
          "Axe 2", " (", round(unlist(temp_eig$eig2), 1), "%", ")"
        ))
      ) |>
      
      hc_plotOptions(series = list(
        borderColor = "black",
        marker = list(enabled = FALSE, states = list(hover = list (enabled =
                                                                     F)))
      )) |> hc_legend(enabled = FALSE) |>
      hc_title(text = "Relation between Indicators (PCA)", align = "center") |>
      hc_add_theme(hc_theme_elementary()) |>
      hc_exporting(enabled = T) |>
      hc_credits(enabled = F) |>
      # hc_add_series(
      #   data = circ,
      #   type = "polygon",
      #   hcaes(x = x, y = y),
      #   color = "rgba(222,235,255,.8)",
      #   name = ""
      # ) |>
      hc_add_series(
        data = temp_PCA,
        type = "line",
        tooltip = list(pointFormat = "Axe 1: {point.Factor1: ,.2f} <br> Axe 2: {point.Factor2:,.2f}"),
        hcaes(
          x = Factor1,
          y = Factor2,
          group = VarLabel,
          name = VarLabel
        )
      ) |>
      hc_tooltip(crosshairs = FALSE)
  }, error = function(e) {
  })
  
})

output$TrendGraph <- renderHighchart({
  tryCatch({
    nameLabel <- Percentile_type_reac()
    result <- Percentile_func()
    
    
    geo_variable <- c("Code", "Country.Territory")
    
    if (input$Country_select_type != "Country.Territory")
      geo_variable <- c("Code", "Country.Territory", input$Country_select_type)
    
    
    source_df <- result$source_df

    if (input$Country_select_type == "Income.group") {
      # Income group of each year (World Bank historical classification)
      mapdf <- mapdata() |> select(all_of(c("Code", "Country.Territory")))
      source_df <- source_df |>
        left_join(mapdf, by = "Country.Territory") |>
        left_join(Income_yearly |> select(Code, Year, Income.group),
                  by = c("Code", "Year"))
    } else {
      mapdf <- mapdata() |> select(all_of(geo_variable))
      source_df <- left_join(source_df, mapdf, by = "Country.Territory")
    }

    source_df <- source_df |>
      group_by(across(all_of(
        c("Year", input$Country_select_type)
      )
      )) |>
      summarise(value = mean(value, na.rm = TRUE),
                .groups = "drop") |>
      filter(get(input$Country_select_type) == input$Country_select) |>
      ungroup()
    

    
    percent_df <- result$percent_df |> ungroup()
    
    p <- highchart()|>
      hc_chart(
               # marginTop = 60,
               # marginRight = 10,
               # marginBottom = 60,
               # marginLeft = 10,
               backgroundColor = "#ffffff",
               shadow = TRUE)|>
      hc_yAxis(title = list(text = "Fragility indicator")) |>
      hc_xAxis(title = list(text = "Reference period (year)")) |>
      hc_plotOptions(series = list(
        borderColor = "black",
        marker = list(enabled = FALSE, states = list(hover = list (enabled =
                                                                     F)))
      )) |>
      hc_title(
        text = paste("Trend in fragility:", input$Country_select),
        align = "center"
      ) |>
      hc_add_theme(hc_theme_elementary()) |>
      hc_exporting(enabled = T) |>
      hc_credits(enabled = F) |>
      hc_add_series(
        data = source_df,
        name = names(nameLabel)[nameLabel == input$Output_indicator],
        type = "line",
        tooltip = list(pointFormat = "Value: {point.value:,.2f}"),
        hcaes(x = Year, y = value),
        color = "blue"
      ) |>
      hc_add_series(
        data = percent_df,
        type = "line",
        dashStyle = 'ShortDot',
        tooltip = list(pointFormat = "Value: {point.Percent_value:,.2f}"),
        hcaes(
          x = Year,
          y = Percent_value,
          group = Percentile,
          name = Percentile
        ),
        color = c("red", "green")
      )
    
    p
  }, error = function(e) {
  })
  
  
})

output$GeoMap <- renderHighchart({
  tryCatch({
    temp <- success_grouping()#|>filter(Year==as.numeric(input$Year_input))
    
    
    
    
    highchart() |>
      hc_chart(
        # marginTop = 60,
        # marginRight = 10,
        # marginBottom = 60,
        # marginLeft = 10,
        backgroundColor = "#ffffff",
        shadow = TRUE)|> 
        hc_add_series_map(
        map =  map,
        df = temp,
        name = "Fragility Characteristic",
        value = "Success_group",
        joinBy = c("iso-a3", "Code"),  # Ensure this column exists
        dataLabels = list(enabled = FALSE)
      ) |>
      hc_colorAxis(dataClassColor = "category", dataClasses = listcolor1) |>
      hc_legend(
        align = 'right',
        verticalAlign = 'bottom',
        x = 0,
        y = 0,
        floating = TRUE,
        borderWidth = NULL,
        backgroundColor = 'white'
      ) |>
      hc_mapNavigation(enabled = TRUE, enableButtons = FALSE) |>
      hc_plotOptions(series = list(stacking = FALSE)) |>
      hc_title(text = "Levels of Fragility: Map", align = "center") |>
      hc_subtitle(#text = "Source: Our computations",
        verticalAlign = 'bottom',
        align = 'left') |>
      hc_credits(enabled = F) |>
      hc_exporting(enabled = T)
  }, error = function(e) {
  })
  
  
})

output$PieMap <- renderHighchart({
  tryCatch({
    name_variable <- Percentile_type_reac()
    
    canvasClickFunctionPie <- JS(
      "function(event) {Shiny.onInputChange('canvasClickedPie', [this.name, event.point.name]);}"
    )
    
    geo_variable <- c("Char_group", "Country.Territory")
    if (input$Country_select_type != "Country.Territory")
      geo_variable <- c("Char_group", input$Country_select_type)
    
    temp <- success_grouping() |>
      rowwise() |>
      mutate(Char_group = names(class_group)[Success_group]) |>
      group_by(across(all_of(geo_variable))) |>
      summarise(Indicator = mean(Indicator, na.rm = T),
                nchild = n(),
                .groups = "drop") |> group_by(Char_group) |> mutate(prop = nchild / sum(nchild, na.rm =
                                                                                          T) * 100) |> ungroup()
    
    #print(temp)
    temp_parent <- temp |> group_by(Char_group) |>
      summarise(
        Indicator = mean(Indicator, na.rm = T),
        nparent = sum(nchild, na.rm = T),
        .groups = "drop"
      ) |>
      ungroup() |> mutate(
        prop = nparent / sum(nparent, na.rm = T) * 100,
        lcolor = ifelse(
          Char_group == "Very high",
          "#FF0000",
          ifelse(
            Char_group == "High",
            "#FF5E00",
            ifelse(Char_group == "Medium", "#FFFF00", "#009d00")
          )
        )
      )
    #print(temp_parent)
    if (input$Country_select_type != "Country.Territory") {
      df_drilldown <- temp |>
        group_nest(Char_group) |>
        mutate(
          id = Char_group,
          type = "pie",
          innerSize = '20%',
          height = '60%',
          data = map(
            data,
            mutate,
            name = get(input$Country_select_type),
            y = prop,
            nchild = nchild,
            indicator = Indicator
          ),
          data = map(data, list_parse),
          allowPointSelect = TRUE
        )
      
      texttool <- paste(
        names(name_variable)[name_variable == input$Output_indicator],
        ': {point.indicator:,.1f}<br>
                   Country Count: {point.nchild:,.0f}<br> Proportion : {point.prop:,.1f}%'
      )
      
    } else{
      df_drilldown <- temp |>
        group_nest(Char_group) |>
        mutate(
          id = Char_group,
          type = "column",
          
          data = map(
            data,
            mutate,
            name = get(input$Country_select_type),
            y = Indicator,
            nchild = nchild,
            indicator = Indicator
          ),
          data = map(data, list_parse),
          allowPointSelect = TRUE
        )
      
      texttool <- paste(
        names(name_variable)[name_variable == input$Output_indicator],
        ': {point.indicator:,.1f}<br>
                    Proportion : {point.prop:,.1f}%'
      )
    }
    
    
    
    p <- highchart() |>
      hc_title(text = "Levels of Fragility: Distribution",
               style = gtitlestyle,
               align = "center") |>
      hc_subtitle(text = "(Distribution by State)",
                  style = gsubtitlestyle,
                  align = "center") |>
      hc_chart(
        # marginTop = 60,
        # marginRight = 10,
        # marginBottom = 60,
        # marginLeft = 10,
        backgroundColor = "#ffffff",
        shadow = TRUE
      ) |>
      hc_add_series(
        temp_parent,
        type = "pie",
        hcaes(
          y = prop,
          name = Char_group,
          color = lcolor,
          drilldown = Char_group
        ),
        names = names(geo_group)[geo_group == input$Country_select_type],
        # dataLabels=list(enabled=T),
        # events = list(click =  canvasClickFunctionPie),
        #colour=temp_parent$lcolor,
        innerSize = '40%',
        height = "100%",
        colorByPoint = TRUE,
        tooltip = list(
          pointFormat = 'Country Count: {point.nparent:,.0f}<br>
                    Proportion :{point.prop:,.1f}%',
          useHTML = TRUE
        )
      ) |>
      hc_plotOptions(pie = list(
        events = list(click =  canvasClickFunctionPie),
        dataLabels = list(enabled = TRUE, align = 'center')
      )) |>
      
      hc_drilldown(
        allowPointDrilldown = TRUE,
        
        series = list_parse(df_drilldown),
        drillUpButton = list(relativeTo = 'spacingBox', position = list(x =
                                                                          0, y = 30))
        
      ) |> hc_legend(enabled = FALSE) |>
      hc_tooltip(pointFormat = texttool, useHTML = TRUE) |>
      hc_add_theme(hc_theme_elementary()) |>
      hc_yAxis(title = "") |>
      hc_xAxis(title = "") |>
      hc_exporting(enabled = T)
    
    p
  }, error = function(e) {
  })
  
  
})

exitdrop_func <- reactive({
  selectcol <- c("Country.Territory", "Year", input$Output_indicator)
  renamecol <- c(
    Country = "Country.Territory",
    Year = "Year",
    key = input$Output_indicator
  )
  temp <- PCA_reactive_df()
  temp <- temp[["ind"]] |> as_tibble() |>
    select(all_of(selectcol)) |>
    rename(all_of(renamecol))

  # Reverse-coded raw indicators (e.g. political violence, regime corruption)
  # run "high = more fragile", opposite of this app's low-percentile-is-fragile
  # convention. Flip sign so below_start_p/above_exit_p classify consistently
  # regardless of which raw indicator is selected (Composite is unaffected).
  if (input$Output_indicator %in% reverse_coded_vars) {
    temp <- temp |> mutate(key = -key)
  }


  #|>
  # filter(Year<=as.numeric(input$Year_input))
  
  # Relative: percentiles of each year. Absolute: percentiles of all
  # country-years in the window.
  temp <- flag_fragility(
    temp,
    probs = as.numeric(input$Percentile_Value) / 100,
    absolute = cutoff_absolute()
  )

  temp<-temp |> rename(year = Year)|>ungroup()
  

  ttres<<-as.numeric(input$Criterium_Value)
  resf <- drop_exit_func(
    df = temp ,
    TIME_THRESHOLD = as.numeric(input$Criterium_Value)
  )
  
  # Lcountry<-unique(temp$Country)
  # cdf<-NULL
  # for(cc in Lcountry ){
  #   restemp<-temp|>ungroup()|>
  #     filter(Country==cc)|> summarise(drop_exit_func(
  #                                                    below_start_p=below_start_p,
  #                                                    below_exit_p=below_exit_p,
  #                                                    above_exit_p=above_exit_p,
  #                                                    period=period,
  #                                                    nperiod=as.numeric(input$Criterium_Value),
  #                                                    year=Year))
  #   cdf<-bind_rows(cdf, bind_cols(Country=cc,restemp))
  # }
  # resf<-cdf|>filter(!(Exit_year==9999 & Drop_year==9999 & Above_ext_Per=="Never exit") )
  
  return(resf)
})

output$success_data <- renderDataTable({
  tryCatch({
    # Group rows by event type in a fixed order (Exit, then Fragility Entry),
    # chronological within each group, rather than the default
    # Country-alphabetical ordering.
    event_type_order <- c("Exit", "Fragility Entry")
    resf <- exitdrop_func()|>
      mutate(Type = factor(Type, levels = event_type_order)) |>
      arrange(Type, Year) |>
      mutate(Type = as.character(Type)) |>
      relocate(Country, Year, Type)



    renamecol <- c(
      "Country"="Country",
      "Event Year" = "Year",
      "Fragility Event" = "Type"

    )
    datatable(
      resf,
      colnames = renamecol ,
      rownames = FALSE,
      extensions = c('Buttons', 'Scroller'),
      options = list(
        pageLength = 10,
        dom = 'Bfrtip',
        deferRender = TRUE,
        scrollY = 250,
        scroller = TRUE,
        order = list(),
        buttons = list(
          "copy",
          list(
            extend = 'collection',
            text="Download data",
            action=DT::JS("function(e,dt,node,config){
                            Shiny.setInputValue('downdata','SUCC',{priority: 'event'});
              }")
            # buttons = c('copy', 'csv', 'excel', 'pdf', 'print'),
            # exportOptions = list(modifier = list(page = "all"))
            
          )
        )
        
        
      )
    )
  }, error = function(e) {
  })
  
})


output$fragility_data <- renderDataTable({
  tryCatch({
    # varchar <- Percentile_type_reac()
    # varcharT <- names(varchar)[varchar == input$Output_indicator]
    # 
    # selectcol <- c("Country.Territory", "Success_group", "Indicator")
    # renamecol <- c("Country name", "Fraigility State", varcharT)
    # #print(eval(renamecol))
    # if (input$Country_select_type != "Country.Territory") {
    #   selectcol <- c(
    #     "Country.Territory",
    #     input$Country_select_type,
    #     "Success_group",
    #     "Indicator"
    #   )
    #   namechsr <- names(geo_group)[geo_group == input$Country_select_type]
    #   renamecol <- c("Country name", namechsr, "Fraigility State", varcharT)
    #   
    # }
    # temp <- success_grouping() |> select(all_of(selectcol)) |>
    #   arrange(`Success_group`) |>
    #   rowwise() |>
    #   mutate(Success_group = names(class_group)[Success_group],
    #          Indicator = round(Indicator, 2)) |>
    #   rename_with( ~ all_of(renamecol), all_of(selectcol))
    temp<-fragility_data_func()
    
    #print(temp)
    
    datatable(
      temp ,
      rownames = FALSE,
      extensions = c('Buttons', 'Scroller'),
      options = list(
        pageLength = 10,
        dom = 'Bfrtip',
        deferRender = TRUE,
        scrollY = 250,
        scroller = TRUE,
        buttons = list(
          "copy",
          list(
            extend = 'collection',
            text="Download data",
            action=DT::JS("function(e,dt,node,config){
                            Shiny.setInputValue('downdata','FRAG',{priority: 'event'});
              }")
            # buttons = c('copy', 'csv', 'excel', 'pdf', 'print'),
            # exportOptions = list(modifier = list(page = "all"))
            
          )
        )
        
        
      )
    ) |> formatStyle("Fraigility State",
                     target = "row",
                     backgroundColor = styleEqual(
                       c("Very high", "High", "Medium", "Low"),
                       c("#FF0000", "#FF5E00", "#FFFF00", "#009d00")
                     ))
  }, error = function(e) {
  })
  
})

output$PCAoutputdata <- renderDataTable({
  tryCatch({
    # temp <- PCA_reactive_df()
    # 
    # temp <- temp[["ind"]] |> as_tibble() |>
    #   select(`Country.Territory`,
    #          Year,
    #          Factor1,
    #          Factor2,
    #          NFactor1,
    #          NFactor2) |>
    #   rename(
    #     `Country Name` = `Country.Territory`,
    #     `Loading Factor 1` = Factor1,
    #     `Loading Factor 2` = Factor2,
    #     `Loading Factor 1 Normalized` = NFactor1,
    #     `Loading Factor 2 Normalized` = NFactor2
    #   )
    temp<-PCAoutputdata_func()
    # dataaa<<-temp
    datatable(
      temp ,
      rownames = FALSE,
      extensions = 'Buttons',
      #c('Buttons', 'Scroller'),
      options = list(
        pageLength = 10,
        dom = 'Bfrtip',
        deferRender = TRUE,
        scrollY = 250,
        scroller = TRUE,
        buttons = list(
          "copy",
          list(
            extend = 'collection',
            text="Download data",
            action=DT::JS("function(e,dt,node,config){
                            Shiny.setInputValue('downdata','PCA',{priority: 'event'});
              }")
            # buttons = c('copy', 'csv', 'excel', 'pdf', 'print'),
            # exportOptions = list(modifier = list(page = "all"))
            
          )
        )
        
        
      )
    ) |>
      formatRound(colnames(temp)[-c(1:2)], 3)
    
  }, error = function(e) {
  })
})


output$Percoutputdata <- renderDataTable({
  tryCatch({
    selectcol <- c("Country.Territory", "Year", input$Output_indicator)
    temp <- PCA_reactive_df()
    
    temp <- temp[["ind"]] |> as_tibble() |>
      select(all_of(selectcol))
    
    res_df <- percentile_table(temp, input$Output_indicator, absolute = cutoff_absolute())

    datatable(
      res_df ,
      rownames = FALSE,
      extensions = c('Buttons', 'Scroller'),
      options = list(
        pageLength = 10,
        dom = 'Bfrtip',
        deferRender = TRUE,
        scrollY = 250,
        scroller = TRUE,
        buttons = list(
          "copy",
          list(
            extend = 'collection',
            text="Download data",
            action=DT::JS("function(e,dt,node,config){
                            Shiny.setInputValue('downdata','PERC',{priority: 'event'});
              }")
            # buttons = c('copy', 'csv', 'excel', 'pdf', 'print'),
            # exportOptions = list(modifier = list(page = "all"))
            
          )
        )
        
        
      )
    ) |>
      formatRound(colnames(res_df)[-c(1, 2)], 3)
  }, error = function(e) {
  })
})


# ---------------------------- Help / About ----------------------------------
output$help_ui <- renderUI({
  div(
    class = "graphclass",
    style = "background-color: white; padding: 20px; border-radius: 6px;",
    h3("Codebook and user guide"),
    p("The full documentation of the tool (data sources, variables, method, event coding, all settings and outputs, version history) is in the ",
      tags$a(href = "Fragility_Exit_Tool_Codebook_v2.pdf", target = "_blank",
             tags$b("Fragility Exit Tool: Codebook and User Guide, version 2.0 (December 2026), PDF")),
      "."),
    h3("About the settings"),
    h4("PCA standardization"),
    tags$ul(
      tags$li(tags$b("Pooled 1971–2025 (default): "),
              "one principal component analysis over all country-years from 1971 to 2025.",
              " The indicators are standardized once over the whole period and the first component is rescaled once to [-2.5, 2.5],",
              " so a country's score can be compared across years."),
      tags$li(tags$b("Pooled 1971–2022: "),
              "the same, computed over 1971–2022 only. Years after 2022 are not shown.",
              " Because an exit needs five years above the threshold, the last exit that can be observed is 2018."),
      tags$li(tags$b("Annual: "),
              "the original method, one PCA per year, with each year's scores rescaled to [-2.5, 2.5] within that year.",
              " Scores show a country's position relative to other countries in the same year and are not comparable across years.")
    ),
    h4("Fragility threshold"),
    tags$ul(
      tags$li(tags$b("Relative (default): "),
              "the percentile thresholds (e.g. P30 and P35) are computed separately for every year,",
              " so a country is fragile if it is among the worst 30% of that year."),
      tags$li(tags$b("Absolute: "),
              "one threshold computed over all country-years in the selected period and applied to every year.",
              " Not available with Annual PCA, because annual scores are rescaled each year.",
              " The absolute threshold differs slightly between the 1971–2025 and 1971–2022 periods.")
    ),
    h4("Fragility levels on the map"),
    p("The map uses the three slider values as percentile thresholds for the selected year (or for all years with an absolute threshold):",
      " Very high fragility at or below the first value, High at or below the second, Medium at or below the third, Low above it.",
      " Until December 2026 the map placed each class one step higher (e.g. a setting of 15 behaved like 20); this has been corrected."),
    h4("Income group"),
    p(income_note),
    p("Source: The World Bank, Historical classification by income (OGHIST), World Development Indicators, CC BY 4.0.")
  )
})
