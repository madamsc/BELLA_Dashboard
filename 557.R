library(shiny)
library(bslib)
library(plotly)
library(dplyr)
library(haven)
library(shinyWidgets)
library(tidyr)
library(readr)
library(leaflet)
library(rnaturalearth)
library(countrycode)
library(sf)
library(thematic)
library(colorspace)

#options(warn = -1)
# Data Loading ------------------------------------------------------------

read_sas_to_env <- function(file_names, path = "data", envir = .GlobalEnv) {
  for (fname in file_names) {
    assign(fname, read_sas(file.path(path, paste0(fname, ".sas7bdat"))), envir = envir)
  }
}

# Usage
file_names <- c(
  "ds1", "dm", "rand", "ae", "mh", "cm", "rs", "lab", "ch", "hm",
  "ex", "ex2", "ex3", "subject", "death", "dc", "stn", "patpc", "path", "ds2", "ds02", "ds03", "ds04"
)

read_sas_to_env(file_names)

# Global Variables --------------------------------------------------------

number_enrolled <- length(which(rand$ENRLYN == "Yes"))
desired_breaks <- c(1, 7, 14, 21, 28, 35, 42, 49, 56, 63, 70, 77, 84, 91, 98) 
color_list <- c("#3FB618", "#FF0039", "#9954BB", "#FF7518", "#2780E3", "#373A3C")

# Helper functions --------------------------------------------------------

# Creates sidebar for each panel
subject_site_sidebar <- function(subject_choice, site_choice, open) {
  sidebar(open = open,
    selectizeInput("subject", "Filter by Subject ID:",
                   choices = unique(subject_choice),
                   selected = NULL,       
                   multiple = TRUE,
                   options = list(placeholder = "All")),
    selectizeInput("site", "Filter by Site Number:",
                   choices = unique(site_choice),
                   selected = NULL,
                   multiple = TRUE,
                   options = list(placeholder = "All"))
  )
}

# Paste a number and its percentage of enrollment [ex. 1 (3%)]
number_percent <- function(n) {
  paste0(n, " (", 
        round(n/number_enrolled * 100), "%)")
}

# Theme -------------------------------------------------------------------
theme <- bs_theme(preset = "cosmo")
thematic::thematic_shiny()

# UI ----------------------------------------------------------------------
ui <- fluidPage(theme = bs_theme(preset = "cosmo"), 
                tags$head(
                  tags$style(HTML("
    /* Sticky navbar */
    .navbar {
      position: sticky;
      top: 0;
      z-index: 1050;
    }

    /* Optional: tidy spacing and appearance */
    .layout-sidebar main {
      padding-top: 1rem;
    }
  "))),
  page_navbar(
  title = "BELLA Dashboard",

## Trials Overview ---------------------------------------------------------
    nav_panel("Trials Overview",
              layout_sidebar(
                sidebar = subject_site_sidebar(rand$SUBJECT[rand$ENRLYN == "Yes"], rand$SITENUMBER[rand$ENRLYN == "Yes"], FALSE),
              layout_columns(
                  value_box(title = "Number Screened", length(ds1), 
                            showcase = icon("users", style = "font-size: 4vw;"), theme = "primary", 
                            style = "text-align: center;"),
                  value_box(title = "Number Enrolled", 
                            length(which(rand$ENRLYN == "Yes")), 
                            showcase = icon("clipboard-list", 
                                            style = "font-size: 4vw;"), 
                            theme = "success", style = "text-align: center;"),
                  value_box(title = "Number Treated", 
                            length(unique(c(ex$SUBJECTID, ex2$SUBJECTID, 
                                            ex3$SUBJECTID))), 
                            showcase = icon("medkit", style = "font-size: 4vw;"), 
                            theme = "info", style = "text-align: center;"),
                  value_box(title = "Number Discontinued", 
                            length(unique(ds2$SUBJECT)), 
                            showcase = icon("circle-xmark", style = "font-size: 4vw;"), 
                            theme = "warning", style = "text-align: center;"),
                  col_widths = c(3,3,3,3)
                  
              ),              
              card(
                card_header("Site Locations", class = "bg-light text-center"),
                card_body(leafletOutput("Map"))
              ),
               card( card_header("Cumulative Enrollment",
                                  class = "bg-light text-center"),
                card_body(plotlyOutput("enrollmentPlot"))
              ),
              card(card_header("Raw Data Output", class = "bg-light text-center"), 
                   style = "height: 150px;", tableOutput("clicked"))
              )),
#
## Demographics ------------------------------------------------------------
nav_panel("Demographics",
  layout_sidebar(
    sidebar = subject_site_sidebar(rand$SUBJECT[rand$ENRLYN == "Yes"], rand$SITENUMBER[rand$ENRLYN == "Yes"], FALSE),
              layout_columns(
                card(
                  card_header("Geographic Distribution of Subjects", 
                              class = "bg-light text-center"),
                  card_body(plotlyOutput("Mappie")),
                ),
                card(
                  card_header("Age Distribution of Subjects", 
                              class = "bg-light text-center"),
                  card_body(plotlyOutput("childBPlot")),
                ),
                card(
                  card_header("Country Distribution of Subjects",
                              class = "bg-light text-center"), 
                  card_body(plotlyOutput("country"))),
                col_widths = c(4,4,4)),
              layout_columns(
                card(
                  card_header("Racial Composition of Subjects",
                              class = "bg-light text-center"),
                  card_body(plotlyOutput("Race"))),
                card(
                  card_header("Ethnic Composition of Subjects",
                              class = "bg-light text-center"),
                  card_body(plotlyOutput("Ethnicity"))),
                col_widths = c(6,6)
              )
    )),

## Disposition -------------------------------------------------------------
nav_panel("Disposition",
          layout_sidebar(
            sidebar = subject_site_sidebar(ds2$SUBJECT, ds2$SITENUMBER, FALSE),
            card(card_header("Study Discontinuation", class = "bg-light text-center"),
                 card_body(plotlyOutput("disc"))),
            layout_columns(
              value_box("Patients Discontinued Relacorilant",number_percent(length(ds02$SUBJECT)),
                        theme = "info"),
              value_box("Patients Discontinued Nab-Paclitxel", number_percent(length(ds03$SUBJECT)),
                        theme = "danger"),
              value_box("Patients Discontinued Bevacizumab", number_percent(length(ds04$SUBJECT)),
                        theme = "primary")),
            layout_columns(
            card(card_header("Relacroilant Discontinuation", class = "bg-light text-center"),
                 card_body(plotlyOutput("reladisc"))),
            card(card_header("Nab-paclitaxel Discontinuation", class = "bg-light text-center"),
                 card_body(plotlyOutput("nabdisc"))),
            card(card_header("Bevacizumab Discontinuation", class = "bg-light text-center"),
                 card_body(plotlyOutput("bevadisc"))),
            col_widths = c(4,4,4)),
          )),

## Disease History ---------------------------------------------------------
nav_panel("Disease History",
          layout_sidebar(sidebar = subject_site_sidebar(dc$SUBJECT, dc$SITENUMBER, FALSE),
            layout_columns(
              card(card_header("Primary Diagnosis", class = "bg-light text-center"), 
                   card_body(plotlyOutput("pdiag"))),
              card(card_header("Stage", class = "bg-light text-center"), 
                   card_body(plotlyOutput("stage"))),
              col_widths = c(5,7)),
            layout_columns(
              value_box("Patients with Prior Radiotherapy", number_percent(length(which(path$PATH3YN == "Yes"))),
                        theme = "info"),
              value_box("Patients with Prior Procedures/Surgery", number_percent(length(which(path$PATH2YN == "Yes"))),
                        theme = "primary"),
              value_box("Patients with Prior Anticancer Therapy", number_percent(length(which(path$PATH1YN == "Yes"))),
                        theme = "danger")
            ),
            layout_columns(
              card(card_header("Histology Grade", class = "bg-light text-center"), 
                   card_body(plotlyOutput("histgrade"))),
              card(card_header("Histology", class = "bg-light text-center"),
                   card_body(plotlyOutput("hist"))),
              col_widths = c(7,5)
            ),
            layout_columns(
              card(card_header("Disease Location", class = "bg-light text-center"),
                   card_body(plotlyOutput("disloc"))),
              card(card_header("Prior Anticancer Therapy", class = "bg-light text-center"),
                   card_body(plotlyOutput("antican"))),
              col_widths = c(5,7)
            )
            )),

## Labs ---------------------------------------------------------------
    nav_panel("Labs",
              layout_sidebar(sidebar = sidebar(
                selectizeInput("subject", "Filter by Subject ID:",
                               choices = unique(ch$SUBJECT),
                               selected = NULL,       
                               multiple = TRUE,
                               options = list(placeholder = "All")),
                selectizeInput("site", "Filter by Site Number:",
                               choices = unique(ch$SITENUMBER),
                               selected = NULL,
                               multiple = TRUE,
                               options = list(placeholder = "All")),
                selectizeInput("Lab", "Filter by Lab:",
                               choices = unique(lab$ANALYTENAME),
                               selected = "Neutrophils")
              ),
              card(card_header(uiOutput("absolute_header"), class = "bg-light text-center"),
                   card_body(plotlyOutput("CH"))),
              card(card_header(uiOutput("percent_header"), class = "bg-light text-center"), 
                   card_body(plotlyOutput("CREAT"))),
              card(card_header(uiOutput("change_header"), class = "bg-light text-center"),
                   card_body(plotlyOutput("CHNGE"))),
              card(card_header("Raw Data"), class = "bg-light text-center",
                   card_body(tableOutput("clicklab"))),
              )),

## Adverse Event -----------------------------------------------------------
    nav_panel("Adverse Event",
              layout_sidebar(sidebar = sidebar(
                selectizeInput("subject", "Filter by Subject ID:",
                               choices = unique(ae$SUBJECT),
                               selected = NULL,       
                               multiple = TRUE,
                               options = list(placeholder = "All")),
                selectizeInput("site", "Filter by Site Number:",
                               choices = unique(ae$SITENUMBER),
                               selected = NULL,
                               multiple = TRUE,
                               options = list(placeholder = "All")),
                selectizeInput("grade", "Grade",
                               choices = unique(ae$AETOXGR),
                               selected = NULL,       
                               multiple = TRUE,
                               options = list(placeholder = "All")),
                selectizeInput("rel", "Drug Related",
                               choices = list("Relacorilant",
                                              "Bevacizumab",
                                              "Nab-Paclitaxel"),
                               selected = NULL,       
                               multiple = TRUE,
                               options = list(placeholder = "All")),
                checkboxInput("filter_treatment", "Treatment Emergent AE", value = FALSE),
                checkboxInput("filter_serious", "Serious", value = FALSE)
                
              ),
              card(
                card_header("Adverse Events by Name and Grade", class = "bg-light text-center"),
                card_body(
                  plotlyOutput("AE"),
                  div(class = "d-flex justify-content-center", sliderInput(
                    "countRange", "Patient Count Range:",
                    min = min(table(ae$AETERM_PT)),
                    max = max(table(ae$AETERM_PT)),
                    value = c(min(table(ae$AETERM_PT)), 
                              max(table(ae$AETERM_PT))),
                    step = 1
                  ))
                ), style = "height: 800px;"),
              layout_columns(
                card(card_header("System Organ Class", class = "bg-light text-center"), 
                     card_body(plotlyOutput("SOC"), class = "text-center")),
                card(card_header("Grade", class = "bg-light text-center"), 
                     card_body(plotlyOutput("Grd"))),
                col_widths = c(8,4)
              ),
              card(
                card_header("Patients with >1 Adverse Event per SOC (%)", class = "bg-light text-center"), card_body(plotlyOutput("SOCBDWN"))
              ))),

## Patient Timelines -------------------------------------------------------
nav_panel("Patient Timelines",
          card(layout_columns(
            card(card_header("Adverse Event and Concomitent Med Timeline", 
                             class = "bg-light text-center"), card_body(
                               selectizeInput("subject2", "Pick Subject ID:",
                                              choices = unique(ae$SUBJECT),
                                              selected = NULL,       
                                              multiple = FALSE,
                                              options = list(placeholder = "None")),
                               plotlyOutput("AECM"))),
            col_widths = 12)
          ),
          layout_sidebar( sidebar = 
                            subject_site_sidebar(rand$SUBJECT[rand$ENRLYN == "Yes"], rand$SITENUMBER[rand$ENRLYN == "Yes"], FALSE),
            card(card_header("Swimmer Plot", class = "bg-ligh text-center"),
                 card_body(plotlyOutput("swimmer"))
            )
          )),


## Tumor Response ----------------------------------------------------------
nav_panel("Tumor Response",
          layout_sidebar(sidebar = subject_site_sidebar(rs$SUBJECT, rs$SITENUMBER, FALSE),
          card(card_header("Tumor Response Plot", class = "bg-ligh text-center"),
               card_body(plotlyOutput("Tumor")), style = "height: 800px;",),
          card(card_header("Tumor Response", class = "bg-ligh text-center"),
               card_body(plotlyOutput("tumorpie")))
          )),
## Medical History ---------------------------------------------------------
    nav_panel("Medical History",
              layout_sidebar(sidebar = subject_site_sidebar(mh$SUBJECT, mh$SITENUMBER, FALSE),
                card(card_header("Medical History Content"), 
                     card_body(plotlyOutput("MH"),                              
                        div(class = "d-flex justify-content-center", sliderInput(
                       "countRangemh", "Patient Count Range:",
                       min = min(table(mh$MHTERM_PT)),
                       max = max(table(mh$MHTERM_PT)),
                       value = c(min(table(mh$MHTERM_PT)), 
                                 max(table(mh$MHTERM_PT))),
                       step = 1
                     )))),
                card(card_header("SOC"), card_body(plotlyOutput("SOCMH"),
                                                   div(class = "d-flex justify-content-center", sliderInput(
                                                     "countRangesoc", "Patient Count Range:",
                                                     min = min(table(mh$MHTERM_SOC)),
                                                     max = max(table(mh$MHTERM_SOC)),
                                                     value = c(min(table(mh$MHTERM_SOC)), 
                                                               max(table(mh$MHTERM_SOC))),
                                                     step = 1
                                                   ))))
              
    )),

## Concomitant Med ---------------------------------------------------------
    nav_panel("Concomitent Medication",
              layout_sidebar(sidebar = subject_site_sidebar(cm$SUBJECT, cm$SITENUMBER, FALSE),
              card(card_header("Concomitent Medication"), 
                   card_body(plotlyOutput("CM"),
                             div(class = "d-flex justify-content-center", sliderInput(
                               "countRangecm", "Patient Count Range:",
                               min = min(table(cm$CMTRT)),
                               max = max(table(cm$CMTRT)),
                               value = c(min(table(cm$CMTRT)), 
                                         max(table(cm$CMTRT))),
                               step = 1
                             )))))
  )))


# Server ------------------------------------------------------------------
server <- function(input, output) {
  thematic::thematic_shiny()
  site_lookup <- data.frame(
    SITENUMBER = c("323", "122", "124", "293", "300", "304", "329", "396", "397", "398", "399", "403", "516", "518"),
    COUNTRY = c("France", "Italy", "Italy", "Italy", "United States of America", "United States of America", "Poland", "South Korea", 
                "South Korea", "South Korea", "South Korea", "South Korea", "Italy", "United States of America")
  )
  filter_data <- function(df) {
    df %>%
      filter(
        if(length(input$site) > 0) SITENUMBER %in% input$site else TRUE,
        if(length(input$subject) > 0) SUBJECT %in% input$subject else TRUE
      )
  }

  make_filtered <- function(df, extra_filter = NULL) {
    reactive({
      data <- filter_data(df)
      if (!is.null(extra_filter)) {
        data <- data %>% extra_filter()
      }
      data
    })
  }
  
  filtered_patpc <- make_filtered(patpc)
  filtered_rs    <- make_filtered(rs)
  filtered_lab   <- make_filtered(lab)
  filtered_ran   <- make_filtered(rand)
  filtered_mh    <- make_filtered(mh)
  filtered_cm    <- make_filtered(cm)
  filtered_ch    <- make_filtered(ch)
  filtered_hm    <- make_filtered(hm)
  filtered_ds2   <- make_filtered(ds2)
  filtered_ds02  <- make_filtered(ds02)
  filtered_ds03  <- make_filtered(ds03)
  filtered_ds04  <- make_filtered(ds04)
  
  filtered_dem <- make_filtered(
    dm,
    extra_filter = function(df) {
      df %>% filter(SUBJECT %in% rand$SUBJECT[rand$ENRLYN == "Yes"])
    }
  )
  filtered_dc <- make_filtered(
    dc,
    extra_filter = function(df) {
      df %>% filter(SUBJECT %in% rand$SUBJECT[rand$ENRLYN == "Yes"])
    }
  )
  
  make_pie <- function(data, label_col, value_col) {
    plot_ly(
      data = data,
      labels = data[[label_col]],
      values = data[[value_col]],
      type = 'pie',
      hole = 0.4,
      textinfo = 'percent',
      text = paste0(data[[label_col]], ": ", data[[value_col]], " subjects"),
      hoverinfo = 'text',
      insidetextfont = list(color = '#FFFFFF', family = "Source Sans Pro"),
      marker = list(
        colors = c("#2780E3", "#FF7518", "#3FB618", "#FF0039", "#9954BB", "#373A3C")  # custom colors for slices
      ),
      domain = list(x = c(0, 0.85))
    ) %>%
      layout(
        font = list(family = "Source Sans Pro"),
        showlegend = TRUE,
        legend = list(
          orientation = "h",   # horizontal legend
          xanchor = "center",
          x = 0.5,
          y = -0.1             # push it below the plot
        ),
        margin = list(t = 20, b = 80)
      )
  }

  plot_bar_percent <- function(df, x, y, xax, yax, color) {
    plot_ly(
      data = df,
      x = as.formula(paste0("~", x)),
      y = as.formula(paste0("~", y)),
      type = 'bar',
      marker = list(color = color),
      text = ~paste0(
        xax, ": ", df[[x]], "<br>",
        "Percent: ", round(df[[y]], 1), "%"
      ),
      textposition = "none",  
      hoverinfo = "text"
    ) %>%
      layout(
        font = list(family = "Source Sans Pro"),
        title = NULL,
        xaxis = list(title = xax),
        yaxis = list(title = yax),
        bargap = 0.2
      )
  }
  

# Tables ------------------------------------------------------------------
  clicked <- reactive({
    event_data("plotly_click", source = "A")
  })
  clicked_row <- reactive({
    click <- clicked()
    if (is.null(click)) return(NULL)
    
    df <- filtered_ran() %>%
      filter(!is.na(RANDDAT)) %>%
      mutate(RANDDAT = as.Date(RANDDAT)) %>%
      group_by(RANDDAT) %>%
      summarise(daily_enrolled = n(), .groups = "drop") %>%
      arrange(RANDDAT) %>%
      mutate(cumulative_enrollment = cumsum(daily_enrolled),
             hover_text = paste0("Date: ", RANDDAT, "<br>Count: ", cumulative_enrollment))

    # Match clicked x (date) to RANDDAT
    df_clicked <- df %>% filter(RANDDAT == as.Date(click$x))

    enr <- filtered_ran() %>%
      filter(!is.na(RANDDAT)) %>%
      mutate(RANDDAT = as.Date(RANDDAT)) %>%
      filter(RANDDAT <= max(df_clicked$RANDDAT))
    return(enr)
  })
  output$clicked <- renderTable({
    clicked_row()
  })
  
  click_lab <- reactive({
    event_data("plotly_click", source = "labshared")
  })

  output$clicklab <- renderTable({
    data <- click_lab()
    if (is.null(data)) return(NULL)
    d <- filtered_lab() %>%
      filter(SUBJECT == data$customdata, ANALYTENAME == input$Lab)
    d
  })

 # Trials Overview ---------------------------------------------------------
output$Mappie <- renderPlotly({
    df_summary <- filtered_ran() %>%
      count(RANDRG) %>%
      mutate(percent = n / sum(n) * 100)
    make_pie(df_summary, "RANDRG", "n")
   })
  output$Map <- renderLeaflet({
    
    patient_data <- filtered_ran() %>%
      left_join(site_lookup, by = "SITENUMBER") %>%
      count(COUNTRY) %>%
      select(COUNTRY, n)
      
    world <- ne_countries(scale = "medium", returnclass = "sf")
    world_patients <- world %>%
      mutate(country_name = name) %>%
      left_join(patient_data, by =c("country_name" = "COUNTRY")) %>%
      filter(!is.na(n)) %>%
      st_centroid(of_largest_polygon = TRUE)
    
    leaflet(world_patients) %>%
      addProviderTiles("CartoDB.Positron") %>%
      addCircleMarkers(
        data = world_patients,
        lng = ~st_coordinates(geometry)[,1],
        lat = ~st_coordinates(geometry)[,2],
        color = "#FF0039",
        radius = ~sqrt(n) * 3,
        fillOpacity = 0.6,
        stroke = FALSE,
        label = ~paste0(country_name, ": ", n, " patients")
      )
  })
  output$enrollmentPlot <- renderPlotly({ #fix this to show point if the same date
    df <- filtered_ran() %>%
      filter(!is.na(RANDDAT)) %>%
      mutate(RANDDAT = as.Date(RANDDAT)) %>%
      group_by(RANDDAT) %>%
      summarise(daily_enrolled = n(), .groups = "drop") %>%
      arrange(RANDDAT) %>%
      mutate(cumulative_enrollment = cumsum(daily_enrolled),
             hover_text = paste0("Date: ", RANDDAT, "<br>Count: ", cumulative_enrollment))
    
    p <- ggplot(df, aes(x = RANDDAT, y = cumulative_enrollment)) +
      geom_line(color = "#FF7518", linewidth = 1) +
      geom_ribbon(aes(ymin = 0, ymax = cumulative_enrollment), 
                  fill = "#FF7518", alpha = 0.3) + 
      geom_point(aes(text = hover_text), color = NA) +
      labs(
        x = "Enrollment Date",
        y = "Cumulative Subjects"
      ) +
      theme(text = element_text(family = "Source Sans Pro"))
    
    p_plotly <- ggplotly(p, tooltip = "text", source = "A")
    event_register(p_plotly, "plotly_click")
  })

# Demographics ------------------------------------------------------------
  output$childBPlot <- renderPlotly ({
    plot_ly(
      data = filtered_dem(),
      x = ~AGEDER,
      type = "histogram",
      autobinx = FALSE,
      xbins = list(size = 5),  # binwidth = 5
      marker = list(color = "#9954BB", opacity = 0.85)
    ) %>%
      layout(
        xaxis = list(title = "Age"),
        yaxis = list(title = "Count"),
        font = list(family = "Source Sans Pro"),
        title = list(text = ""),
        bargap = 0.1
      )
  })
  
  output$Ethnicity <- renderPlotly({
    df_summary <- filtered_dem() %>%
      mutate(ETHNIC = ifelse(is.na(ETHNIC) | !grepl("\\w", ETHNIC), 
                             "Not Reported", ETHNIC)) %>%
      
      count(ETHNIC) %>%
      mutate(percent = n / sum(n) * 100)
    make_pie(df_summary, "ETHNIC", "n")
  })
  output$Race <- renderPlotly({
    race_cols <- c(
      "AboriginalAustalian", "AmericanIndian", "Asian", "Black", "NativeHawaiian", "White",
      "Other", "Filipino", "Vietnamese", "Thai", "Indian", "Japanese", 
      "Korean", "Chinese", "OtherAsian", "NotDisclosed"
    )
    
    df_summary <- filtered_dem() %>%
      rename(
        AboriginalAustalian = RACE,    
        AmericanIndian = RACEA,
        Asian = RACEB,
        Black = RACEC,
        NativeHawaiian = RACED,
        White = RACEE,
        NotDisclosed = RACEF,
        Other = RACEOTH,
        Chinese = RACCHI,
        Japanese = RACJAP,
        Korean = RACKOR,
        Indian = RACIND,
        Filipino = RACPHILP,
        Thai = RACTHAI,
        Vietnamese = RACVIET,
        OtherAsian = RACAOT
      ) %>%
      filter(SUBJECT %in% rand$SUBJECT[rand$ENRLYN == "Yes"]) %>%
      rowwise() %>%
      mutate(
        Race = {
          values <- c_across(all_of(race_cols))
          values <- setNames(values, race_cols)
          
          if (all(is.na(values))) {
            "N/A"
          } else if (sum(values == 1, na.rm = TRUE) == 0) {
            "None marked"
          } else if (sum(values == 1, na.rm = TRUE) == 1) {
            matched <- names(values)[which(values == 1)]
            matched
          } else {
            "Multiple"
          }
        }
      ) %>%
      ungroup()
    
    race_counts <- df_summary %>%
      count(Race)
    
    make_pie(race_counts, "Race", "n")
  })
  
  output$country <- renderPlotly({
    patient_data <- filtered_ran() %>%
      left_join(site_lookup, by = "SITENUMBER") %>%
      count(COUNTRY) %>%
      mutate(percent = n / sum(n) * 100)
    
    make_pie(patient_data, "COUNTRY", "n")
  })

# Disposition -------------------------------------------------------------
output$disc <- renderPlotly({
  
  df_summary <- filtered_ds2() %>%
    count(DSDECOD2) %>%
    mutate(percent = n / sum(n) * 100) %>%
    mutate(DSDECOD2 = reorder(DSDECOD2, -percent))

  plot_bar_percent(df_summary, "DSDECOD2", "percent", "Discontinuation Reason", "Percent (Reason/Total Discontinued)",
                   color_list[1:length(unique(df_summary$DSDECOD2))])
})  
  output$reladisc <- renderPlotly({
    
    patient_data <- filtered_ds02() %>%
      left_join(site_lookup, by = "SITENUMBER") %>%
      count(DSTRM) %>%
      mutate(percent = n / sum(n) * 100)
    
    make_pie(patient_data, "DSTRM", "n")
  })
  output$bevadisc <- renderPlotly({
    
    patient_data <- filtered_ds04() %>%
      left_join(site_lookup, by = "SITENUMBER") %>%
      count(DS3TRM) %>%
      mutate(percent = n / sum(n) * 100)
    
    make_pie(patient_data, "DS3TRM", "n")
  })
  output$nabdisc <- renderPlotly({
    patient_data <- filtered_ds03() %>%
      left_join(site_lookup, by = "SITENUMBER") %>%
      count(DS2TRM) %>%
      mutate(percent = n / sum(n) * 100)
    
    make_pie(patient_data, "DS2TRM", "n")
  })
  
# Disease History ---------------------------------------------------------
output$pdiag <- renderPlotly({
  df_summary <- filtered_dc() %>%
    count(DISPTPD) %>%
    mutate(percent = n / sum(n) * 100)
  make_pie(df_summary, "DISPTPD", "n")
})
  
output$stage <- renderPlotly({
  df_summary <- filtered_dc() %>%
    distinct(SUBJECT, DISI) %>%
    count(DISI) %>%
    mutate(percent = n / sum(n) * 100,
           DISI = factor(DISI, levels = c("Stage IIC", "Stage IIIA", "Stage IIIB", "Stage IIIC", "Stage IV")))
  
  plot_bar_percent(df_summary, "DISI", "percent", "Disease Stage", "Percent (Stage/Total Enrolled)",
                   color_list[1:length(unique(df_summary$DISI))])
})
output$histgrade <- renderPlotly({
  df_summary <- filtered_dc() %>%
    count(DIHSGR) %>%
    mutate(percent = n / sum(n) * 100) %>%
    mutate(DIHSGR = reorder(DIHSGR, -percent))
  

  plot_bar_percent(df_summary, "DIHSGR", "percent", "Histology Grade", "Percent (Grade/Total Enrolled)", 
                   color_list[1:length(unique(df_summary$DIHSGR))])
})

output$hist <- renderPlotly({
  df_summary <- filtered_dc() %>%
    count(DIHSPD) %>%
    mutate(percent = n /sum(n) * 100)
  make_pie(df_summary, "DIHSPD", "n")
})

output$disloc <- renderPlotly({
  df_summary <- filtered_dc() %>%
    mutate(DISLOC_STD = ifelse(DISLOC_STD == "" | is.na(DISLOC_STD), "UNKNOWN", DISLOC_STD)) %>%
  count(DISLOC_STD) %>%
    mutate(
      percent = n /sum(n) * 100)
  make_pie(df_summary, "DISLOC_STD", "n")
})

output$antican <- renderPlotly ({
  antican_map <- data.frame(
    PCIRC = c("BEVACIZUMAB", "BEVACIZUMAB-AWWB", "BEVACIZUMAB (MAINTENANCE)", 
              "CAELIX", "CAELYX", "CARBOPLATIN", "CARBOPLATIN-PACLITAXEL", 
              "CARBOPLATIN+PACLITAXEL", "CARBOPLATION", "DOSTARLIMAB", 
              "DOXORUBICIN HCL (LIPOSOMAL)", "DOXORUBICIN HCL(LIPOSOMAL)",
              "DOXORUBICIN LIPOSOMAL", "GEMCITABINE", "LUVELTAMAB TAZEVIBULIN", 
              "MIRVETUXIMAB", "MK7684A", "MK7684A (MAINTENANCE)", "NIRAPARIB",
              "NIRAPARIB (MAINTENANCE)", "OLAPARIB", "OREGOVOMAB/PLACEBO", 
              "PACLITAKSEL", "PACLITAXEL", "PEGYLATED LIPOSOMAL DOXORUBICIN",
              "PEGYLATED LIPOSOMAL DOXORUBICINE", "PLD", "TAXOLO"),
  Category = c("Vegfi", "Vegfi", "Vegfi", "Anthracyclines And Related Substances", 
               "Anthracyclines And Related Substances", "Platinum Compounds", 
               "Platinum Compounds + Taxane", "Platinum Compounds + Taxane", 
               "Platinum Compounds", "Pd-1/Pd-L1 Inhibitors", 
               "Anthracyclines And Related Substances", 
               "Anthracyclines And Related Substances", 
               "Anthracyclines And Related Substances", "Pyrimidine Analogues", 
               "Adc", "Adc", "Monoclonal Antibody", "Monoclonal Antibody", 
               "Parpi", "Parpi", "Parpi", "Monoclonal Antibody", "Taxane", 
               "Taxane", "Anthracyclines And Related Substances", 
               "Anthracyclines And Related Substances", 
               "Anthracyclines And Related Substances", "Taxane")
  )
  subject_num <- filtered_patpc() %>%
    distinct(SUBJECT) %>%
    nrow()

  df <- filtered_patpc() %>%
    distinct(SUBJECT, PCIRC)  %>%
  left_join(antican_map, by = "PCIRC") %>%
  distinct(SUBJECT, Category) %>%
  count(Category) %>%
  mutate(percent = n / subject_num * 100) %>%
  mutate(Category = reorder(Category, -percent))
  plot_bar_percent(df, "Category", "percent", "Therapy", "Percent (Therapy/Total Enrolled)", 
                   color_list[3])
})
  
# AE graphs ---------------------------------------------------------------
## Additional filters ------------------------------------------------------
  ex_all <- bind_rows(ex, ex2, ex3) %>%
    filter(EXDOSE > 0) %>%
    mutate(EXDAT = as.Date(EXDAT))
  
  teae_range <- ex_all %>%
    group_by(SUBJECT) %>%
    summarise(
      teae_start = min(EXDAT),
      last_dose = max(EXDAT),
      .groups = "drop"
    ) %>%
    mutate(teae_end_dose = last_dose + 30)
  
  stn_trimmed <- stn %>%
    filter(!is.na(STNAGNT)) %>%
    mutate(STNFDAT = as.Date(STNFDAT)) %>%
    group_by(SUBJECT) %>%
    summarise(teae_end_stn = min(STNFDAT), .groups = "drop")
  
  range <- teae_range %>%
    left_join(stn_trimmed, by = "SUBJECT") %>%
    mutate(teae_end = pmin(teae_end_dose, teae_end_stn, na.rm = TRUE)) %>%
    select(SUBJECT, teae_start, teae_end)
  
  filter_datae <- function(df) {
    df %>%
      left_join(range, by = "SUBJECT") %>%  # Add teae_start and teae_end columns
      filter(
        if (length(input$site) > 0) SITENUMBER %in% input$site else TRUE,
        if (length(input$subject) > 0) SUBJECT %in% input$subject else TRUE,
        if (input$filter_serious) AESER == "Yes" else TRUE,
        if (length(input$rel)> 0) AEREL == "Related" |
          AERELE == "Related" |
          AERELB == "Related" else TRUE,
        if (length(input$grade) > 0) AETOXGR %in% input$grade else TRUE,
        if (input$filter_treatment) AESTDAT >= teae_start & AESTDAT <= teae_end else TRUE
      )
  }
  
  filtered_ae <- reactive({
    ae <- ae %>% 
      mutate(
        AESTDAT = as.Date(AESTDAT)
      )
    filter_datae(ae)
  })
  
  output$AE <- renderPlotly({
    hlgt_totals <- filtered_ae() %>%
      filter(!is.na(AETERM_PT) & grepl("\\w", AETERM_PT) & !is.na(AETOXGR)) %>%
      count(AETERM_PT, AETOXGR) %>%
      group_by(AETERM_PT) %>%
      mutate(total = sum(n)) %>%
      ungroup() %>%
      filter(total >= input$countRange[1], total <= input$countRange[2])
    hlgt_levels <- hlgt_totals %>%
      group_by(AETERM_PT) %>%
      summarise(total = sum(n)) %>%
      arrange(total) %>%
      pull(AETERM_PT)
    # Ensure proper factor level ordering
    hlgt_totals$AETERM_PT <- factor(hlgt_totals$AETERM_PT, levels = hlgt_levels)
    # Get unique grades in consistent order
    grades <- sort(unique(hlgt_totals$AETOXGR))
    
    p <- plot_ly()
    
    for (g in grades) {
      grade_data <- hlgt_totals %>% filter(AETOXGR == g)
      
      p <- p %>%
        add_trace(
          data = grade_data,
          x = ~n,
          y = ~AETERM_PT,
          type = 'bar',
          orientation = 'h',
          name = paste(g),
          hovertemplate = paste(
            "Event: %{y}<br>",
            "Grade: ", g, "<br>",
            "Patients: %{x}<extra></extra>"
          ),
          marker = list(line = list(width = 0))
        )
    }
    
    p <- p %>%
      layout(
        barmode = 'stack',
        font = list(family = "Source Sans Pro"),
        title = NULL,
        xaxis = list(title = "Patients"),
        yaxis = list(title = "", automargin = TRUE),
        margin = list(l = 150)
      )
    p
  })
  
  output$SOC <- renderPlotly({
    d <- filtered_ae() %>%
      filter(!is.na(AETERM_SOC) & grepl("\\w", AETERM_SOC)) %>%
      count(AETERM_SOC) %>%
      mutate(percent = n / sum(n) * 100)
    
    make_pie(d, "AETERM_SOC", "n")
  })
output$Grd <- renderPlotly({
  d <- filtered_ae() %>%
    filter(!is.na(AETOXGR) & grepl("\\w", AETOXGR)) %>%
    count(AETOXGR) %>%
    mutate(percent = n / sum(n) * 100)
  make_pie(d, "AETOXGR", "n")
})  

output$SOCBDWN <- renderPlotly({
  total_patients <- filtered_ae() %>%
    filter(!is.na(AETERM_SOC) & grepl("\\w", AETERM_SOC)) %>%
    distinct(SUBJECT) %>%
    nrow()
  soc_summary <- filtered_ae() %>%
    filter(!is.na(AETERM_SOC) & grepl("\\w", AETERM_SOC)) %>%
    distinct(SUBJECT, AETERM_SOC) %>%
    count(AETERM_SOC, name = "patient_count") %>%
    mutate(percentage = 100 * patient_count / number_enrolled) %>%
    mutate(AETERM_SOC = reorder(AETERM_SOC, -percentage))
  plot_bar_percent(soc_summary, "AETERM_SOC", "percentage", "SOC", "Percent (SOC Count/number enrolled)", color_list[2])
})

# Patient Timeline --------------------------------------------------------
output$AECM <-renderPlotly({
  ae_events <- ae %>%
    filter(SUBJECT == input$subject2) %>%
    left_join(rand %>% select(SUBJECT, RANDDAT), by = "SUBJECT") %>%
    mutate(
      AESTDAT = as.Date(AESTDAT),
      RANDDAT = as.Date(RANDDAT),
      AEENDAT = as.Date(AEENDAT),
      AEENDAT = coalesce(AEENDAT, Sys.Date()),
      AEENDAT = if_else(AEENDAT <= AESTDAT, AESTDAT + 1, AEENDAT),
      EVENT = AETERM_PT,
      START = as.numeric(AESTDAT - RANDDAT + 1),
      END = as.numeric(AEENDAT - RANDDAT + 1),
      TYPE = "AE"
    ) %>%
    select(SUBJECT, EVENT, START, END, TYPE)
  
  cm_events <- cm %>%
    filter(SUBJECT == input$subject2) %>%
    left_join(rand %>% select(SUBJECT, RANDDAT), by = "SUBJECT") %>%
    mutate(
      RANDDAT = as.Date(RANDDAT),
      CMENDAT = as.Date(CMENDAT),
      CMSTDAT = as.Date(CMSTDAT),
      CMSTDAT = coalesce(CMSTDAT, RANDDAT),
      CMENDAT = coalesce(CMENDAT, Sys.Date()),
      CMENDAT = if_else(CMENDAT <= CMSTDAT, CMSTDAT + 1, CMENDAT),
      EVENT = tolower(CMTRT),
      START = as.numeric(CMSTDAT - RANDDAT + 1),
      END = as.numeric(CMENDAT - RANDDAT + 1),
      TYPE = "CM"
    ) %>%
    select(SUBJECT, EVENT, START, END, TYPE)
  
  d <- bind_rows(ae_events, cm_events)
  d$EVENT <- factor(d$EVENT, levels = unique(d$EVENT[order(d$TYPE == "AE")]))
  d <- d %>%
    filter(END >= 1) %>%
    mutate(
      START = pmax(START, 1))
  
  p <- ggplot(d) +
    geom_segment(aes(
      x = START, xend = END,
      y = EVENT, yend = EVENT, color = TYPE,
      text = paste(
        "Start Day: ", START,
        "<br>End day: ", END,
        "<br>Event: ", EVENT
      )), linewidth = 40 / length(d$TYPE)) +
    scale_x_continuous(
      name = "Study Day",
      breaks = desired_breaks
    ) +
    scale_color_manual(values = c(
      "AE" = "#FF0039",
      "CM" = "#9954BB"
    )) +
    labs(title = "Event Timeline", y = NULL) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          text = element_text(family = "Source Sans Pro"))
  
  ggplotly(p, tooltip = "text")
})


output$swimmer <- renderPlotly({
  ran_patients <- filtered_ran() %>%
    filter(SUBJECT %in% rand$SUBJECT[rand$ENRLYN == "Yes"]) %>%
    select(SUBJECT, SITENUMBER, RANDDAT) %>%
    mutate(RANDDAT = as.Date(RANDDAT))
  
  ae_long <- ae %>%
    select(SUBJECT, AESTDAT, AEENDAT) %>%
    left_join(ran_patients, by = "SUBJECT") %>%
    mutate(
      AESTDAT = as.Date(AESTDAT),
      event = "AE start",
      day = as.numeric(AESTDAT - RANDDAT),
    ) %>%
    select(SUBJECT, event, day)
  
  ex1_long <- ex %>%
    left_join(ran_patients, by = "SUBJECT") %>%
    mutate(
      EXDAT = as.Date(EXDAT),
      event = "Nap-Pac",
      day = as.numeric(EXDAT - RANDDAT)
    ) %>%
    select(SUBJECT, event, day)
  ex1_long2 <- ex %>%
    left_join(ran_patients, by = "SUBJECT") %>%
    filter(EXDOSADJ == "Yes") %>%
    mutate(
      EXDAT = as.Date(EXDAT),
      event = "Nap-Pac reduced",
      day = as.numeric(EXDAT - RANDDAT)
    ) %>%
    select(SUBJECT, event, day)
  
  ex2_long <- ex2 %>%
    left_join(ran_patients, by = "SUBJECT") %>%
    mutate(
      EXDAT2 = as.Date(EXDAT2),
      event = "Rela",
      day = as.numeric(EXDAT2 - RANDDAT)
    ) %>%
    select(SUBJECT, event, day)
  
  ex3_long <- ex3 %>%
    left_join(ran_patients, by = "SUBJECT") %>%
    mutate(
      EX3DAT = as.Date(EX3DAT),
      event = "Beva",
      day = as.numeric(EX3DAT - RANDDAT)
    ) %>%
    select(SUBJECT, event, day)
  
  death_long <- death %>%
    left_join(ran_patients, by = "SUBJECT") %>%
    mutate(
      DTHDAT = as.Date(DTHDAT),
      event = "Death",
      day = as.numeric(DTHDAT - RANDDAT)
    )
  event_long <- bind_rows(ex1_long, ex1_long2, ex2_long, ex3_long, death_long, ae_long)
  
  ggplot() +
    geom_point(data = event_long,
               aes(x = day, y = SUBJECT, color = event, shape = event),
               size = 2) +
    scale_shape_manual(values = c(
      "Nap-Pac" = 2,
      "Rela" = 6,
      "Beva" = 3,
      "Death" = 4
    )) +
    scale_color_manual(values = c(
      "Nap-Pac" = "#2780E3",
      "Rela" = "#3FB618",
      "Beva" = "#9954BB",
      "Death" = "#FF0039",
      "AE start" = "#FF7518"
    )) +
    scale_x_continuous(name = "Days Since Enrollment", breaks = desired_breaks) +
    labs(y = "Patient ID",
         color = "event") +
    theme(text = element_text(family = "Source Sans Pro"))
})

# Tumor -------------------------------------------------------------------
output$Tumor <- renderPlotly({
  
  study_length <-  filtered_ran() %>%
    filter(SUBJECT %in% rand$SUBJECT[rand$ENRLYN == "Yes"]) %>%
    select(SUBJECT, SITENUMBER, RANDDAT) %>%
    mutate(
      RANDDAT = as.Date(RANDDAT),
      End = as.numeric(Sys.Date() - RANDDAT + 1))
  
  rs_points <- filtered_rs() %>%
    left_join(study_length, by = "SUBJECT") %>%
    mutate(
      RSDAT = as.Date(RSDAT),
      day = as.numeric(RSDAT - RANDDAT + 1)
    ) %>%
    select(SUBJECT, RSTL, day)
  
  p <- ggplot() +
    # Adverse events as red bars
    geom_segment(data = study_length, aes(x = 1, xend = End,
    y = SUBJECT, yend = SUBJECT), color = "#2780E3", size = 2, show.legend = FALSE) +
    geom_point(data = rs_points,
               aes(x = day, y = SUBJECT, color = RSTL, shape = RSTL),
               size = 2, show.legend = TRUE) +
    scale_x_continuous(name = "Days Since Enrollment", breaks = desired_breaks) +
    labs(y = "Patient ID") +
    theme(text = element_text(family = "Source Sans Pro"))
  
  ggplotly(p)
})

output$tumorpie <- renderPlotly({
  filtered_rs <- filtered_rs() %>%
    filter(!is.na(RSTL) & grepl("\\w", RSTL)) %>%
    count(RSTL)
  
  make_pie(filtered_rs, "RSTL", "n")
})
# Medical History Graphs ---------------------------------------------------------
  output$MH <- renderPlotly({
    d <- filtered_mh() %>%
      filter(!is.na(MHTERM_PT) & grepl("\\w", MHTERM_PT)) %>%
      count(MHTERM_PT) %>%
      filter(n >= input$countRangemh[1], n <= input$countRangemh[2])
    plot_ly(
      data = d,
      x = ~n,
      y = ~reorder(MHTERM_PT, n),
      type = 'bar',
      orientation = 'h',
      marker = list(color = '#3FB618')
    ) %>%
      layout(
        font = list(family = "Source Sans Pro"),
        title = "",
        xaxis = list(title = "Number of Patients with Medical History"),
        yaxis = list(title = ""),
        margin = list(l = 150)  # reduce if possible (try 120, 100, etc.)
      )
  })
  output$SOCMH <- renderPlotly({
    d <- filtered_mh() %>%
      filter(!is.na(MHTERM_SOC) & grepl("\\w", MHTERM_SOC)) %>%
      count(MHTERM_SOC) %>%
      filter(n >= input$countRangesoc[1], n <= input$countRangesoc[2])
    plot_ly(
      data = d,
      x = ~n,
      y = ~reorder(MHTERM_SOC, n),
      type = 'bar',
      orientation = 'h',
      marker = list(color = '#9954BB')
    ) %>%
      layout(
        font = list(family = "Source Sans Pro"),
        title = NULL,
        xaxis = list(title = "Number of Patients SOC's"),
        yaxis = list(title = ""),
        margin = list(l = 150)  # reduce if possible (try 120, 100, etc.)
      )
  })

# Concomitant graphs ------------------------------------------------------
  output$CM <- renderPlotly({
    d <- filtered_cm() %>%
      filter(!is.na(CMTRT) & grepl("\\w", CMTRT)) %>%
      count(CMTRT) %>%
      filter(n >= input$countRangecm[1], n <= input$countRangecm[2])
    plot_ly(
      data = d,
      x = ~n,
      y = ~reorder(CMTRT, n),
      type = 'bar',
      orientation = 'h',
      marker = list(color = '#FF7518')      
    ) %>%
      layout(
        font = list(family = "Source Sans Pro"),
        title = NULL,
        xaxis = list(title = "Number of Patients (Count)"),
        yaxis = list(title = ""),
        margin = list(l = 100)  # reduce if possible (try 120, 100, etc.)
      )
  })

# Labs ---------------------------------------------------------------
  output$absolute_header <- renderUI({
    lab <- input$Lab
    paste0(lab, " - Absolute")
  })
  output$percent_header <- renderUI({
    lab <- input$Lab
    paste0(lab, " - Percent Change")
  })
  output$change_header <- renderUI({
    lab <- input$Lab
    paste0(lab, " - Absolute Change")
  })
    
  
  output$CH <- renderPlotly({
    lab <- input$Lab

    d <- filtered_lab() %>%
      filter(ANALYTENAME == lab) %>%
      mutate(
        RECORDDATE = as.Date(RECORDDATE)
      ) %>%
      arrange(SUBJECT, RECORDDATE) %>%
      group_by(SUBJECT) %>%
      mutate(
        VISIT_NUMBER = as.numeric(RECORDDATE - first(RECORDDATE) + 1)
      ) %>%
      ungroup()
    
    lab_low <- min(d$LABLOW, na.rm = TRUE)
    lab_high <- max(d$LABHIGH, na.rm = TRUE)
    y_label <- d$LABUNITS[2]
    cd <- 
    plot_ly(data = d, source = "labshared") %>%
      add_trace(
        x = ~VISIT_NUMBER,
        y = ~NUMERICVALUE,
        color = ~SUBJECT,
        colors = rainbow_hcl(
          n = 20,
          c = 100,     # chroma (color intensity) — default ~50–80, max 100+
          l = 60       # luminance (brightness) — lower = darker, higher = lighter
        )
        ,
        type = 'scatter',
        mode = 'lines+markers',
        customdata = ~SUBJECT,
        text = ~paste(
          "Subject:", SUBJECT,
          "<br>Study Day:", VISIT_NUMBER,
          "<br>Absolute Count:", round(NUMERICVALUE, 2), y_label
        ),
        hoverinfo = 'text',
        marker = list(size = 6),
        line = list(width = 2)
      ) %>%
      layout(
        title = NULL,
        xaxis = list(
          title = "Study Day",
          range = c(0.2, max(d$VISIT_NUMBER + 1, na.rm = TRUE)),
          tickvals = desired_breaks
        ),
        yaxis = list(title = y_label),
        font = list(family = "Source Sans Pro"),
        
        # Normal range rectangle using layout$shapes
        shapes = list(list(
          type = "rect",
          xref = "x",
          yref = "y",
          x0 = 1,
          x1 = 70,
          y0 = lab_low,
          y1 = lab_high,
          fillcolor = "gray",
          opacity = 0.3,
          line = list(width = 0),
          layer = "below"
        )),
        
        # Add hover label manually
        annotations = list(list(
          x = 1,
          y = lab_high,
          text = paste("Normal range:", lab_low, "-", lab_high),
          showarrow = FALSE,
          xanchor = "left",
          yanchor = "bottom",
          font = list(size = 12)
        ))
      )
  })
  
  output$CREAT <- renderPlotly({
    lab <- input$Lab
    
    d <- filtered_lab() %>%
      filter(ANALYTENAME == lab) %>%
      mutate(
        RECORDDATE = as.Date(RECORDDATE)
      ) %>%
      arrange(SUBJECT, RECORDDATE) %>%
      group_by(SUBJECT) %>%
      mutate(
        VISIT_NUMBER = as.numeric(RECORDDATE - first(RECORDDATE) + 1),
        PCT_CHNGE = (NUMERICVALUE - lag(NUMERICVALUE)) / lag(NUMERICVALUE) * 100,
        PCT_CHNGE = replace_na(PCT_CHNGE, 0)
      ) %>%
      ungroup()
    y_label <- d$LABUNITS[2]
    final <- paste0("Percent Change ", y_label)
    plot_ly(data = d, source = "labshared") %>%
      add_trace(
        x = ~VISIT_NUMBER,
        y = ~PCT_CHNGE,
        color = ~SUBJECT,
        colors =  rainbow_hcl(
            n = 20,
            c = 100,     # chroma (color intensity) — default ~50–80, max 100+
            l = 60       # luminance (brightness) — lower = darker, higher = lighter
          )
        ,
        type = 'scatter',
        mode = 'lines+markers',
        customdata = ~SUBJECT,
        text = ~paste(
          "Subject:", SUBJECT,
          "<br>Study Day:", VISIT_NUMBER,
          "<br>Percent Change:", round(PCT_CHNGE, 2), y_label
        ),
        hoverinfo = 'text',
        marker = list(size = 6),
        line = list(width = 2)
      ) %>%
      layout(
        title = NULL,
        xaxis = list(
          title = "Study Day",
          range = c(0.2, max(d$VISIT_NUMBER + 1, na.rm = TRUE)),
          tickvals = desired_breaks
        ),
        yaxis = list(title = final),
        font = list(family = "Source Sans Pro")
      )
  })
  output$CHNGE <- renderPlotly({
    lab <- input$Lab
  
    d <- filtered_lab() %>%
      filter(ANALYTENAME == lab) %>%
      mutate(
        RECORDDATE = as.Date(RECORDDATE)
      ) %>%
      arrange(SUBJECT, RECORDDATE) %>%
      group_by(SUBJECT) %>%
      mutate(
        VISIT_NUMBER = as.numeric(RECORDDATE - first(RECORDDATE) + 1),
        ABS_CHNGE = (NUMERICVALUE - lag(NUMERICVALUE)),
        ABS_CHNGE = replace_na(ABS_CHNGE, 0)
      ) %>%
      ungroup()
    y_label <- d$LABUNITS[2]
    final <- paste0("Absolute Change ", y_label)
    plot_ly(data = d, source = "labshared") %>%
      add_trace(
        x = ~VISIT_NUMBER,
        y = ~ABS_CHNGE,
        color = ~SUBJECT,
        colors =  rainbow_hcl(
            n = 20,
            c = 100,     # chroma (color intensity) — default ~50–80, max 100+
            l = 60       # luminance (brightness) — lower = darker, higher = lighter
          )
        ,
        type = 'scatter',
        mode = 'lines+markers',
        customdata = ~SUBJECT,
        text = ~paste(
          "Subject:", SUBJECT,
          "<br>Study Day:", VISIT_NUMBER,
          "<br>Absolute Change:", round(ABS_CHNGE, 2), y_label
        ),
        hoverinfo = 'text',
        marker = list(size = 6),
        line = list(width = 2)
      ) %>%
      layout(
        title = NULL,
        xaxis = list(
          title = "Study Day",
          range = c(0.2, max(d$VISIT_NUMBER + 1, na.rm = TRUE)),
          tickvals = desired_breaks
        ),
        yaxis = list(title = final),
        font = list(family = "Source Sans Pro")
        
      )
  })
}

# ShinyApp ----------------------------------------------------------------
shinyApp(ui, server, options = list(launch.browser = TRUE))

