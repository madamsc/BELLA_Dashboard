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


# Data Loading ------------------------------------------------------------
ds1 <- read_sas("data/ds1.sas7bdat")
dem <- read_sas("data/dm.sas7bdat")
ran <- read_sas("data/rand.sas7bdat")
ae <- read_sas("data/ae.sas7bdat")
mh <- read_sas("data/mh.sas7bdat")
cm <- read_sas("data/cm.sas7bdat")
rs <- read_sas("data/rs.sas7bdat")
lab <- read_sas("data/lab.sas7bdat")
ch <- read_sas("data/ch.sas7bdat")
hm <- read_sas("data/hm.sas7bdat")
ex <- read_sas("data/ex.sas7bdat")
ex2 <- read_sas("data/ex2.sas7bdat")
ex3 <- read_sas("data/ex3.sas7bdat")
respf <- read_sas("data/respfu.sas7bdat")
subject <- read_sas("data/subject.sas7bdat")
death <- read_sas("data/death.sas7bdat")
dc <- read_sas("data/dc.sas7bdat")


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
  "))
                ),
  page_navbar(
  title = "Analysis Dashboard",

## Trials Overview ---------------------------------------------------------
    nav_panel("Trials Overview",
              layout_sidebar(
                sidebar = sidebar(
                selectizeInput("subject", "Filter by Subject ID:",
                               choices = unique(ran$SUBJECT[ran$ENRLYN == "Yes"]), #choices are unique subjects that enrolled
                               selected = NULL,       
                               multiple = TRUE,
                               options = list(placeholder = "All")),
                selectizeInput("site", "Filter by Site Number:",
                               choices = unique(ran$SITENUMBER[ran$ENRLYN == "Yes"]), #choices are unique site numbers of enrolled subjects
                               selected = NULL,
                               multiple = TRUE,
                               options = list(placeholder = "All"))
              ),
              layout_columns(
                  value_box(title = "Number Screened", length(ds1), 
                            showcase = icon("users", style = "font-size: 4vw;"), theme = "primary"),
                  value_box(title = "Number Enrolled", 
                            length(which(ran$ENRLYN == "Yes")), 
                            showcase = icon("clipboard-list", 
                                            style = "font-size: 4vw;"), 
                            theme = "success"),
                  value_box(title = "Number Treated", 
                            length(unique(c(ex$SUBJECTID, ex2$SUBJECTID, 
                                            ex3$SUBJECTID))), 
                            showcase = icon("medkit", style = "font-size: 4vw;"), 
                            theme = "info"),
                  col_widths = c(4,4,4)
                  
              ),
               card( card_header("Cumulative Enrollment",
                                  class = "bg-light text-center"),
                card_body(plotlyOutput("enrollmentPlot"))
              ),
              card(style = "height: 150px;", tableOutput("clicked")),
              card(
                card_header("Map", class = "bg-light text-center"),
                card_body(leafletOutput("Map"))
                
              ),
              card(card_header("Swimmer Plot", class = "bg-ligh text-center"),
                   card_body(plotlyOutput("swimmer"))
                   )
              )),

## Demographics ------------------------------------------------------------
nav_panel("Demographics",
  layout_sidebar(
    sidebar = sidebar(
      selectizeInput("subject", "Filter by Subject ID:",
                     choices = unique(ran$SUBJECT[ran$ENRLYN == "Yes"]), #choices are unique subjects that enrolled
                     selected = NULL,       
                     multiple = TRUE,
                     options = list(placeholder = "All")),
      selectizeInput("site", "Filter by Site Number:",
                     choices = unique(ran$SITENUMBER[ran$ENRLYN == "Yes"]), #choices are unique site numbers of enrolled subjects
                     selected = NULL,
                     multiple = TRUE,
                     options = list(placeholder = "All"))
    ),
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
                col_widths = c(6, 6)
              ),
              layout_columns(
                card(
                  card_header("Racial Composition of Subjects",
                              class = "bg-light text-center"),
                  card_body(plotlyOutput("Race")),
                ),
                card(
                  card_header("Ethnic Composition of Subjects",
                              class = "bg-light text-center"),
                  card_body(plotlyOutput("Ethnicity")),
                ),
                col_widths = c(6,6)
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
                               choices = list("White Blood Cell" = "WBC",
                                              "Hemoglobin" = "HGB",
                                              "Platelets" = "PLATELET",
                                              "Neutrophil" = "NEUTRP",
                                              "Monocytes" = "MONOABS",
                                              "Lymphocytes" = "LYMPHABS",
                                              "Eosinophils" ="EOSABS",
                                              "Basophils" = "BASOABS",
                                              "BUN" = "CHBUN",
                                              "Serum Creatine" = "CHCREAT",
                                              "Calcium" = "CHCALC",
                                              "Chloride" = "CHCHLO",
                                              "Magnesium" = "CHMG",
                                              "Phosphorus" = "CHPHOS",
                                              "Potassium" = "CHPOT",
                                              "Sodium" = "CHSODI",
                                              "Bicarbonate" = "CHBICA",
                                              "AST (SGOT)" = "CHAST",
                                              "ALT (SGPT)" = "CHALT",
                                              "ALP" = "CHALP",
                                              "Albumin" = "CHALBU",
                                              "Total Protein" = "CHTPRO",
                                              "Total Bilirubin" = "CHTBIL",
                                              "Bilirubin (Direct)" = "CHBILDR"))
              ),
              card(card_header(uiOutput("absolute_header"), class = "bg-light text-center"),
                   card_body(plotlyOutput("CH"))),
              card(card_header(uiOutput("percent_header"), class = "bg-light text-center"), 
                   card_body(plotlyOutput("CREAT"))),
              card(card_header(uiOutput("change_header"), class = "bg-light text-center"),
                   card_body(plotlyOutput("CHNGE")))
              )),

## Adverse Event -----------------------------------------------------------
    nav_panel("Adverse Event",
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
                               options = list(placeholder = "All"))
                
              ),
              card(
                card_header("Adverse Events by Name and Grade", class = "bg-light text-center"),
                card_body(
                  plotlyOutput("AE"),
                  div(class = "d-flex justify-content-center", sliderInput(
                    "countRange", "AE Count Range:",
                    min = min(table(ae$AETERM_PT)),
                    max = max(table(ae$AETERM_PT)),
                    value = c(min(table(ae$AETERM_PT)), 
                              max(table(ae$AETERM_PT))),
                    step = 1
                  ))
                )
              ),
              layout_columns(
                card(card_header("System Organ Class", class = "bg-light text-center"), 
                     card_body(plotlyOutput("SOC"), "Percent of total AE's in each SOC", class = "text-center")),
                card(card_header("Grade", class = "bg-light text-center"), 
                     card_body(plotlyOutput("Grd"))),
                col_widths = c(6,6)
              ),
              card(
                card_header("SOC breakdown"), card_body(plotlyOutput("SOCBDWN"))
              ))),

## Medical History ---------------------------------------------------------
    nav_panel("Medical History",
              layout_sidebar(sidebar = sidebar(
                selectizeInput("subject", "Filter by Subject ID:",
                               choices = unique(mh$SUBJECT),
                               selected = NULL,       
                               multiple = TRUE,
                               options = list(placeholder = "All")),
                selectizeInput("site", "Filter by Site Number:",
                               choices = unique(mh$SITENUMBER),
                               selected = NULL,
                               multiple = TRUE,
                               options = list(placeholder = "All"))
                
              ),
                card(card_header("Medical History Content"), 
                     card_body(plotlyOutput("MH"),                              
                        div(class = "d-flex justify-content-center", sliderInput(
                       "countRangemh", "Mh Count Range:",
                       min = min(table(mh$MHTERM_PT)),
                       max = max(table(mh$MHTERM_PT)),
                       value = c(min(table(mh$MHTERM_PT)), 
                                 max(table(mh$MHTERM_PT))),
                       step = 1
                     )))),
                card(card_header("SOC"), card_body(plotlyOutput("SOCMH"),
                                                   div(class = "d-flex justify-content-center", sliderInput(
                                                     "countRangesoc", "SOC Count Range:",
                                                     min = min(table(mh$MHTERM_SOC)),
                                                     max = max(table(mh$MHTERM_SOC)),
                                                     value = c(min(table(mh$MHTERM_SOC)), 
                                                               max(table(mh$MHTERM_SOC))),
                                                     step = 1
                                                   ))))
              
    )),

# Concomitant Med ---------------------------------------------------------
    nav_panel("Concomitent Medication",
              layout_sidebar(sidebar = sidebar(
                selectizeInput("subject", "Filter by Subject ID:",
                               choices = unique(cm$SUBJECT),
                               selected = NULL,       
                               multiple = TRUE,
                               options = list(placeholder = "All")),
                selectizeInput("site", "Filter by Site Number:",
                               choices = unique(cm$SITENUMBER),
                               selected = NULL,
                               multiple = TRUE,
                               options = list(placeholder = "All"))
                
              ),
              card(card_header("Concomitent Medication"), 
                   card_body(plotlyOutput("CM"),
                             div(class = "d-flex justify-content-center", sliderInput(
                               "countRangecm", "CM Count Range:",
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

  filter_data <- function(df) {
    df %>%
      filter(
        if(length(input$site) > 0) SITENUMBER %in% input$site else TRUE,
        if(length(input$subject) > 0) SUBJECT %in% input$subject else TRUE
      )
  }
  filtered_data <- function(df) {
    reactive({
      filter_data(df)
    })
  }
  
  filtered_ran <- reactive({
    filter_data(ran)
  })
  filtered_dem <- reactive({
    filter_data(dem)
  })
  filtered_ae <- reactive({
    filter_data(ae)
  })
  filtered_mh <- reactive({
    filter_data(mh)
  })
  filtered_cm <- reactive({
    filter_data(cm)
  })
  filtered_ch <- reactive({
    filter_data(ch)
  })
  filtered_hm <- reactive({
    filter_data(hm)
  })
  make_pie <- function(data, label_col, value_col) {
    plot_ly(
      data = data,
      labels = data[[label_col]],
      values = data[[value_col]],
      type = 'pie',
      textinfo = 'percent',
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
  bar_plot <- function(data, x_col, y_col) {
    x_vals <- data[[x_col]]
    y_vals <- data[[y_col]]
    y_reordered <- reorder(y_vals, x_vals)
    plot_ly(
      data = data,
      x = ~x_vals,
      y = ~y_reordered,
      type = 'bar',
      orientation = 'h'
    ) %>%
      layout(
        title = "Event Counts",
        xaxis = list(title = "Count"),
        yaxis = list(title = "Event"),
        margin = list(l = 100)  # reduce if possible (try 120, 100, etc.)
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
  
# Demographics ------------------------------------------------------------
  output$childBPlot <- renderPlotly ({
    df <- ggplot(filtered_dem(), aes(x = AGEDER)) +
      geom_histogram(binwidth = 5, alpha = 0.85, fill =  "#9954BB",
                     aes(text = after_stat(paste0("Age bin center: ", x, "<br>Count: ", count)))) +
      labs(x = "Age", y = "Count") +
      theme(
        plot.title = element_text(size = 16, face = "bold"),
        axis.title = element_text(size = 14),
        axis.text = element_text(size = 12),
        panel.grid.minor = element_blank(),
        text = element_text(family = "Source Sans Pro"),
      )
    ggplotly(df, tooltip = "text")
  })
  output$Mappie <- renderPlotly({
    df_summary <- filtered_ran() %>%
      count(RANDRG) %>%
      mutate(percent = n / sum(n) * 100)
    make_pie(df_summary, "RANDRG", "n")
   })
  output$Map <- renderLeaflet({
    site_lookup <- data.frame(
      SITENUMBER = c("323", "122", "124", "293", "300", "304", "329", "396", "397", "398", "399", "403", "516", "518"),
      COUNTRY = c("France", "Italy", "Italy", "Italy", "United States of America", "United States of America", "Poland", "South Korea", 
                  "South Korea", "South Korea", "South Korea", "South Korea", "Italy", "United States of America")
    )
    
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
      filter(SUBJECT %in% ran$SUBJECT[ran$ENRLYN == "Yes"]) %>%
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
      count(Race) %>%
      mutate(percent = n / sum(n) * 100)
    
    make_pie(race_counts, "Race", "n")
  })
  
  output$swimmer <- renderPlotly({
    # Step 1: Filter randomized patients
    ran_patients <- filtered_ran() %>%
    filter(SUBJECT %in% ran$SUBJECT[ran$ENRLYN == "Yes"]) %>%
    select(SUBJECT, SITENUMBER, RANDDAT) %>%
      mutate(RANDDAT = as.Date(RANDDAT))
    
  ae_long <- ae %>%
    select(SUBJECT, AESTDAT, AEENDAT) %>%
    left_join(ran_patients, by = "SUBJECT") %>%
    mutate(
      AESTDAT = as.Date(AESTDAT),
      #AEENDAT = as.Date(AEENDAT),
      #AEENDAT = coalesce(AEENDAT, Sys.Date()),
      event = "AE start",
      day = as.numeric(AESTDAT - RANDDAT),
      #ae_end_days = as.numeric(AEENDAT - RANDDAT)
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
  event_long <- bind_rows(ex1_long, ex2_long, ex3_long, death_long, ae_long)

  ggplot() +
    # Adverse events as red bars
    #geom_segment(data = ae_long,
                 #aes(x = ae_start_days, xend = ae_end_days,
                    # y = SUBJECT, yend = SUBJECT),
                # color = "#43248C", size = 3, alpha = 0.6) +
    
    # event administrations as colored dots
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
    scale_x_continuous(name = "Days Since Enrollment") +
    labs(y = "Patient ID",
         color = "event") +
    theme(text = element_text(family = "Source Sans Pro"))
  })
  
# AE graphs ---------------------------------------------------------------
  output$AE <- renderPlotly({
    # Compute total counts per AETERM_PT for reordering
    hlgt_totals <- filtered_ae() %>%
      filter(!is.na(AETERM_PT) & grepl("\\w", AETERM_PT) & !is.na(AETOXGR)) %>%
      count(AETERM_PT, AETOXGR) %>%
      group_by(AETERM_PT) %>%
      mutate(total = sum(n)) %>%
      ungroup() %>%
      filter(total >= input$countRange[1], total <= input$countRange[2])
    # Get sorted factor levels for y-axis
    hlgt_levels <- hlgt_totals %>%
      group_by(AETERM_PT) %>%
      summarise(total = sum(n)) %>%
      arrange(total) %>%
      pull(AETERM_PT)
    # Ensure proper factor level ordering
    hlgt_totals$AETERM_PT <- factor(hlgt_totals$AETERM_PT, levels = hlgt_levels)
    # Get unique grades in consistent order
    grades <- sort(unique(hlgt_totals$AETOXGR))
    
    # Initialize plot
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
            "Count: %{x}<extra></extra>"
          ),
          marker = list(line = list(width = 0))
        )
    }
    
    # Layout with stacked bars
    p <- p %>%
      layout(
        barmode = 'stack',
        font = list(family = "Source Sans Pro"),
        title = NULL,
        xaxis = list(title = "Count"),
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
output$AECM <- renderPlotly({
  ae_events <- ae %>%
    filter(SUBJECT == input$subject2) %>%
    left_join(ran %>% select(SUBJECT, RANDDAT), by = "SUBJECT") %>%
    mutate(
      AESTDAT = as.Date(AESTDAT),
      RANDDAT = as.Date(RANDDAT),
      AEENDAT = as.Date(AEENDAT),
      AEENDAT = coalesce(AEENDAT, Sys.Date()),
      AEENDAT = if_else(AEENDAT <= AESTDAT, AESTDAT + 1, AEENDAT),
      EVENT = AETERM_PT,
      START = AESTDAT,
      END = AEENDAT,
      TYPE = "AE"
    ) %>%
    select(SUBJECT, RANDDAT, EVENT, START, END, TYPE)
  
  cm_events <- cm %>%
    filter(SUBJECT == input$subject2) %>%
    left_join(ran %>% select(SUBJECT, RANDDAT), by = "SUBJECT") %>%
    mutate(
      RANDDAT = as.Date(RANDDAT),
      CMSTDAT = coalesce(CMSTDAT, RANDDAT),
      CMENDAT = coalesce(CMENDAT,Sys.Date()),
      CMENDAT = if_else(CMENDAT <= CMSTDAT, CMSTDAT_INT + 1, CMENDAT),
      EVENT = tolower(CMTRT),
      START = CMSTDAT,
      END = CMENDAT,
      TYPE = "CM"
    ) %>%
    select(SUBJECT, RANDDAT, EVENT, START, END, TYPE)
  
  d <- bind_rows(ae_events, cm_events) %>%
    mutate(
      RANDDAT = as.Date(RANDDAT),
      START = as.Date(START),
      END = as.Date(END)
    )
  d$EVENT <- factor(d$EVENT, levels = unique(d$EVENT[order(d$TYPE == "AE")]))
  p <- ggplot(d) +
    geom_segment(aes(
      x = START, xend = END,
      y = EVENT, yend = EVENT, color = TYPE), linewidth = 40/length(d$TYPE)) +
    scale_x_date(
      limits = c(min(c(d$RANDDAT, d$START), na.rm = TRUE), Sys.Date()),
      date_breaks = "1 week",
      date_labels = "%b %d"
    ) +
    scale_color_manual(values = c(
      "AE" = "#FF0039",
      "CM" = "#9954BB"
    )) +
    labs(title = "Event Timeline", x = "Date", y = NULL) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          text = element_text(family = "Source Sans Pro"))
  ggplotly(p)
  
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
    mutate(percentage = 100 * patient_count / total_patients)
  plot_ly(
    data = soc_summary,
    x = ~AETERM_SOC,
    y = ~percentage,
    type = 'bar',
    marker = list(color = '#FF7518')
  ) %>%
    layout(
      title = "Percentage of Patients with ≥1 Adverse Event per SOC",
      xaxis = list(title = ""),
      yaxis = list(title = "Percent of Patients")
    )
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
      marker = list(color = '#1E40BE')
    ) %>%
      layout(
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
      marker = list(color = '#51A5DB')
    ) %>%
      layout(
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
      marker = list(color = '#51A5DB')      
    ) %>%
      layout(
        title = NULL,
        xaxis = list(title = "Number of Patients (Count)"),
        yaxis = list(title = ""),
        margin = list(l = 100)  # reduce if possible (try 120, 100, etc.)
      )
  })

# Labs ---------------------------------------------------------------
  lab_lookup <- c(
    WBC = "White Blood Cell",
    HGB = "Hemoglobin",
    PLATELET = "Platelets",
    NEUTRP = "Neutrophil",
    MONOABS = "Monocytes",
    LYMPHABS = "Lymphocytes",
    EOSABS = "Eosinophils",
    BASOABS = "Basophils",
    CHBUN = "BUN",
    CHCREAT = "Serum Creatine",
    CHCALC = "Calcium",
    CHCHLO = "Chloride",
    CHMG = "Magnesium",
    CHPHOS = "Phosphorus",
    CHPOT = "Potassium",
    CHSODI = "Sodium",
    CHBICA = "Bicarbonate",
    CHAST = "AST (SGOT)",
    CHALT = "ALT (SGPT)",
    CHALP = "ALP",
    CHALBU = "Albumin",
    CHTPRO = "Total Protein",
    CHTBIL = "Total Bilirubin",
    CHBILDR = "Bilirubin (Direct)"
  )
  
  
  output$absolute_header <- renderUI({
    lab <- input$Lab
    if (!is.null(lab) && lab %in% names(lab_lookup)) {
      paste0(lab_lookup[lab], " - Absolute")
    } else {
      paste0("Absolute Count")
    }
  })
  
  output$percent_header <- renderUI({
    lab <- input$Lab
    if (!is.null(lab) && lab %in% names(lab_lookup)) {
      paste0(lab_lookup[lab], " - Percent Change")
    } else {
      paste0("Percent Change")
    }
  })
  output$change_header <- renderUI({
    lab <- input$Lab
    if (!is.null(lab) && lab %in% names(lab_lookup)) {
      paste0(lab_lookup[lab], " - Absolute Change")
    } else {
      paste0("Absolute Change")
    }
  })

  range <- lab %>%
    group_by(ANALYTENAME) %>%
    mutate(
      MAX = max(LABHIGH),
      MIN = min(LABLOW)
    )
    
    
  desired_breaks <- c(1, 7, 14, 21, 28, 35, 42, 49, 56, 63, 70)
  
  output$CH <- renderPlotly({
    lab <- input$Lab
    unit_col <- paste0(lab, "_UN")
    hm_labs <- c("WBC", "HGB", "PLATELET", "NEUTRP", "MONOABS", "LYMPHABS", "EOSABS",
                 "BASOABS")
    
    if (lab %in% hm_labs) {
      d <- filtered_hm()
      date_col <- "LBDAT"
    } else {
      d <- filtered_ch()
      date_col <- "CHDTC"
    }
    
    d <- d %>%
      mutate(
        !!date_col := as.Date(.data[[date_col]]),
        !!lab := as.numeric(gsub(",", ".", .data[[lab]]))
      ) %>%
      arrange(SUBJECT, .data[[date_col]]) %>%
      group_by(SUBJECT) %>%
      mutate(VISIT_NUMBER = as.numeric(.data[[date_col]] - 
                                         first(.data[[date_col]]) + 1)) %>%
      ungroup()
    
    y_label <- d[[unit_col]][1]
  p <- ggplot(d, aes(x = VISIT_NUMBER, y = !!sym(input$Lab), color = SUBJECT)) +
    geom_line() +
    geom_point(aes(
      text = paste(
        "Subject:", SUBJECT,
        "<br>Study Day:", VISIT_NUMBER,
        "<br>", "Absolute Count", ":", round(.data[[input$Lab]], 2), y_label
      )
    )) +
    geom_segment(x = 0, xend = 71,
                       y = EVENT, yend = EVENT) +
    labs(x = "Study Day", y = y_label, title = NULL) +
    scale_x_continuous(limits = c(1, NA), breaks = desired_breaks) +
    theme(text = element_text(family = "Source Sans Pro"))
  ggplotly(p, tooltip = "text")
  })
  
  output$CREAT <- renderPlotly({
    lab <- input$Lab
    unit_col <- paste0(lab, "_UN")
    hm_labs <- c("WBC", "HGB", "PLATELET", "NEUTRP", "MONOABS", "LYMPHABS", "EOSABS",
                 "BASOABS")
    
    if (lab %in% hm_labs) {
      d <- filtered_hm()
      date_col <- "LBDAT"
    } else {
      d <- filtered_ch()
      date_col <- "CHDTC"
    }
    
    d <- d %>%
      mutate(
        !!date_col := as.Date(.data[[date_col]]),
        !!lab := as.numeric(gsub(",", ".", .data[[lab]]))
      ) %>%
      arrange(SUBJECT, .data[[date_col]]) %>%
      group_by(SUBJECT) %>%
      mutate(
        VISIT_NUMBER = as.numeric(.data[[date_col]] - first(.data[[date_col]]) + 1),
        PCT_CHNGE = (.data[[lab]] - lag(.data[[lab]])) / lag(.data[[lab]]) * 100,
        PCT_CHNGE = replace_na(PCT_CHNGE, 0)
      ) %>%
      ungroup()
    y_label <- d[[unit_col]][1]
    final <- paste0("Percent Change ", y_label)
    p <- ggplot(d, aes(x = VISIT_NUMBER, y = PCT_CHNGE, color = SUBJECT)) +
      geom_line() +
      geom_point(aes(
        text = paste(
          "Subject:", SUBJECT,
          "<br>Study Day:", VISIT_NUMBER,
          "<br>", "Percent Change", ":", round(.data[[input$Lab]], 2), "%"
        )
      )) +
      labs(x = "Study Day", y = final, title = NULL) +
      scale_x_continuous(limits = c(1, NA), breaks = desired_breaks) +
      theme(text = element_text(family = "Source Sans Pro"))
    ggplotly(p, tooltip = "text")
  })
  output$CHNGE <- renderPlotly({
    lab <- input$Lab
    unit_col <- paste0(lab, "_UN")
    hm_labs <- c("WBC", "HGB", "PLATELET", "NEUTRP", "MONOABS", "LYMPHABS", "EOSABS",
                 "BASOABS")
    
    if (lab %in% hm_labs) {
      d <- filtered_hm()
      date_col <- "LBDAT"
    } else {
      d <- filtered_ch()
      date_col <- "CHDTC"
    }
    
    d <- d %>%
      mutate(
        !!date_col := as.Date(.data[[date_col]]),
        !!lab := as.numeric(gsub(",", ".", .data[[lab]]))
      ) %>%
      arrange(SUBJECT, .data[[date_col]]) %>%
      group_by(SUBJECT) %>%
      mutate(
        VISIT_NUMBER = as.numeric(.data[[date_col]] - first(.data[[date_col]]) + 1),
        ABS_CHNGE = (.data[[lab]] - lag(.data[[lab]])),
        ABS_CHNGE = replace_na(ABS_CHNGE, 0)
      ) %>%
      ungroup()
    y_label <- d[[unit_col]][1]
    final <- paste0("Absolute Change ", y_label)
    p <- ggplot(d, aes(x = VISIT_NUMBER, y = ABS_CHNGE, color = SUBJECT)) +
      geom_line() +
      geom_point(aes(
        text = paste(
          "Subject:", SUBJECT,
          "<br>Study Day:", VISIT_NUMBER,
          "<br>", "Absolute Change", ":", round(.data[[input$Lab]], 2), y_label
        )
      )) +
      labs(x = "Study Day", y = final, title = NULL) +
      scale_x_continuous(limits = c(1, NA), breaks = desired_breaks) +
      theme(text = element_text(family = "Source Sans Pro"))
    ggplotly(p, tooltip = "text")
  })
}

# ShinyApp ----------------------------------------------------------------

shinyApp(ui, server, options = list(launch.browser = TRUE))

