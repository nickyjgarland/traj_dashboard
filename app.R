library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(plotly)
library(DT)
library(RColorBrewer)
library(scales)

# ==============================================================================
# 1. DATA LOADING & PREPROCESSING
# ==============================================================================
trac <- read.csv("trac_database_171226.csv", stringsAsFactors = FALSE)

trac <- trac %>%
  mutate(
    year_pub = as.numeric(year_pub),
    collaborative_label = ifelse(as.logical(collaborative) | collaborative == "TRUE", "Yes", "No"),
    pub_type_label = case_when(
      type == "proc" ~ "TRAC Proceedings",
      type == "themes" ~ "TRAC Themes",
      type == "traj" ~ "TRAJ Article",
      type == "traj book review" ~ "TRAJ Book Reviews",
      type == "traj special issue" ~ "TRAJ Special Issues",
      TRUE ~ journal
    ),
    uk_status = ifelse(institution_country %in% c("England", "Scotland", "Wales", "Northern Ireland"), "UK", "Non-UK")
  )

# Helper to extract clean unique tags from space-separated strings
extract_unique_keywords <- function(column_data) {
  words <- unlist(str_split(tolower(trimws(column_data)), "\\s+"))
  words <- words[words != "" & !is.na(words)]
  sort(unique(words))
}

pub_choices     <- sort(unique(trac$pub_type_label))
instit_choices  <- sort(unique(trac$institution_type))

min_year <- min(trac$year_pub, na.rm = TRUE)
max_year <- max(trac$year_pub, na.rm = TRUE)

# Recode lookup tables for Case Study Countries (Figures 10 & 11)
country_map_recode <- c(
  "britain" = "United Kingdom", "algeria" = "Algeria", "austria" = "Austria",
  "belgium" = "Belgium", "croatia" = "Croatia", "cyprus" = "Cyprus",
  "denmark" = "Denmark", "egypt" = "Egypt", "ethiopia" = "Ethiopia",
  "france" = "France", "germany" = "Germany", "greece" = "Greece",
  "hungary" = "Hungary", "iraq" = "Iraq", "ireland" = "Ireland",
  "israel" = "Israel", "italy" = "Italy", "jordan" = "Jordan",
  "libya" = "Libya", "macedonia" = "North Macedonia", "morocco" = "Morocco",
  "netherlands" = "Netherlands", "norway" = "Norway", "portugal" = "Portugal",
  "romania" = "Romania", "spain" = "Spain", "sweden" = "Sweden",
  "switzerland" = "Switzerland", "syria" = "Syria", "tunisia" = "Tunisia",
  "turkey" = "Turkey", "usa" = "United States"
)

region_recode <- c(
  "britain" = "UK",
  "romania" = "Central Europe", "croatia" = "Central Europe",
  "hungary" = "Central Europe", "macedonia" = "Central Europe",
  "ethiopia" = "East Africa",
  "jordan" = "Middle East", "syria" = "Middle East",
  "israel" = "Middle East", "iraq" = "Middle East",
  "libya" = "North Africa", "algeria" = "North Africa",
  "morocco" = "North Africa", "egypt" = "North Africa", "tunisia" = "North Africa",
  "usa" = "North America",
  "denmark" = "Northern Europe", "norway" = "Northern Europe", "sweden" = "Northern Europe",
  "greece" = "Southern Europe", "italy" = "Southern Europe", "turkey" = "Southern Europe",
  "spain" = "Southern Europe", "portugal" = "Southern Europe", "cyprus" = "Southern Europe",
  "france" = "Western Europe", "germany" = "Western Europe",
  "switzerland" = "Western Europe", "austria" = "Western Europe",
  "netherlands" = "Western Europe", "belgium" = "Western Europe", "ireland" = "Western Europe"
)

# ==============================================================================
# 2. USER INTERFACE (UI)
# ==============================================================================
ui <- dashboardPage(
  skin = "black",
  dashboardHeader(title = "TRAC Publications Dashboard", titleWidth = 260),
  
  dashboardSidebar(
    width = 260,
    sidebarMenu(
      id = "tabs",
      menuItem("1. Overview", tabName = "tab_info", icon = icon("landmark")),
      menuItem("2. The Data", tabName = "tab_data", icon = icon("database")),
      menuItem("3. What are TRAC Publications?", tabName = "tab_what", icon = icon("book-open")),
      menuItem("4. Who published in TRAC?", tabName = "tab_who", icon = icon("users")),
      menuItem("5. Do people collaborate in TRAC?", tabName = "tab_collab", icon = icon("people-group"))
    ),
    hr(),
    div(
      style = "padding: 15px; font-size: 12px; color: #b8c7ce; line-height: 1.4;",
      strong("TRAC at 30: A Bibliometric Analysis"),
      p(style = "margin-top: 5px;", "Garland, N. (2021), TRAJ 4(1): 1."),
      tags$a(href = "https://doi.org/10.16995/traj.4344", target = "_blank", "Read the Open Access Paper →")
    )
  ),
  
  dashboardBody(
    tabItems(
      # ------------------------------------------------------------------------
      # TAB 1: INFO PAGE
      # ------------------------------------------------------------------------
      tabItem(
        tabName = "tab_info",
        fluidRow(
          box(
            title = "About This Dashboard",
            status = "primary",
            solidHeader = TRUE,
            width = 8,
            p("This interactive dashboard accompanies the publication ",
              em("‘TRAC at 30: A Bibliometric Analysis of the TRAC Community’"),
              " (Garland 2021), which examines three decades of publications from the Theoretical Roman Archaeology Conference (TRAC)."),
            p("Because TRAC publications are not indexed in standard bibliometric databases such as Web of Science or Scopus, ",
              "this dataset was manually compiled in 2020 from all 399 articles published across the TRAC community, including the ",
              strong("TRAC Conference Proceedings,"), " ",
              strong("TRAC Themes in Roman Archaeology,"), " and the ",
              strong("Theoretical Roman Archaeology Journal (TRAJ).")),
            p("Created in 2026, this dashboard provides an interactive resource that updates the original database, ",
              "allowing users to test the original conclusions and see where, after 35 years, the TRAC community currently stands."),
            p("This dashboard brings together a streamlined version of the original ", em("TRAC at 30"),
              " dataset (with certain columns omitted) and updated metadata retrieved through the Open Library of Humanities OAI-PMH protocol; ",
              "all entries were subsequently checked manually and amended where necessary."),
            h4("How to Explore the Dashboard"),
            tags$ul(
              tags$li(strong("The Data:"), " Search, filter, and export the full bibliographic database by year, author, and institution."),
              tags$li(strong("What are TRAC Publications?:"), " Explore the types of publications produced by the TRAC community."),
              tags$li(strong("Who published in TRAC?:"), " Examine institutional diversity and top contributing universities."),
              tags$li(strong("Do people collaborate in TRAC?:"), " Explore single vs. multi-author collaboration trends.")
            )
          ),
          
          box(
            title = "Publication & Data Citation",
            status = "info",
            solidHeader = FALSE,
            width = 4,
            p(strong("Original Article:")),
            p("Garland, N. 2021. TRAC at 30: A Bibliometric Analysis of the TRAC Community. ",
              em("Theoretical Roman Archaeology Journal,"), " 4(1): 1, pp. 1–37."),
            p(
              tags$a(
                href = "https://doi.org/10.16995/traj.4344",
                target = "_blank",
                class = "btn btn-primary btn-sm",
                icon("external-link-alt"), HTML("&nbsp;Read Open-Access Paper")
              )
            ),
            hr(),
            p(strong("Code Availability:")),
            p("The underlying R code is shared under a Creative Commons Attribution 4.0 International License (CC BY 4.0)."),
            p(
              tags$a(
                href = "https://github.com/nickyjgarland/traj_dashboard",
                target = "_blank",
                class = "btn btn-default btn-sm",
                icon("github"), HTML("&nbsp;View GitHub Repository")
              )
            ),
            hr(),
            p(strong("Dataset:")),
            p("The dataset is shared under a Creative Commons Attribution 4.0 International License (CC BY 4.0)."),
            p(
              tags$a(
                href = "https://raw.githubusercontent.com/nickyjgarland/traj_dashboard/main/trac_database.csv",
                download = "trac_database.csv",
                target = "_blank",
                class = "btn btn-success btn-sm",
                icon("download"), HTML("&nbsp;Download Dataset (CSV)")
              )
            )
          )
        )
      ),
      # ------------------------------------------------------------------------
      # TAB 2: THE DATA
      # ------------------------------------------------------------------------
      tabItem(
        tabName = "tab_data",
        fluidRow(
          box(
            title = "Search & Filter Corpus", status = "primary", solidHeader = TRUE, width = 12, collapsible = TRUE,
            fluidRow(
              column(
                width = 4,
                sliderInput("db_year", "Publication Year:",
                            min = min_year, max = max_year,
                            value = c(min_year, max_year), sep = "")
              ),
              column(
                width = 4,
                selectizeInput("db_pub_type", "Publication Type:",
                               choices = pub_choices, multiple = TRUE,
                               options = list(placeholder = "All publication types..."))
              ),
              column(
                width = 4,
                br(),
                actionButton("reset_filters", "Reset Filters", icon = icon("undo"), class = "btn-warning"),
                downloadButton("download_data", "Export Filtered CSV", class = "btn-success")
              )
            )
          )
        ),
        fluidRow(
          box(
            title = "TRAC Publication Database", status = "primary", solidHeader = FALSE, width = 12,
            DTOutput("trac_table")
          )
        )
      ),
      # ------------------------------------------------------------------------
      # TAB 3: WHAT ARE TRAC PUBLICATIONS?
      # ------------------------------------------------------------------------
      tabItem(
        tabName = "tab_what",
        fluidRow(
          box(
            title = "Filter Publications", status = "primary", solidHeader = TRUE, width = 12,
            fluidRow(
              column(
                width = 4,
                sliderInput("what_year", "Publication Year:",
                            min = min_year, max = max_year,
                            value = c(min_year, max_year), sep = "")
              ),
              column(
                width = 8,
                checkboxGroupInput("what_pub_type", "Publication Type:",
                                   choices = pub_choices, selected = pub_choices,
                                   inline = TRUE)
              )
            )
          )
        ),
        fluidRow(
          box(
            title = "Number and Type of TRAC Publications Published Per Year",
            status = "info", solidHeader = TRUE, width = 12,
            plotlyOutput("plot_fig1", height = "450px")
          )
        )
      ),
      # ------------------------------------------------------------------------
      # TAB 4: WHO PUBLISHED IN TRAC?
      # ------------------------------------------------------------------------
      # ------------------------------------------------------------------------
      # TAB 4: WHO PUBLISHED IN TRAC?
      # ------------------------------------------------------------------------
      tabItem(
        tabName = "tab_who",
        fluidRow(
          box(
            title = "Filter Authorship Data", status = "primary", solidHeader = TRUE, width = 12,
            fluidRow(
              column(
                width = 4,
                sliderInput("who_year", "Year Range:",
                            min = min_year, max = max_year,
                            value = c(min_year, max_year), sep = "")
              ),
              column(
                width = 4,
                radioButtons("who_metric", "Bar Chart Scale:",
                             choices = c("Percentage (%)" = "percent", "Article Count" = "count"),
                             selected = "percent", inline = TRUE)
              )
            )
          )
        ),
        fluidRow(
          box(
            title = "Author Institution Types Over Time",
            status = "info", solidHeader = TRUE, width = 12,
            plotlyOutput("plot_fig2", height = "450px")
          )
        ),
        fluidRow(
          box(
            title = "Top 10 Contributing Institutions",
            status = "info", solidHeader = TRUE, width = 12,
            plotlyOutput("plot_top_instit", height = "420px")
          )
        )
      ),
      # ------------------------------------------------------------------------
      # TAB 5: DO PEOPLE COLLABORATE IN TRAC?
      # ------------------------------------------------------------------------
      tabItem(
        tabName = "tab_collab",
        fluidRow(
          box(
            title = "Filter Collaboration Data", status = "primary", solidHeader = TRUE, width = 12,
            fluidRow(
              column(
                width = 4,
                sliderInput("collab_year", "Year Range:",
                            min = min_year, max = max_year,
                            value = c(min_year, max_year), sep = "")
              ),
              column(
                width = 4,
                radioButtons("collab_metric", "Bar Chart Scale:",
                             choices = c("Percentage (%)" = "percent", "Article Count" = "count"),
                             selected = "percent", inline = TRUE)
              )
            )
          )
        ),
          fluidRow(
            box(
              title = "Single vs. Multi-Author Collaboration Over Time (Figure 3)",
              status = "info", solidHeader = TRUE, width = 12,
              plotlyOutput("plot_fig3", height = "380px")
          )
        )
      )
      )
      )
    )

# ==============================================================================
# 3. SERVER LOGIC
# ==============================================================================
server <- function(input, output, session) {
  
  # Whole-word keyword matcher
  filter_by_keywords <- function(df, col_name, selected_words) {
    if (is.null(selected_words) || length(selected_words) == 0) return(df)
    pattern <- paste0("\\b(", paste(str_escape(selected_words), collapse = "|"), ")\\b")
    df %>% filter(str_detect(.data[[col_name]], regex(pattern, ignore_case = TRUE)))
  }
  
  # ----------------------------------------------------------------------------
  # TAB 2: DATA
  # ----------------------------------------------------------------------------
  filtered_db <- reactive({
    df <- trac %>%
      filter(year_pub >= input$db_year[1], year_pub <= input$db_year[2])
    
    if (!is.null(input$db_pub_type) && length(input$db_pub_type) > 0) {
      df <- df %>% filter(pub_type_label %in% input$db_pub_type)
    }
    df
  })
  
  observeEvent(input$reset_filters, {
    updateSliderInput(session, "db_year", value = c(min_year, max_year))
    updateSelectizeInput(session, "db_pub_type", selected = character(0))
  })
  
  output$trac_table <- renderDT({
    display_df <- filtered_db() %>%
      select(
        Year = year_pub,
        Authors = authors,
        Title = title,
        `Publication Type` = pub_type_label,
        Institution = lead_author_institution,
        `Institution Type` = institution_type,
        `Full Reference` = full_reference
      )
    
    datatable(
      display_df,
      rownames = FALSE,
      options = list(pageLength = 12, scrollX = TRUE, autoWidth = TRUE)
    )
  })
  
  output$download_data <- downloadHandler(
    filename = function() paste0("TRAC_filtered_corpus_", Sys.Date(), ".csv"),
    content = function(file) write.csv(filtered_db(), file, row.names = FALSE)
  )
  
  # ----------------------------------------------------------------------------
  # TAB 3: WHAT ARE TRAC PUBLICATIONS?
  # ----------------------------------------------------------------------------
  output$plot_fig1 <- renderPlotly({
    req(input$what_pub_type)
    
    df_fig1 <- trac %>%
      filter(
        year_pub >= input$what_year[1],
        year_pub <= input$what_year[2],
        pub_type_label %in% input$what_pub_type
      ) %>%
      count(year_pub, pub_type_label, name = "count") %>%
      mutate(
        tip = paste0(
          "<b>Year:</b> ", year_pub, "<br>",
          "<b>Type:</b> ", pub_type_label, "<br>",
          "<b>Articles:</b> ", count
        )
      )
    
    # Original Figure 1 colours + a 4th colour for Book Reviews
    fig1_cols <- c(
      "TRAC Proceedings"  = "#66C2A5",
      "TRAC Themes"       = "#3288BD",
      "TRAJ Article"      = "#F46D43",
      "TRAJ Book Reviews" = "#8DA0CB",
      "TRAJ Special Issues" = "#E78AC3"
    )
    
    p <- ggplot(df_fig1, aes(x = factor(year_pub), y = count, fill = pub_type_label, text = tip)) +
      geom_col(position = "stack") +
      scale_fill_manual(values = fig1_cols) +
      labs(x = "Publication Year", y = "Number of Articles", fill = "Publication Type") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
  
  # ----------------------------------------------------------------------------
  # TAB 4: WHO  PUBLISHED IN TRAC?
  # ----------------------------------------------------------------------------
  
  who_data <- reactive({
    trac %>%
      filter(
        year_pub >= input$who_year[1],
        year_pub <= input$who_year[2]
      )
  })
  
  # Figure 2: Institution Types
  output$plot_fig2 <- renderPlotly({
    df <- who_data() %>%
      count(year_pub, institution_type, name = "count") %>%
      group_by(year_pub) %>%
      mutate(
        percent = count / sum(count),
        tip = paste0("<b>Year:</b> ", year_pub, "<br><b>Type:</b> ", institution_type,
                     "<br><b>Articles:</b> ", count, " (", round(percent * 100, 1), "%)")
      ) %>%
      ungroup()
    
    all_types <- sort(unique(trac$institution_type))
    mycolors <- setNames(colorRampPalette(brewer.pal(8, "Spectral"))(length(all_types)), all_types)
    
    p <- if (input$who_metric == "percent") {
      ggplot(df, aes(x = factor(year_pub), y = percent, fill = institution_type, text = tip)) +
        geom_col(position = "fill") +
        scale_y_continuous(labels = percent_format()) +
        labs(x = "Publication Year", y = "Percentage of Total", fill = "Institution Type")
    } else {
      ggplot(df, aes(x = factor(year_pub), y = count, fill = institution_type, text = tip)) +
        geom_col(position = "stack") +
        labs(x = "Publication Year", y = "Number of Articles", fill = "Institution Type")
    }
    
    p <- p + scale_fill_manual(values = mycolors) + theme_minimal() +
      theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
  
  # Table 3: Top 10 Institutions
  output$plot_top_instit <- renderPlotly({
    df <- who_data() %>%
      filter(!lead_author_institution %in% c("Unknown", "Independent Researcher", "Freelance Archaeologist", "Retired")) %>%
      count(lead_author_institution, name = "count") %>%
      arrange(desc(count)) %>%
      slice_head(n = 10) %>%
      mutate(
        lead_author_institution = reorder(lead_author_institution, count),
        tip = paste0("<b>", lead_author_institution, "</b><br>Articles: ", count)
      )
    
    p <- ggplot(df, aes(x = lead_author_institution, y = count, text = tip)) +
      geom_col(fill = "#3288BD") +
      coord_flip() +
      labs(x = "", y = "Article Frequency") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  # ----------------------------------------------------------------------------
  # TAB 5: DO PEOPLE COLLABORATE IN TRAC?
  # ----------------------------------------------------------------------------
  # Figure 3: Single vs Multi-Author
  output$plot_fig3 <- renderPlotly({
    df <- trac %>%
      filter(
        year_pub >= input$collab_year[1],
        year_pub <= input$collab_year[2]
      ) %>%
      count(year_pub, collaborative_label, name = "count") %>%
      group_by(year_pub) %>%
      mutate(
        percent = count / sum(count),
        tip = paste0("<b>Year:</b> ", year_pub, "<br><b>Collaborative:</b> ", collaborative_label,
                     "<br><b>Articles:</b> ", count, " (", round(percent * 100, 1), "%)")
      ) %>%
      ungroup()
    
    collab_cols <- c("No" = "#66C2A5", "Yes" = "#F46D43")
    
    p <- if (input$collab_metric == "percent") {
      ggplot(df, aes(x = factor(year_pub), y = percent, fill = collaborative_label, text = tip)) +
        geom_col(position = "fill") +
        scale_y_continuous(labels = percent_format()) +
        labs(x = "Publication Year", y = "Percentage of Articles", fill = "Collaborative?")
    } else {
      ggplot(df, aes(x = factor(year_pub), y = count, fill = collaborative_label, text = tip)) +
        geom_col(position = "stack") +
        labs(x = "Publication Year", y = "Number of Articles", fill = "Collaborative?")
    }
    
    p <- p + scale_fill_manual(values = collab_cols) + theme_minimal() +
      theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
}

# ==============================================================================
# 4. RUN APPLICATION
# ==============================================================================
shinyApp(ui = ui, server = server)
