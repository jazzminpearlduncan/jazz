
# ============================================================
# MUSIC ATTENDANCE DASHBOARD
# ============================================================

library(shiny)
library(tidyverse)
library(lubridate)
library(DT)

# ============================================================
# LOAD AND PREPARE DATA
# ============================================================

# Assumes your existing cleaning script creates temp.
# If it is in another file, uncomment and edit:
# source("cleaning_script.R")

attendance_data <- temp |>
  mutate(
    Date = as.Date(Date),
    Count = as.numeric(Count),
    Semester_Year = as.character(Semester_Year),
    Location = as.character(Location),
    Event_Type = as.character(Event_Type),
    Genre = as.character(Genre),
    Instrument = as.character(Instrument),
    Day_of_Week = as.character(Day_of_Week),
    Event_Name = as.character(Event_Name)
  )

# Remove rows without dates
attendance_data <- attendance_data |>
  filter(!is.na(Date))

# Choices for dropdowns
semester_choices <- sort(unique(
  na.omit(attendance_data$Semester_Year)
))

location_choices <- sort(unique(
  na.omit(attendance_data$Location)
))

event_type_choices <- sort(unique(
  na.omit(attendance_data$Event_Type)
))

genre_choices <- sort(unique(
  na.omit(attendance_data$Genre)
))

instrument_choices <- sort(unique(
  na.omit(attendance_data$Instrument)
))

day_choices <- c(
  "Monday", "Tuesday", "Wednesday",
  "Thursday", "Friday", "Saturday", "Sunday"
)

# Safe attendance slider limits
count_range <- range(attendance_data$Count, na.rm = TRUE)

if (!all(is.finite(count_range))) {
  count_range <- c(0, 1)
}

# ============================================================
# USER INTERFACE
# ============================================================

ui <- fluidPage(
  
  titlePanel("Music Attendance Dashboard"),
  
  tabsetPanel(
    
    # ========================================================
    # TAB 1: ATTENDANCE DATA
    # ========================================================
    
    tabPanel(
      "Attendance Data",
      
      sidebarLayout(
        
        sidebarPanel(
          
          h4("Filter Attendance Data"),
          
          sliderInput(
            "date",
            "Date Range:",
            min = min(attendance_data$Date),
            max = max(attendance_data$Date),
            value = range(attendance_data$Date)
          ),
          
          sliderInput(
            "count",
            "Attendance Count:",
            min = floor(count_range[1]),
            max = ceiling(count_range[2]),
            value = floor(count_range[1]) %>%
              c(ceiling(count_range[2])),
            step = 1
          ),
          
          selectizeInput(
            "semester",
            "Semester:",
            choices = semester_choices,
            selected = semester_choices,
            multiple = TRUE
          ),
          
          selectizeInput(
            "location",
            "Location:",
            choices = location_choices,
            selected = location_choices,
            multiple = TRUE
          ),
          
          selectizeInput(
            "event_type",
            "Event Type:",
            choices = event_type_choices,
            selected = event_type_choices,
            multiple = TRUE
          ),
          
          selectizeInput(
            "genre",
            "Genre:",
            choices = genre_choices,
            selected = genre_choices,
            multiple = TRUE
          ),
          
          selectizeInput(
            "instrument",
            "Instrument:",
            choices = instrument_choices,
            selected = instrument_choices,
            multiple = TRUE
          ),
          
          selectizeInput(
            "day",
            "Day of Week:",
            choices = day_choices,
            selected = day_choices,
            multiple = TRUE
          ),
          
          actionButton(
            "reset",
            "Reset All Filters"
          ),
          
          br(), br(),
          
          downloadButton(
            "download",
            "Download Filtered Data"
          )
        ),
        
        mainPanel(
          
          h3("Attendance Results"),
          
          verbatimTextOutput("row_count"),
          
          DTOutput("attendance_table")
          
        )
      )
    ),
    
    # ========================================================
    # TAB 2: VISUALIZATIONS
    # ========================================================
    
    tabPanel(
      "Visualizations",
      
      sidebarLayout(
        
        sidebarPanel(
          
          h4("Explore Similar Events"),
          
          p(
            "Select characteristics of events to see ",
            "how attendance changes over time."
          ),
          
          # Date range
          sliderInput(
            "viz_date",
            "Date Range:",
            min = min(attendance_data$Date),
            max = max(attendance_data$Date),
            value = range(attendance_data$Date)
          ),
          
          tags$hr(),
          
          h4("Event Characteristics"),
          
          # Semester
          selectizeInput(
            "viz_semester",
            "Semester:",
            choices = semester_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
          # Location
          selectizeInput(
            "viz_location",
            "Location:",
            choices = location_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
          # Event type
          selectizeInput(
            "viz_event_type",
            "Event Type:",
            choices = event_type_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
          # Genre
          selectizeInput(
            "viz_genre",
            "Genre:",
            choices = genre_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
          # Instrument
          selectizeInput(
            "viz_instrument",
            "Instrument:",
            choices = instrument_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
          # Day of week
          selectizeInput(
            "viz_day",
            "Day of Week:",
            choices = day_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
          # Search by event name
          selectizeInput(
            "viz_event_name",
            "Event Name:",
            choices = sort(unique(
              na.omit(attendance_data$Event_Name)
            )),
            selected = character(0),
            multiple = TRUE
          ),
          
          tags$hr(),
          
          # Measurement
          radioButtons(
            "viz_metric",
            "What would you like to graph?",
            choices = c(
              "Average Attendance" = "average",
              "Total Attendance" = "total",
              "Number of Events" = "events"
            ),
            selected = "average"
          ),
          
          # Time grouping
          selectInput(
            "viz_period",
            "Group Events By:",
            choices = c(
              "Month" = "month",
              "Semester" = "semester",
              "Year" = "year"
            ),
            selected = "month"
          ),
          
          actionButton(
            "viz_reset",
            "Reset Visualization Filters"
          )
          
        ),
        
        mainPanel(
          
          h3("Event Trends Over Time"),
          
          textOutput("viz_n"),
          
          plotOutput(
            "attendance_plot",
            height = "500px"
          ),
          
          tags$hr(),
          
          h4("Matching Events"),
          
          DTOutput("viz_table")
          
        )
      )
    )
  )
)

# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {
  
  # ==========================================================
  # TAB 1: DATA FILTERING
  # ==========================================================
  
  filtered_data <- reactive({
    
    attendance_data |>
      
      filter(
        Date >= input$date[1],
        Date <= input$date[2],
        Count >= input$count[1],
        Count <= input$count[2],
        Semester_Year %in% input$semester,
        Location %in% input$location,
        Event_Type %in% input$event_type,
        Genre %in% input$genre,
        Instrument %in% input$instrument,
        Day_of_Week %in% input$day
      )
    
  })
  
  # Number of matching rows
  
  output$row_count <- renderText({
    
    paste(
      "Number of events:",
      nrow(filtered_data())
    )
    
  })
  
  # Data table
  
  output$attendance_table <- renderDT({
    
    datatable(
      filtered_data(),
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        searching = TRUE
      ),
      rownames = FALSE
    )
    
  })
  
  # Download data
  
  output$download <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "filtered_attendance_",
        Sys.Date(),
        ".csv"
      )
      
    },
    
    content = function(file) {
      
      write_csv(filtered_data(), file)
      
    }
    
  )
  
  # Reset first tab
  
  observeEvent(input$reset, {
    
    updateSliderInput(
      session,
      "date",
      value = range(attendance_data$Date)
    )
    
    updateSliderInput(
      session,
      "count",
      value = c(
        floor(count_range[1]),
        ceiling(count_range[2])
      )
    )
    
    updateSelectizeInput(
      session, "semester",
      selected = semester_choices
    )
    
    updateSelectizeInput(
      session, "location",
      selected = location_choices
    )
    
    updateSelectizeInput(
      session, "event_type",
      selected = event_type_choices
    )
    
    updateSelectizeInput(
      session, "genre",
      selected = genre_choices
    )
    
    updateSelectizeInput(
      session, "instrument",
      selected = instrument_choices
    )
    
    updateSelectizeInput(
      session, "day",
      selected = day_choices
    )
    
  })
  
  # ==========================================================
  # TAB 2: VISUALIZATION FILTERING
  # ==========================================================
  
  viz_data <- reactive({
    
    data <- attendance_data |>
      
      filter(
        Date >= input$viz_date[1],
        Date <= input$viz_date[2]
      )
    
    # Apply filters only when values are selected
    
    if (length(input$viz_semester) > 0) {
      
      data <- data |>
        filter(
          Semester_Year %in% input$viz_semester
        )
      
    }
    
    if (length(input$viz_location) > 0) {
      
      data <- data |>
        filter(
          Location %in% input$viz_location
        )
      
    }
    
    if (length(input$viz_event_type) > 0) {
      
      data <- data |>
        filter(
          Event_Type %in% input$viz_event_type
        )
      
    }
    
    if (length(input$viz_genre) > 0) {
      
      data <- data |>
        filter(
          Genre %in% input$viz_genre
        )
      
    }
    
    if (length(input$viz_instrument) > 0) {
      
      data <- data |>
        filter(
          Instrument %in% input$viz_instrument
        )
      
    }
    
    if (length(input$viz_day) > 0) {
      
      data <- data |>
        filter(
          Day_of_Week %in% input$viz_day
        )
      
    }
    
    if (length(input$viz_event_name) > 0) {
      
      data <- data |>
        filter(
          Event_Name %in% input$viz_event_name
        )
      
    }
    
    data
    
  })
  
  # ==========================================================
  # SUMMARIZE EVENTS OVER TIME
  # ==========================================================
  
  viz_summary <- reactive({
    
    data <- viz_data()
    
    req(nrow(data) > 0)
    
    # Create time periods
    
    data <- data |>
      
      mutate(
        
        Period = case_when(
          
          input$viz_period == "month" ~
            floor_date(Date, "month"),
          
          input$viz_period == "semester" ~
            as.Date(
              paste0(
                year(Date),
                if_else(
                  month(Date) <= 5,
                  "-01-01",
                  "-08-01"
                )
              )
            ),
          
          input$viz_period == "year" ~
            floor_date(Date, "year")
          
        )
        
      )
    
    # Calculate selected measurement
    
    if (input$viz_metric == "average") {
      
      result <- data |>
        
        group_by(Period) |>
        
        summarise(
          
          Value = if (
            all(is.na(Count))
          ) {
            NA_real_
          } else {
            mean(Count, na.rm = TRUE)
          },
          
          Events = n(),
          
          .groups = "drop"
          
        )
      
    } else if (input$viz_metric == "total") {
      
      result <- data |>
        
        group_by(Period) |>
        
        summarise(
          
          Value = sum(
            Count,
            na.rm = TRUE
          ),
          
          Events = n(),
          
          .groups = "drop"
          
        )
      
    } else {
      
      result <- data |>
        
        group_by(Period) |>
        
        summarise(
          
          Value = n(),
          
          Events = n(),
          
          .groups = "drop"
          
        )
      
    }
    
    result |>
      arrange(Period)
    
  })
  
  # ==========================================================
  # CREATE GRAPH
  # ==========================================================
  
  output$attendance_plot <- renderPlot({
    
    graph_data <- viz_summary()
    
    req(nrow(graph_data) > 0)
    
    # Determine y-axis label
    
    y_label <- switch(
      
      input$viz_metric,
      
      average = "Average Attendance",
      
      total = "Total Attendance",
      
      events = "Number of Events"
      
    )
    
    # Determine graph title
    
    title_text <- paste(
      y_label,
      "Over Time"
    )
    
    # Create graph
    
    ggplot(
      graph_data,
      aes(
        x = Period,
        y = Value
      )
    ) +
      
      geom_line(
        linewidth = 1.2,
        color = "#376B8C",
        na.rm = TRUE
      ) +
      
      geom_point(
        size = 3,
        color = "#376B8C",
        na.rm = TRUE
      ) +
      
      labs(
        
        title = title_text,
        
        subtitle = paste(
          "Grouped by",
          input$viz_period
        ),
        
        x = "Date",
        
        y = y_label
        
      ) +
      
      scale_x_date(
        
        date_labels = if (
          input$viz_period == "year"
        ) {
          "%Y"
        } else {
          "%b %Y"
        }
        
      ) +
      
      theme_minimal(base_size = 14) +
      
      theme(
        
        plot.title = element_text(
          face = "bold",
          size = 18
        ),
        
        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        )
        
      )
    
  })
  
  # ==========================================================
  # NUMBER OF MATCHING EVENTS
  # ==========================================================
  
  output$viz_n <- renderText({
    
    paste(
      "Matching events:",
      nrow(viz_data())
    )
    
  })
  
  # ==========================================================
  # MATCHING EVENTS TABLE
  # ==========================================================
  
  output$viz_table <- renderDT({
    
    datatable(
      
      viz_data() |>
        
        select(
          Date,
          Semester_Year,
          Time2,
          Location,
          Event_Name,
          Count,
          Event_Type,
          Genre,
          Instrument,
          Day_of_Week
        ) |>
        
        arrange(desc(Date)),
      
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        searching = TRUE
      ),
      
      rownames = FALSE
      
    )
    
  })
  
  # ==========================================================
  # RESET VISUALIZATION FILTERS
  # ==========================================================
  
  observeEvent(input$viz_reset, {
    
    updateSliderInput(
      session,
      "viz_date",
      value = range(attendance_data$Date)
    )
    
    updateSelectizeInput(
      session, "viz_semester",
      selected = character(0)
    )
    
    updateSelectizeInput(
      session, "viz_location",
      selected = character(0)
    )
    
    updateSelectizeInput(
      session, "viz_event_type",
      selected = character(0)
    )
    
    updateSelectizeInput(
      session, "viz_genre",
      selected = character(0)
    )
    
    updateSelectizeInput(
      session, "viz_instrument",
      selected = character(0)
    )
    
    updateSelectizeInput(
      session, "viz_day",
      selected = character(0)
    )
    
    updateSelectizeInput(
      session, "viz_event_name",
      selected = character(0)
    )
    
    updateRadioButtons(
      session,
      "viz_metric",
      selected = "average"
    )
    
    updateSelectInput(
      session,
      "viz_period",
      selected = "month"
    )
    
  })
  
}

# ============================================================
# RUN APP
# ============================================================

shinyApp(
  ui = ui,
  server = server
)
