
# ============================================================
# MUSIC ATTENDANCE + SOCIAL MEDIA DASHBOARD
# ============================================================

library(shiny)
library(tidyverse)
library(lubridate)
library(DT)
library(readr)
library(ggplot2)

# ============================================================
# 1. LOAD AND PREPARE DATA
# ============================================================

# If temp is created in a separate cleaning script, uncomment:
# source("cleaning_script.R")
# Load attendance data
source("cleaning_script.R")

# Load Instagram data
instagram_data <- read.csv(
  "instagram_combined_daily.csv",
  stringsAsFactors = FALSE
)
# Attendance data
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
  ) |>
  filter(!is.na(Date))

# Instagram data
instagram_daily <- read_csv(
  "instagram_combined_daily.csv",
  show_col_types = FALSE
) |>
  mutate(Date = as.Date(Date))

# Attendance summarized by date
attendance_daily <- attendance_data |>
  filter(!is.na(Count)) |>
  group_by(Date) |>
  summarise(
    Average_Attendance = mean(Count, na.rm = TRUE),
    Total_Attendance = sum(Count, na.rm = TRUE),
    Number_of_Events = n(),
    .groups = "drop"
  )

# Instagram metrics
social_metrics <- c(
  "Post Reach" = "Post_Reach",
  "Post Impressions" = "Post_Impressions",
  "Post Likes" = "Post_Likes",
  "Post Comments" = "Post_Comments",
  "Post Shares" = "Post_Shares",
  "Post Saves" = "Post_Saves",
  "Post Profile Visits" = "Post_Profile_Visits",
  "Post Follows" = "Post_Follows",
  
  "Reel Reach" = "Reel_Reach",
  "Reel Plays" = "Reel_Plays",
  "Reel Likes" = "Reel_Likes",
  "Reel Comments" = "Reel_Comments",
  "Reel Shares" = "Reel_Shares",
  "Reel Saves" = "Reel_Saves",
  
  "Story Reach" = "Story_Reach",
  "Story Impressions" = "Story_Impressions",
  "Story Shares" = "Story_Shares",
  "Story Reactions" = "Story_Reactions",
  "Story Profile Visits" = "Story_Profile_Visits",
  "Story Follows" = "Story_Follows",
  "Story Replies" = "Story_Replies",
  "Story Link Taps" = "Story_Link_Taps"
)

# Keep only metrics that actually exist in the file
social_metrics <- social_metrics[
  social_metrics %in% names(instagram_daily)
]

# Attendance dropdown choices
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

if (count_range[1] == count_range[2]) {
  count_range <- count_range + c(-1, 1)
}

# Date ranges
attendance_dates <- range(attendance_data$Date, na.rm = TRUE)

social_dates <- range(instagram_daily$Date, na.rm = TRUE)

all_dates <- range(
  c(attendance_data$Date, instagram_daily$Date),
  na.rm = TRUE
)


# ============================================================
# 2. USER INTERFACE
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
            min = attendance_dates[1],
            max = attendance_dates[2],
            value = attendance_dates
          ),
          
          sliderInput(
            "count",
            "Attendance Count:",
            min = floor(count_range[1]),
            max = ceiling(count_range[2]),
            value = c(
              floor(count_range[1]),
              ceiling(count_range[2])
            ),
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
    # TAB 2: ATTENDANCE VISUALIZATIONS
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
          
          sliderInput(
            "viz_date",
            "Date Range:",
            min = attendance_dates[1],
            max = attendance_dates[2],
            value = attendance_dates
          ),
          
          tags$hr(),
          
          h4("Event Characteristics"),
          
          selectizeInput(
            "viz_semester",
            "Semester:",
            choices = semester_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
          selectizeInput(
            "viz_location",
            "Location:",
            choices = location_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
          selectizeInput(
            "viz_event_type",
            "Event Type:",
            choices = event_type_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
          selectizeInput(
            "viz_genre",
            "Genre:",
            choices = genre_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
          selectizeInput(
            "viz_instrument",
            "Instrument:",
            choices = instrument_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
          selectizeInput(
            "viz_day",
            "Day of Week:",
            choices = day_choices,
            selected = character(0),
            multiple = TRUE
          ),
          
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
    ),
    
    
    # ========================================================
    # TAB 3: SOCIAL MEDIA + ATTENDANCE
    # ========================================================
    
    tabPanel(
      "Social Media + Attendance",
      
      sidebarLayout(
        
        sidebarPanel(
          
          h4("Explore Social Media and Attendance"),
          
          dateRangeInput(
            "social_date_range",
            "Date Range:",
            start = all_dates[1],
            end = all_dates[2],
            min = all_dates[1],
            max = all_dates[2]
          ),
          
          selectInput(
            "social_metric",
            "Instagram Metric:",
            choices = social_metrics,
            selected = unname(social_metrics[1])
          ),
          
          radioButtons(
            "attendance_metric",
            "Attendance Measure:",
            choices = c(
              "Average Attendance" = "Average_Attendance",
              "Total Attendance" = "Total_Attendance",
              "Number of Events" = "Number_of_Events"
            ),
            selected = "Average_Attendance"
          )
        ),
        
        mainPanel(
          
          h3("Concert Attendance Over Time"),
          
          plotOutput(
            "attendance_social_plot",
            height = "300px"
          ),
          
          tags$hr(),
          
          h3("Instagram Engagement Over Time"),
          
          plotOutput(
            "instagram_social_plot",
            height = "300px"
          ),
          
          tags$hr(),
          
          h3("Social Media vs. Concert Attendance"),
          
          p(
            "Each point represents a date with data in both datasets."
          ),
          
          plotOutput(
            "social_attendance_scatter",
            height = "400px"
          ),
          
          textOutput("social_correlation"),
          
          tags$hr(),
          
          h3("Matching Dates and Data"),
          
          DTOutput("social_attendance_table")
        )
      )
    )
  )
)


# ============================================================
# 3. SERVER
# ============================================================

server <- function(input, output, session) {
  
  # ==========================================================
  # TAB 1: ATTENDANCE DATA FILTERING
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
  
  
  output$row_count <- renderText({
    
    paste(
      "Number of events:",
      nrow(filtered_data())
    )
    
  })
  
  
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
  
  
  observeEvent(input$reset, {
    
    updateSliderInput(
      session,
      "date",
      value = attendance_dates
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
    
    if (length(input$viz_semester) > 0) {
      data <- data |>
        filter(Semester_Year %in% input$viz_semester)
    }
    
    if (length(input$viz_location) > 0) {
      data <- data |>
        filter(Location %in% input$viz_location)
    }
    
    if (length(input$viz_event_type) > 0) {
      data <- data |>
        filter(Event_Type %in% input$viz_event_type)
    }
    
    if (length(input$viz_genre) > 0) {
      data <- data |>
        filter(Genre %in% input$viz_genre)
    }
    
    if (length(input$viz_instrument) > 0) {
      data <- data |>
        filter(Instrument %in% input$viz_instrument)
    }
    
    if (length(input$viz_day) > 0) {
      data <- data |>
        filter(Day_of_Week %in% input$viz_day)
    }
    
    if (length(input$viz_event_name) > 0) {
      data <- data |>
        filter(Event_Name %in% input$viz_event_name)
    }
    
    data
    
  })
  
  
  # ==========================================================
  # SUMMARIZE EVENTS OVER TIME
  # ==========================================================
  
  viz_summary <- reactive({
    
    data <- viz_data()
    
    req(nrow(data) > 0)
    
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
    
    if (input$viz_metric == "average") {
      
      result <- data |>
        group_by(Period) |>
        summarise(
          Value = if (all(is.na(Count))) {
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
          Value = sum(Count, na.rm = TRUE),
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
  # CREATE ATTENDANCE GRAPH
  # ==========================================================
  
  output$attendance_plot <- renderPlot({
    
    graph_data <- viz_summary()
    
    y_label <- switch(
      input$viz_metric,
      average = "Average Attendance",
      total = "Total Attendance",
      events = "Number of Events"
    )
    
    ggplot(
      graph_data,
      aes(x = Period, y = Value)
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
        title = paste(y_label, "Over Time"),
        subtitle = paste(
          "Grouped by",
          input$viz_period
        ),
        x = "Date",
        y = y_label
      ) +
      
      scale_x_date(
        date_labels = if (input$viz_period == "year") {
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
  
  
  output$viz_n <- renderText({
    
    paste(
      "Matching events:",
      nrow(viz_data())
    )
    
  })
  
  
  # ==========================================================
  # MATCHING EVENTS TABLE
  # FIXED: Uses Time instead of Time2
  # ==========================================================
  
  output$viz_table <- renderDT({
    
    datatable(
      
      viz_data() |>
        select(
          any_of(c(
            "Date",
            "Semester_Year",
            "Time",
            "Location",
            "Event_Name",
            "Count",
            "Event_Type",
            "Genre",
            "Instrument",
            "Day_of_Week"
          ))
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
      value = attendance_dates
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
  
  
  # ==========================================================
  # TAB 3: SOCIAL MEDIA + ATTENDANCE
  # ==========================================================
  
  # Join datasets by matching dates
  social_attendance_data <- reactive({
    
    req(input$social_date_range)
    
    attendance_filtered <- attendance_daily |>
      filter(
        Date >= input$social_date_range[1],
        Date <= input$social_date_range[2]
      )
    
    instagram_filtered <- instagram_daily |>
      filter(
        Date >= input$social_date_range[1],
        Date <= input$social_date_range[2]
      )
    
    attendance_filtered |>
      inner_join(
        instagram_filtered,
        by = "Date"
      ) |>
      arrange(Date)
    
  })
  
  
  # ==========================================================
  # ATTENDANCE OVER TIME
  # ==========================================================
  
  output$attendance_social_plot <- renderPlot({
    
    req(input$attendance_metric)
    
    attendance_filtered <- attendance_daily |>
      filter(
        Date >= input$social_date_range[1],
        Date <= input$social_date_range[2]
      )
    
    metric <- input$attendance_metric
    
    validate(
      need(
        nrow(attendance_filtered) > 0,
        "No attendance data exists in this date range."
      )
    )
    
    ggplot(
      attendance_filtered,
      aes(
        x = Date,
        y = .data[[metric]]
      )
    ) +
      
      geom_line(
        color = "steelblue",
        linewidth = 1
      ) +
      
      geom_point(
        color = "steelblue",
        size = 2
      ) +
      
      labs(
        title = "Concert Attendance Over Time",
        x = "Date",
        y = gsub("_", " ", metric)
      ) +
      
      theme_minimal()
    
  })
  
  
  # ==========================================================
  # INSTAGRAM ENGAGEMENT OVER TIME
  # ==========================================================
  
  output$instagram_social_plot <- renderPlot({
    
    req(input$social_metric)
    
    metric <- input$social_metric
    
    social_data <- instagram_daily |>
      filter(
        Date >= input$social_date_range[1],
        Date <= input$social_date_range[2]
      )
    
    validate(
      need(
        nrow(social_data) > 0,
        "No Instagram data exists in this date range."
      ),
      need(
        metric %in% names(social_data),
        "This Instagram metric is not available."
      )
    )
    
    ggplot(
      social_data,
      aes(
        x = Date,
        y = .data[[metric]]
      )
    ) +
      
      geom_line(
        color = "darkorange",
        linewidth = 1
      ) +
      
      geom_point(
        color = "darkorange",
        size = 2
      ) +
      
      labs(
        title = paste(
          gsub("_", " ", metric),
          "Over Time"
        ),
        x = "Date",
        y = gsub("_", " ", metric)
      ) +
      
      theme_minimal()
    
  })
  
  
  # ==========================================================
  # SOCIAL MEDIA VS. ATTENDANCE SCATTERPLOT
  # ==========================================================
  
  output$social_attendance_scatter <- renderPlot({
    
    combined <- social_attendance_data()
    
    attendance_metric <- input$attendance_metric
    social_metric <- input$social_metric
    
    validate(
      need(
        nrow(combined) > 1,
        "There are not enough matching dates to create this plot."
      )
    )
    
    plot_data <- combined |>
      filter(
        !is.na(.data[[attendance_metric]]),
        !is.na(.data[[social_metric]])
      )
    
    validate(
      need(
        nrow(plot_data) > 1,
        "There are not enough complete observations to create this plot."
      )
    )
    
    ggplot(
      plot_data,
      aes(
        x = .data[[social_metric]],
        y = .data[[attendance_metric]]
      )
    ) +
      
      geom_point(
        color = "purple",
        size = 3,
        alpha = 0.7
      ) +
      
      geom_smooth(
        method = "lm",
        se = TRUE,
        color = "black"
      ) +
      
      labs(
        title = "Social Media Engagement vs. Concert Attendance",
        x = gsub("_", " ", social_metric),
        y = gsub("_", " ", attendance_metric)
      ) +
      
      theme_minimal()
    
  })
  
  
  # ==========================================================
  # CORRELATION
  # ==========================================================
  
  output$social_correlation <- renderText({
    
    combined <- social_attendance_data()
    
    attendance_metric <- input$attendance_metric
    social_metric <- input$social_metric
    
    x <- combined[[social_metric]]
    y <- combined[[attendance_metric]]
    
    valid <- complete.cases(x, y)
    
    x <- x[valid]
    y <- y[valid]
    
    if (
      length(x) < 2 ||
      length(y) < 2 ||
      sd(x) == 0 ||
      sd(y) == 0
    ) {
      return(
        "Not enough matching dates or variation to calculate correlation."
      )
    }
    
    correlation <- cor(x, y)
    
    paste0(
      "Correlation: ",
      round(correlation, 3),
      " | Matching dates: ",
      length(x)
    )
    
  })
  
  
  # ==========================================================
  # SOCIAL MEDIA + ATTENDANCE DATA TABLE
  # ==========================================================
  
  output$social_attendance_table <- renderDT({
    
    combined <- social_attendance_data()
    
    attendance_metric <- input$attendance_metric
    social_metric <- input$social_metric
    
    validate(
      need(
        nrow(combined) > 0,
        "No dates match between the attendance and Instagram datasets."
      )
    )
    
    table_data <- combined |>
      select(
        Date,
        all_of(attendance_metric),
        all_of(social_metric),
        any_of(c(
          "Post_Content_Count",
          "Reel_Content_Count",
          "Story_Content_Count"
        ))
      ) |>
      rename(
        Attendance = all_of(attendance_metric),
        Social_Media_Metric = all_of(social_metric)
      )
    
    names(table_data) <- gsub(
      "_",
      " ",
      names(table_data)
    )
    
    datatable(
      table_data,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        searching = TRUE
      ),
      rownames = FALSE
    )
    
  })
  
}


# ============================================================
# 4. RUN APP
# ============================================================

shinyApp(
  ui = ui,
  server = server
)

