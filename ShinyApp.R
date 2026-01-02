#FINAL

# Load and clean data
health_data_fixed <- read.csv("~/Data Visualization/project/health_data.csv")

library(shiny)
library(bslib)
library(rlang)
library(dplyr)
library(ggplot2)
library(forcats)
library(tidyr)
library(modeest)
library(lubridate)
library(tidytext)
library(plotly)
library(gridExtra)
library(grid)




# Add fitness level categories
data <- health_data_fixed %>%
  mutate(fitnessCategory = cut(fitnessLevel,
                               breaks = c(0, 5, 10, 15, 20, Inf),
                               labels = c("0–5", "5–10", "10–15", "15–20", "20+"),
                               right = FALSE))

activity_summary <- health_data_fixed %>%
  group_by(participantId, activityType) %>%
  summarise(
    user_avg = mean(caloriesBurned, na.rm = TRUE),
    .groups  = "drop"
  ) %>%
  group_by(activityType) %>%
  summarise(
    avg_calories = mean(user_avg, na.rm = TRUE),
    .groups      = "drop"
  )


health_data_fixed$date <- as.Date(health_data_fixed$date)  

my_palette <- c(
  "#a362ea", "#45c6f9", "#157a6e", "#fb7b9f", "#fbbfcf",
  "#6c6c6c", "#f4d35e", "#ee6c4d", "#6a4c93", "#4ecdc4"
)

# Step 1: Get each user's most frequent activity
favorite_activities <- health_data_fixed %>%
  count(participantId, activityType) %>%
  group_by(participantId) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup()

# Step 2: Add gender info
favorite_activities <- favorite_activities %>%
  left_join(health_data_fixed %>% select(participantId, gender) %>% distinct(), by = "participantId")

# Step 3: Count per gender per activity
activity_counts <- favorite_activities %>%
  count(gender, activityType)


# Define UI
ui <- navbarPage(
  title = "Health and Fitness Dashboard",
  
  tabPanel(
    "Duration VS Hydration",
    
    # ← Here we nest a tabsetPanel() with 2 subtabs
    tabsetPanel(
      # ─── Subtab #1: 2D Density ───────────────────────────────────────────────
      tabPanel("2D Density",
               sidebarLayout(
                 sidebarPanel(
                   selectInput("colorScheme", "Choose Color Scheme:",
                               choices = c("Original", "Deuteranomaly", "Protanomaly", "Tritanomaly"),
                               selected = "Original")
                 ),
                 mainPanel(
                   plotOutput("plot12")
                 )
               )
      ),
      # ─── Subtab #2: 2D Histogram ─────────────────────────────────────────────
      tabPanel(
        "2D Histogram",
        sidebarLayout(
          sidebarPanel(
            selectInput(
              inputId  = "activity",
              label    = "Select Activity:",
              choices  = c(
                "Running", "HIIT", "Dancing", "Yoga",
                "Weight Training", "Basketball",
                "Swimming", "Cycling", "Tennis"
              ),
              selected = "Running"
            )
          ),
          mainPanel(
            plotlyOutput("histPlot")
          )
        )
      )
    ) # end tabsetPanel()
  ), # end tabPanel("Duration VS Hydration")
  
  # 2nd tab: 2D Histogram of Blood Pressure by Gender
  tabPanel(
    "BP 2D Histogram",
    titlePanel("2D Histogram of Blood Pressure by Gender"),
    sidebarLayout(
      sidebarPanel(
        selectInput(
          inputId  = "bp_gender",
          label    = "Select Gender:",
          choices  = c("All", "Male", "Female"),
          selected = "All"
        )
      ),
      mainPanel(
        plotOutput("bpPlot", height = "600px")
      )
    )
  ),
  
  
  tabPanel("Participant Improvement",
           fluidPage(
             sidebarLayout(
               sidebarPanel(
                 selectizeInput("user_id", "Select Participant ID(s):",
                                choices = unique(health_data_fixed$participantId),
                                selected = unique(health_data_fixed$participantId)[1],
                                multiple = TRUE),
                 selectInput("feature", "Select Feature:", 
                             choices = c("fitnessLevel", "caloriesBurned")),
                 style = "padding-bottom: 0px; margin-bottom: 0px;"
               ),
               mainPanel(
                 plotOutput("plot11"),
                 style = "margin-top: -20px;"
               )
             )
           )
  ),
  
  # New section: Blood Pressure Analysis by Smoking & Fitness Level
  tabPanel("Blood Pressure and Fitness",
  sidebarLayout(
    sidebarPanel(
      selectInput("pressure_type", "Blood Pressure Measurement:",
                  choices = c("Systolic" = "bloodPressureSystolic",
                              "Diastolic" = "bloodPressureDiastolic")),
      checkboxGroupInput("gender", "Gender:",
                         choices = unique(data$gender),
                         selected = unique(data$gender)),
      checkboxGroupInput("smokingStatus", "Smoking Status:",
                         choices = unique(data$smokingStatus),
                         selected = unique(data$smokingStatus)),
      checkboxGroupInput("healthCondition", "Health Condition:",
                         choices = unique(data$healthCondition),
                         selected = unique(data$healthCondition)),
      sliderInput("age_range", "Age Range:",
                  min = min(data$age, na.rm = TRUE),
                  max = max(data$age, na.rm = TRUE),
                  value = c(min(data$age, na.rm = TRUE), max(data$age, na.rm = TRUE))),
      width = 3
    ),
    mainPanel(
      plotlyOutput("plot20", height = "700px"),
      width = 9
    )
  )),
  
  # New section: Weight and Activity Analysis
  tabPanel("Weight and Activity Analysis",
           sidebarLayout(
             sidebarPanel(
               selectizeInput("participantId", "Select Participant ID(s):",
                              choices = NULL,
                              multiple = TRUE,
                              options = list(placeholder = 'Select one or more participants')),
               dateRangeInput("dateRange", "Select Date Range:",
                              start = min(health_data_fixed$date, na.rm = TRUE),
                              end = max(health_data_fixed$date, na.rm = TRUE))
             ),
             mainPanel(
               plotOutput("weightPlot")  
             )
           )
  ),
  
  # New Main Tab
  tabPanel("Detailed Analysis",
           tabsetPanel(
             tabPanel("Gender",
                      fluidRow(
                        column(4, wellPanel(plotOutput("intensitySummaryPlot"))),
                        column(4, wellPanel(plotOutput("plot3"))),
                        column(4, wellPanel(plotOutput("plot7"))),
                        column(6, wellPanel(plotOutput("plot16"))),
                        column(6, wellPanel(plotOutput("plot17")))
                      )
             ),
             tabPanel("Age Group",
                      fluidRow(
                        column(4, wellPanel(plotOutput("plot4"))),
                        column(4, wellPanel(plotOutput("plot9"))),
                        column(4, wellPanel(plotOutput("plot5"))),
                      )
             ),
             tabPanel("Workout Intensity",
                      fluidRow(
                        column(4, wellPanel(plotOutput("plot13"))),
                        column(4, wellPanel(plotOutput("plot14"))),
                        column(4, wellPanel(plotOutput("plot19"))),
                      )
             ),
             tabPanel("Other Plots",
                      fluidRow(
                        column(6, wellPanel(plotOutput("plot8"))),
                        column(6, wellPanel(plotOutput("plot6"))),
                        column(6, wellPanel(plotOutput("plot10"))),
                      )
             ),
             tabPanel(
               "Color-blind Plots",
               tabsetPanel(
                 tabPanel("Avg Calories Burned",
                   titlePanel("Avg Calories Burned per User by Activity"),
                   sidebarLayout(
                     sidebarPanel(
                       selectInput(
                         inputId  = "colorScheme",
                         label    = "Choose Color Scheme:",
                         choices  = c("Original", "Deuteranomaly", "Protanomaly", "Tritanomaly"),
                         selected = "Original"
                       )
                     ),
                     mainPanel(
                       plotOutput("caloriesPlot")
                     )
                   )
                 ),
                 
                 # Second nested subtab
                 tabPanel("Frequent Activities",
                          titlePanel("Most Frequent Activity per User (by Gender)"),
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("colorScheme", "Choose Color Scheme:",
                                          choices = c("Original", "Deuteranomaly", "Protanomaly", "Tritanomaly"),
                                          selected = "Original")
                            ),
                            mainPanel(
                              plotOutput("plot2")
                            )
                          )
                 )
               )  # end tabsetPanel
             )    # end tabPanel("Color-blind Plots")
           )
  )
  
)


# Define Server
server <- function(input, output, session) {
  
  #histPlot
  output$histPlot <- renderPlotly({
    # Filter the data based on selected activity
    filtered_data <- data %>% filter(activityType == input$activity)
    
    # Create the ggplot
    p <- ggplot(filtered_data, aes(x = hydrationLevel, y = durationMinutes)) +
      geom_bin2d(bins = 20.5, alpha = 0.77) +
      scale_fill_gradient(low = "#C0BDFF", high = "#9E0000") +
      labs(title = paste("2D Histogram of Duration vs Hydration Level for", input$activity), 
           x = "Hydration Level", 
           y = "Duration (Minutes)", 
           fill = "Count") +
      theme_minimal()
    
    # Convert the ggplot to an interactive plotly plot
    ggplotly(p)
  })
  
  
  #bpPlot
  output$bpPlot <- renderPlot({
    sel_code <- switch(
      input$bp_gender,
      "Male"   = "M",
      "Female" = "F",
      "All"    = "All"   # leave “All” as-is
    )
    
    if (sel_code == "All") {filtered_data <- data} 
    else {filtered_data <- subset(data, gender == sel_code)}
    
    # Ensure numeric
    filtered_data$bloodPressureSystolic <- as.numeric(filtered_data$bloodPressureSystolic)
    filtered_data$bloodPressureDiastolic <- as.numeric(filtered_data$bloodPressureDiastolic)
    
    # Main 2D histogram plot
    main_plot <- ggplot(filtered_data, aes(x = bloodPressureSystolic, y = bloodPressureDiastolic)) +
      geom_bin2d(bins = 30, alpha = 0.7) +
      labs(title = paste("2D Histogram:", input$bp_gender),
           x = "Systolic Blood Pressure",
           y = "Diastolic Blood Pressure") +
      scale_fill_gradient(low = "#d6bdff", high = "#6a4c93") +
      theme_minimal() +
      theme(legend.position = "right")
    
    # Marginal density plot (x-axis)
    marginal_x <- ggplot(filtered_data, aes(x = bloodPressureSystolic)) +
      geom_density(fill = "#3c0070", alpha = 0.7, adjust = 1.5) +
      labs(x = NULL, y = NULL) +
      theme_minimal() +
      theme(axis.text.x = element_blank(),
            axis.ticks.x = element_blank())
    
    # Marginal histogram (y-axis)
    marginal_y <- ggplot(filtered_data, aes(x = bloodPressureDiastolic)) +
      geom_histogram(bins = 30, fill = "#3c0070", color = "black", alpha = 0.7) +
      coord_flip() +
      labs(x = NULL, y = NULL) +
      theme_minimal() +
      theme(axis.text.y = element_blank(),
            axis.ticks.y = element_blank())
    
    # Combine using grid.arrange
    grid.arrange(
      marginal_x,             # top-left
      nullGrob(),             # top-right (empty)
      main_plot,              # bottom-left
      marginal_y,             # bottom-right
      ncol         = 2,
      nrow         = 2,
      widths       = c(4, 1.5),
      heights      = c(1.5, 4),
      layout_matrix = rbind(c(1, 2),
                            c(3, 4))
    )
  })


  # Plot 11
  output$plot11 <- renderPlot({
    req(input$user_id, input$feature)
    
    user_monthly_avg <- health_data_fixed %>%
      mutate(date = as.Date(date),
             year_month = lubridate::floor_date(date, "month")) %>%
      filter(participantId %in% input$user_id) %>%
      group_by(participantId, year_month) %>%
      summarise(monthly_avg = mean(.data[[input$feature]], na.rm = TRUE), .groups = "drop")
    
    # Recycle palette if fewer than users selected
    selected_users <- sort(unique(user_monthly_avg$participantId))
    color_map <- setNames(my_palette[1:length(selected_users)], selected_users)
    
    ggplot(user_monthly_avg, aes(x = year_month, y = monthly_avg, color = factor(participantId))) +
      geom_line(linewidth = 1) +
      geom_point(size = 1.5) +
      scale_color_manual(values = color_map) +
      labs(
        title = paste("Monthly Avg", input$feature, "by Participant"),
        x = "Month", y = paste("Avg", input$feature),
        color = "Participant ID"
      ) +
      theme_minimal(base_size = 13)
  })
  

  #plot 12
  output$plot12 <- renderPlot({
    # Filter for HIIT activity
    hiit_data <- data %>% filter(activityType == "HIIT")
    
    # Define color palettes
    colors_density <- switch(input$colorScheme,
                             "Original" = c("#e3d2ff", "#d6bdff", "#c9a9ff", "#ba91ff", 
                                            "#ac7bff", "#9b60ff", "#8033ff", "#7420ff", 
                                            "#4a00c6", "#370092"),
                             "Deuteranomaly" = c("#DBD3FE", "#BEC3FC", "#A0B4FA", "#7AA4F8", 
                                                 "#5095F5", "#0084E5", "#006CB5", "#0064A6", 
                                                 "#004775", "#003557"),
                             "Protanomaly" = c("#CFD7FF", "#B7C5FF", "#9EB4FF", "#7FA1FF", 
                                               "#5F91FF", "#247EFF", "#0066D2", "#005EC2", 
                                               "#004289", "#003166"),
                             "Tritanomaly" = c("#DDD5E6", "#CCC4D3", "#BBB4C2", "#A7A2AF", 
                                               "#93939E", "#7B828D", "#4E6E77", "#336971", 
                                               "#004C51", "#00383C"))
    
    # Plot using 2D density contours with filled areas
    ggplot(hiit_data, aes(x = hydrationLevel, y = durationMinutes)) +
      geom_density_2d_filled(contour_var = "density", alpha = 0.77) + 
      scale_fill_manual(values = colors_density) + 
      labs(title = "2D Density of Duration vs Hydration Level (HIIT)", 
           x = "Hydration Level", 
           y = "Duration (Minutes)", 
           fill = "Density") +
      theme_minimal()
  })



  #plot 13
  output$plot13 <- renderPlot({
    # Summarize the data: calculate mean and standard deviation for each variable grouped by intensity
    summary_df <- health_data_fixed %>%
      pivot_longer(cols = c(caloriesBurned, hoursSleep, stressLevel),
                   names_to = "variable", values_to = "value") %>%
      group_by(intensity, variable) %>%
      summarise(
        mean = mean(value, na.rm = TRUE),
        sd = sd(value, na.rm = TRUE),
        .groups = 'drop'
      )
    
    # Custom colors matching your existing plot
    custom_colors <- c(
      "caloriesBurned" = "#440154FF",  # Deep purple
      "hoursSleep" = "#29B4F2",        # Bright blue
      "stressLevel" = "#BC6ACC"        # Pinkish purple
    )
    
    # Generate bar chart with error bars
    ggplot(summary_df, aes(x = intensity, y = mean, fill = variable)) +
      geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
      geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                    width = 0.25,
                    position = position_dodge(width = 0.9)) +
      scale_fill_manual(
        values = custom_colors,
        labels = c("Calories Burned", "Sleep Hours", "Stress Level")
      ) +
      labs(
        title = "Average Calories Burned, Stress Level, and Sleep Hours by Workout Intensity",
        x = "Workout Intensity",
        y = "Average Value",
        fill = "Variable"
      ) +
      theme_minimal(base_size = 14)
  })


  #plot 14
  output$plot14 <- renderPlot({
    ggplot(data, aes(x = factor(intensity), y = fitnessLevel, fill = factor(intensity))) +
      geom_boxplot() +
      labs(title = "Fitness Level by Workout Intensity", x = "Workout Intensity", y = "Fitness Level") +
      theme_minimal() +
      scale_fill_manual(values = c("#45c6f9", "#a362ea", "#6a4c93"))
  })


  
  
  # Plot 16: BMI Violin & Boxplot
  output$plot16 <- renderPlot({
    ggplot(health_data_fixed, aes(x = gender, y = bmi, fill = gender)) +
      geom_violin(alpha = 0.7) +
      geom_boxplot(width = 0.1, outlier.shape = NA) +
      labs(title = "BMI Distribution by Gender", x = "Gender", y = "BMI") +
      scale_fill_manual(values = c("F" = "#a362ea", "M" = "#45c6f9")) +
      theme_minimal()
  })
  
  
  
  
  # Plot 17: Systolic BP Density by Gender
  output$plot17 <- renderPlot({
    ggplot(health_data_fixed, aes(x = bloodPressureSystolic, fill = gender)) +
      geom_density(alpha = 0.7) +
      facet_wrap(~gender) +
      labs(
        title = "Density Plot of Systolic Blood Pressure by Gender",
        x = "Systolic Blood Pressure",
        y = "Density"
      ) +
      scale_fill_manual(values = c("F" = "#a362ea", "M" = "#45c6f9")) +
      theme_minimal()
  })
  
  
  #plot 19
  output$plot19 <- renderPlot({
    ggplot(data, aes(x = age, y = avgHeartRate, color = intensity)) +
      geom_point(alpha = 0.7) +
      scale_color_manual(values = c("#157a6e", "#45c6f9", "#a362ea")) +
      labs(title = "Avg Heart Rate vs Age by Intensity", x = "Age", y = "Average Heart Rate") +
      theme_minimal()
  })

  
  #plot 20 Blood Pressure Analysis by Smoking and Fitness level
  filtered_data <- reactive({
    data %>%
      filter(gender %in% input$gender,
             smokingStatus %in% input$smokingStatus,
             healthCondition %in% input$healthCondition,
             age >= input$age_range[1],
             age <= input$age_range[2])
  })

  output$plot20 <- renderPlotly({
    req(nrow(filtered_data()) > 0)
    
    p <- ggplot(filtered_data(), 
                aes(x = smokingStatus, 
                    y = get(input$pressure_type),
                    fill = gender,
                    text = paste("Smoking:", smokingStatus, "<br>",
                                 "Gender:", gender))) +
      geom_boxplot(outlier.shape = NA) +
      facet_grid(healthCondition ~ ., scales = "free_y") +
      scale_fill_manual(values = my_palette[1:length(unique(data$gender))], 
                        name = "Gender") +
      labs(title = paste(ifelse(input$pressure_type == "bloodPressureSystolic", 
                                "Systolic", "Diastolic"),
                         "Blood Pressure Distribution"),
           x = "Smoking Status",
           y = "Blood Pressure (mmHg)") +
      theme_minimal(base_size = 14) +
      theme(legend.position = "right",
            strip.text = element_text(face = "bold", size = 12),
            axis.text.x = element_text(angle = 0, hjust = 0.5),
            panel.spacing = unit(1, "lines"))
    
    ggplotly(p, tooltip = "text") %>%
      layout(height = 700,
             margin = list(l = 100, r = 50, b = 100, t = 70),
             boxmode = "group")
  })
  
  
  
  #plot 21
  health_data_fixed$date <- as.Date(health_data_fixed$date)
  
  
  observe({
    updateSelectizeInput(session, "participantId",
                         choices = unique(health_data_fixed$participantId),
                         selected = NULL)
  })
  
  # Weight over time plot
  # Set default participant list when UI loads
  observe({
    updateSelectizeInput(session, "participantId",
                         choices = unique(health_data_fixed$participantId),
                         selected = 1)
  })
  
  # Weight over time plot
  output$weightPlot <- renderPlot({
    req(input$participantId, input$dateRange)
    
    filtered_data <- health_data_fixed %>%
      filter(participantId %in% input$participantId) %>%
      filter(date >= input$dateRange[1] & date <= input$dateRange[2]) %>%
      arrange(participantId, date) %>%
      filter(is.finite(weightKg) & is.finite(date))
    
    req(nrow(filtered_data) > 0)
    
    # Assign colors using your palette
    unique_ids <- sort(unique(filtered_data$participantId))
    color_map <- setNames(my_palette[1:length(unique_ids)], unique_ids)
    
    ggplot(filtered_data, aes(x = date, y = weightKg, color = factor(participantId))) +
      geom_line(linewidth = 1) +
      geom_point(size = 1) +
      scale_color_manual(values = color_map) +
      labs(
        title = "Weight Changes Over Time",
        x = "Date",
        y = "Weight (kg)",
        color = "Participant ID"
      ) +
      theme_minimal(base_size = 13)
  })
  
  
  
 
    # Plot 2
  output$plot2 <- renderPlot({
    gender_colors <- switch(input$colorScheme,
                            "Original" = c("#a362ea", "#45C6F9"),
                            "Deuteranomaly" = c("#3683DD", "#9EB5FF"),
                            "Protanomaly" = c("#257DFF", "#A8B5EE"),
                            "Tritanomaly" = c("#8B7E87", "#29CADB"))
    
    ggplot(activity_counts, aes(x = activityType, y = n, fill = gender)) +
      geom_col(position = "dodge") +
      coord_flip() +
      scale_fill_manual(values = gender_colors) +  # Apply selected gender colors
      labs(
        title = "Most Frequent Activity per User (by Gender)",
        subtitle = "Each user contributes only their most commonly performed activity",
        x = "Activity Type", y = "Number of Users",
        fill = "Gender"
      ) +
      theme_minimal(base_size = 13)
  })
    
    
  
  # Plot 3
  output$plot3 <- renderPlot({
    my_palette <- c("F" = "#a362ea", "M" = "#45c6f9")
    user_avg <- health_data_fixed %>%
      group_by(participantId, gender) %>%
      summarise(
        bmi = mean(bmi, na.rm = TRUE),
        weightKg = mean(weightKg, na.rm = TRUE),
        heightCm = mean(heightCm, na.rm = TRUE),
        .groups = "drop"
      )

    user_avg %>%
      pivot_longer(cols = c(bmi, weightKg, heightCm), names_to = "Metric", values_to = "Value") %>%
      ggplot(aes(x = Value, fill = gender)) +
      geom_density(alpha = 0.4) +
      facet_grid(gender ~ Metric, scales = "free") +
      scale_fill_manual(values = my_palette) +
      labs(
        title = "User-Level Averages of BMI, Height, and Weight by Gender",
        subtitle = "Each user contributes their average value over the month",
        x = "", y = "Density",
        fill = "Gender"
      ) +
      theme_minimal(base_size = 13)
  })

  #plot4
  output$plot4 <- renderPlot({
    # Step 1: Get most frequent activity per user
    top_activities <- health_data_fixed %>%
      count(participantId, activityType) %>%
      group_by(participantId) %>%
      slice_max(n, n = 1, with_ties = FALSE) %>%
      ungroup()

    # Step 2: Join age and create age groups
    top_activities <- top_activities %>%
      left_join(
        health_data_fixed %>% select(participantId, age) %>% distinct(),
        by = "participantId"
      ) %>%
      mutate(ageGroup = cut(age,
                            breaks = c(17, 24, 34, 44, 54, 64, Inf),
                            labels = c("18–24", "25–34", "35–44", "45–54", "55–64", "65+")))

    # Step 3: Count and create custom reordered factor
    plot_data <- top_activities %>%
      count(ageGroup, activityType) %>%
      group_by(ageGroup) %>%
      mutate(activityType_reordered = factor(activityType, levels = activityType[order(n)])) %>%
      ungroup()

    # Step 4: Create a new variable that combines age group and activity
    plot_data <- plot_data %>%
      mutate(activity_facet = paste(ageGroup, activityType_reordered, sep = "_"))

    # Step 5: Plot
    ggplot(plot_data, aes(x = reorder(activity_facet, n), y = n)) +
      geom_col(fill = "#6a4c93") +  # Set a single fill color
      facet_wrap(~ ageGroup, scales = "free_y") +
      coord_flip() +
      scale_x_discrete(labels = function(x) sub(".*?_", "", x)) +  # Clean up labels
      labs(
        title = "Most Frequent Activities by Age Group",
        subtitle = "Each user contributes only their most commonly performed activity",
        x = "Activity Type",
        y = "Number of Users"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        axis.text.x = element_text(size = 10),
        axis.text.y = element_text(size = 7),
        strip.text = element_text(face = "bold"),
        panel.grid.major.y = element_blank()
      )

    })






  # Plot 5: User Count per Age Group
  output$plot5 <- renderPlot({
    user_age <- health_data_fixed %>%
      select(participantId, age) %>%
      distinct() %>%
      mutate(ageGroup = cut(age,
                            breaks = c(17, 24, 34, 44, 54, 64, Inf),
                            labels = c("18–24", "25–34", "35–44", "45–54", "55–64", "65+")))

    ggplot(user_age, aes(x = ageGroup)) +
      geom_bar(fill = "#4ecdc4", color = "white") +
      labs(
        title = "User Count per Age Group",
        x = "Age Group",
        y = "Number of Users"
      ) +
      theme_minimal(base_size = 13)
  })

  # Plot 6

  output$plot6 <- renderPlot({
    my_palette <- c(
      "hoursSleep"     = "#ee6c4d",
      "caloriesBurned" = "#4ecdc4"
    )

    health_data_fixed %>%
      select(hoursSleep, caloriesBurned) %>%
      pivot_longer(cols = everything(), names_to = "Metric", values_to = "Value") %>%
      ggplot(aes(x = Value, fill = Metric)) +
      geom_histogram(bins = 30, color = "white", alpha = 0.9) +
      facet_wrap(~ Metric, scales = "free") +
      scale_fill_manual(values = my_palette) +
      labs(
        title = "Distributions of Sleep and Calories Burned",
        x = "", y = "Count",
        fill = NULL
      ) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "none")
  })



  # Plot 7
  output$plot7 <- renderPlot({
    gender_colors <- c("F" = "#a362ea", "M" = "#45c6f9")
    min_max_vals <- health_data_fixed %>%
      group_by(gender) %>%
      summarise(
        min_val = min(caloriesBurned, na.rm = TRUE),
        max_val = max(caloriesBurned, na.rm = TRUE),
        .groups = "drop"
      )

    ggplot(health_data_fixed, aes(x = caloriesBurned, fill = gender)) +
      geom_density(position = "identity", alpha = 0.5, color = "black") +
      geom_vline(data = min_max_vals, aes(xintercept = min_val, color = gender), linetype = "dotted", linewidth = 1) +
      geom_vline(data = min_max_vals, aes(xintercept = max_val, color = gender), linetype = "dashed", linewidth = 1) +
      geom_text(data = min_max_vals, aes(x = max_val, y = 0.02, label = paste0("Max: ", max_val), color = gender),
                angle = 90, vjust = -0.5, hjust = 0, size = 3.5) +
      scale_fill_manual(values = gender_colors) +
      scale_color_manual(values = gender_colors) +
      labs(
        title = "Calories Burned Distribution by Gender",
        subtitle = "Dashed = max, Dotted = min per gender",
        x = "Calories Burned", y = "Density",
        fill = "Gender", color = "Gender"
      ) +
      theme_minimal()
  })


  # Plot 8
  output$plot8 <- renderPlot({
    user_bp <- health_data_fixed %>%
      group_by(participantId) %>%
      summarise(
        avgSystolic = mean(bloodPressureSystolic, na.rm = TRUE),
        avgDiastolic = mean(bloodPressureDiastolic, na.rm = TRUE),
        .groups = "drop"
      )

    ggplot(user_bp, aes(x = avgSystolic, y = avgDiastolic)) +
      geom_point(color = "#a362ea", alpha = 0.6, size = 2) +
      geom_smooth(method = "lm", se = FALSE, color = "darkgray", linetype = "dashed", formula = y ~ x) +
      labs(
        title = "Systolic vs. Diastolic Blood Pressure (Per User Average)",
        x = "Average Systolic Pressure (mmHg)",
        y = "Average Diastolic Pressure (mmHg)"
      ) +
      theme_minimal(base_size = 13)
  })




  # Plot 9: Distribution of Blood Pressure by Age Group
  output$plot9 <- renderPlot({
    user_bp <- health_data_fixed %>%
      group_by(participantId) %>%
      summarise(
        avgSystolic = mean(bloodPressureSystolic, na.rm = TRUE),
        avgDiastolic = mean(bloodPressureDiastolic, na.rm = TRUE),
        age = first(age),
        .groups = "drop"
      ) %>%
      mutate(ageGroup = cut(age,
                            breaks = c(17, 24, 34, 44, 54, 64, Inf),
                            labels = c("18–24", "25–34", "35–44", "45–54", "55–64", "65+"))) %>%
      pivot_longer(cols = c(avgSystolic, avgDiastolic), names_to = "BP_Type", values_to = "Value")

    ggplot(user_bp, aes(x = ageGroup, y = Value)) +
      geom_violin(fill = "#a362ea", alpha = 0.7, color = "white", trim = FALSE) +
      facet_wrap(~ BP_Type, scales = "free_y") +
      labs(
        title = "Distribution of Blood Pressure by Age Group",
        subtitle = "Each violin shows per-user average values across groups",
        x = "Age Group",
        y = "Blood Pressure (mmHg)"
      ) +
      theme_minimal(base_size = 13)
  })



  # Plot 10
  output$plot10 <- renderPlot({
    user_hr_cal <- health_data_fixed %>%
      group_by(participantId) %>%
      summarise(
        avgHeartRate = mean(avgHeartRate, na.rm = TRUE),
        avgCalories = mean(caloriesBurned, na.rm = TRUE),
        .groups = "drop"
      )

    ggplot(user_hr_cal, aes(x = avgHeartRate, y = avgCalories)) +
      geom_point(color = "#157a6e", alpha = 0.6, size = 2) +
      geom_smooth(method = "lm", se = FALSE, linetype = "dashed", color = "#fb7b9f", formula = y ~ x) +
      labs(
        title = "Heart Rate vs. Calories Burned (Per User Average)",
        subtitle = "Dashed line shows linear trend",
        x = "Average Heart Rate (bpm)",
        y = "Average Calories Burned"
      ) +
      theme_minimal(base_size = 13)
  })
  
  #intensity summary plot
  output$intensitySummaryPlot <- renderPlot({
    # Step 1: Bin duration
    health_fitness_dataset_cleaned2 <- health_data_fixed %>%
      mutate(duration_bin = cut(durationMinutes,
                                breaks = seq(0, max(durationMinutes, na.rm = TRUE), by = 10),
                                include.lowest = TRUE,
                                right = FALSE,
                                labels = paste(seq(0, max(durationMinutes, na.rm = TRUE) - 10, by = 10),
                                               seq(10, max(durationMinutes, na.rm = TRUE), by = 10),
                                               sep = "-")))
    
    # Step 2: Summarize mean and SE
    summary_df <- health_fitness_dataset_cleaned2 %>%
      group_by(duration_bin, gender) %>%
      summarise(
        mean_hr = mean(avgHeartRate, na.rm = TRUE),
        se_hr = sd(avgHeartRate, na.rm = TRUE) / sqrt(n()),
        .groups = "drop"
      ) %>%
      mutate(midpoint = as.numeric(gsub("-.*", "", as.character(duration_bin))) + 5)
    
    # Step 3: Plot
    ggplot(summary_df, aes(x = midpoint, y = mean_hr, color = gender, fill = gender)) +
      geom_line(linewidth = 1) +
      geom_ribbon(aes(ymin = mean_hr - se_hr, ymax = mean_hr + se_hr), alpha = 0.2, color = NA) +
      scale_color_manual(values = c("F" = "#9b59b6", "M" = "#3498db")) +   # Purple and Blue
      scale_fill_manual(values = c("F" = "#9b59b6", "M" = "#3498db")) +    # Same for ribbon fill
      labs(
        title = "Average Heart Rate by Activity Duration and Gender",
        subtitle = "Shaded Area Shows ± Standard Error",
        x = "Duration (minutes)",
        y = "Average Heart Rate (bpm)",
        color = "Gender", fill = "Gender"
      ) +
      theme_minimal() +
      theme(plot.title = element_text(face = "bold", size = 14))
  })
  
  #calories plot
  output$caloriesPlot <- renderPlot({
    # pick a single fill color based on user selection
    fill_color <- switch(
      input$colorScheme,
      "Original"      = "#a362ea",
      "Deuteranomaly" = "#3683DD",
      "Protanomaly"   = "#257DFF",
      "Tritanomaly"   = "#8B7E87"
    )
    
    ggplot(activity_summary, 
           aes(
             x    = reorder(activityType, avg_calories),
             y    = avg_calories
           )) +
      geom_col(fill = fill_color) +
      geom_text(
        aes(label = round(avg_calories, 1)),
        hjust = -0.1,
        size  = 4
      ) +
      coord_flip() +
      labs(
        title    = "Avg Calories Burned per User by Activity",
        subtitle = "Fair comparison across users by averaging within user first",
        x        = "Activity Type",
        y        = "Avg Calories Burned"
      ) +
      theme_minimal(base_size = 13) +
      # give a little headroom so labels don't get cut off
      expand_limits(y = max(activity_summary$avg_calories) * 1.1)
  })
  

}

# Run App
shinyApp(ui = ui, server = server)

