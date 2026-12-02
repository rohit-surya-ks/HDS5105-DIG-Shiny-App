
# Load required libraries
library(shiny)
library(shinydashboard)
library(ggplot2)
library(DT)

# Load data preparation function
source("prepare_data.R")

# Import the DIG dataset
dig_raw <- read.csv("data/DIG-1.csv")

# Prepare clinical variables
dig_data <- prepare_dig_data(dig_raw)

# Dashboard user interface
ui <- dashboardPage(
  
  skin = "blue",
  
  # Dashboard header
  dashboardHeader(
    title = "DIG Trial Dashboard",
    titleWidth = 280
  ),
  
  # Sidebar navigation
  dashboardSidebar(
    width = 280,
    
    sidebarMenu(
      id = "navigation",
      
      menuItem("Overview",
               tabName = "overview",
               icon = icon("home")),
      
      menuItem("Demographics",
               tabName = "demographics",
               icon = icon("users")),
      
      menuItem("Clinical Characteristics",
               tabName = "clinical",
               icon = icon("heartbeat")),
      
      menuItem("Treatment Comparison",
               tabName = "treatment",
               icon = icon("balance-scale")),
      
      menuItem("Clinical Outcomes",
               tabName = "outcomes",
               icon = icon("chart-line")),
      
      menuItem("Data Explorer",
               tabName = "explorer",
               icon = icon("table"))
    ),
    # Interactive patient filters
    div(
      style = "padding: 15px; color: white;",
      
      h4("Patient Filters"),
      
      selectInput(
        inputId = "filter_treatment",
        label = "Treatment Group",
        choices = c("All", "Placebo", "Digoxin"),
        selected = "All"
      ),
      
      selectInput(
        inputId = "filter_sex",
        label = "Sex",
        choices = c("All", "Male", "Female"),
        selected = "All"
      ),
      
      sliderInput(
        inputId = "filter_age",
        label = "Age Range (Years)",
        min = 21,
        max = 90,
        value = c(21, 90),
        step = 1
      ),
      
      div(
        style = "text-align: center;",
        actionButton(
          inputId = "reset_filters",
          label = "Reset Filters",
          icon = icon("refresh"),
          width = "120px"
        )
      )
    )
  ),
  
  # Dashboard content
  dashboardBody(
    
    # Load custom dashboard styling
    tags$head(
      tags$link(
        rel = "stylesheet",
        type = "text/css",
        href = "custom.css"
      )
    ),
    
    
    tabItems(
      
      # Overview tab
      
      # Overview tab
      tabItem(
        tabName = "overview",
        h2("DIG Trial Overview"),
        
        # First row of summary cards
        fluidRow(
          valueBoxOutput("total_patients", width = 4),
          valueBoxOutput("mean_age", width = 4),
          valueBoxOutput("digoxin_patients", width = 4)
        ),
        
        # Second row of summary cards
        fluidRow(
          valueBoxOutput("placebo_patients", width = 4),
          valueBoxOutput("hospitalized_patients", width = 4),
          valueBoxOutput("deceased_patients", width = 4)
        ),
        
        # Introduction to the DIG trial
        fluidRow(
          box(
            title = "About the DIG Trial",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            
            p("Digitalis Investigation Group (DIG) Trial"),
            
            p("This dashboard provides an interactive exploration
        of patient demographics, clinical characteristics,
        treatment groups and clinical outcomes."),
            
            p("Use the sidebar navigation to explore the
        different sections of the dashboard.")
          )
        )
      ),
      
      
      # Demographics tab
      tabItem(
        tabName = "demographics",
        
        h2("Patient Demographics"),
        
        p("Explore the demographic characteristics of
    patients enrolled in the DIG trial."),
        
        # First row of demographic plots
        fluidRow(
          
          box(
            title = "Age Distribution",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            plotOutput("age_distribution", height = "300px")
          ),
          
          box(
            title = "Sex Distribution",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            plotOutput("sex_distribution", height = "300px")
          )
        ),
        
        # Second row of demographic plots
        fluidRow(
          
          box(
            title = "Race Distribution",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            plotOutput("race_distribution", height = "300px")
          ),
          
          box(
            title = "Age Distribution by Sex",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            plotOutput("age_by_sex", height = "300px")
          )
        )
      ),
      
      
      # Clinical characteristics tab
      tabItem(
        tabName = "clinical",
        
        h2("Clinical Characteristics"),
        
        p("Explore baseline clinical measurements of
    patients enrolled in the DIG trial."),
        
        
        fluidRow(
          
          box(
            title = "Ejection Fraction Distribution",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            plotOutput("ef_distribution", height = "300px")
          ),
          
          box(
            title = "Systolic Blood Pressure by Treatment",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            plotOutput("bp_by_treatment", height = "300px")
          )
        ),
        
        fluidRow(
          
          box(
            title = "Heart Rate Distribution",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            plotOutput("heart_rate_distribution", height = "300px")
          ),
          
          box(
            title = "Age versus Ejection Fraction",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            plotOutput("age_vs_ef", height = "300px")
          )
        )
      ),
      
      # Treatment comparison tab
      tabItem(
        tabName = "treatment",
        
        h2("Treatment Arm Comparison"),
        
        p("Evaluate baseline balance and clinical metrics across the Digoxin and Placebo study arms."),
        
        fluidRow(
          
          box(
            title = "Sample Size by Study Arm",
            width = 6,
            status = "info",
            solidHeader = TRUE,
            collapsible = TRUE,
            plotOutput("treatment_distribution", height = "320px")
          ),
          
          box(
            title = "Patient Age Across Study Arms",
            width = 6,
            status = "info",
            solidHeader = TRUE,
            collapsible = TRUE,
            plotOutput("age_by_treatment", height = "320px")
          )
        ),
        
        fluidRow(
          
          box(
            title = "Baseline Ejection Fraction by Arm",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            plotOutput("ef_by_treatment", height = "320px")
          ),
          
          box(
            title = "Baseline Summary Statistics",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            tableOutput("treatment_summary")
          )
        )
      ),
      
      # Clinical outcomes tab
      tabItem(
        tabName = "outcomes",
        
        h2("Clinical Outcomes"),
        
        h3("Hospitalization Outcomes"),
        
        fluidRow(
          valueBoxOutput("hosp_total", width = 4),
          valueBoxOutput("hosp_rate", width = 4),
          valueBoxOutput("hosp_none", width = 4)
        ),
        
        fluidRow(
          box(
            title = "Hospitalization by Treatment",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("hosp_by_treatment")
          ),
          
          box(
            title = "Hospitalization Frequency",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("hosp_distribution")
          )
        ),
        
        fluidRow(
          box(
            title = "Hospitalization Summary Statistics",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            tableOutput("hosp_summary")
          )
        ),
        h3("Mortality Outcomes"),
        
        fluidRow(
          valueBoxOutput("mort_total", width = 4),
          valueBoxOutput("mort_rate", width = 4),
          valueBoxOutput("mort_alive", width = 4)
        ),
        
        fluidRow(
          box(
            title = "Mortality by Treatment",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("mort_by_treatment")
          ),
          
          box(
            title = "Primary Endpoint by Treatment",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("endpoint_by_treatment")
          )
        ),
        
        fluidRow(
          box(
            title = "Clinical Outcome Summary Statistics",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            tableOutput("outcome_summary")
          )
        )
      ),
      
      
      # Data explorer tab
      tabItem(
        tabName = "explorer",
        
        h2("Interactive Data Explorer"),
        
        p("Explore patient demographics, clinical measurements
          and outcomes using the interactive table below."),
        
        fluidRow(
          box(
            title = "Filtered Patient Records",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            
            textOutput("explorer_count"),
            
            br(),
            
            p("Use the search box, column filters and sidebar
              filters to explore the dataset."),
            
            DT::DTOutput("patient_table")
          )
        )
      )
    )
  )
)


# Server logic

# Server logic
server <- function(input, output, session) {
  # Reactive patient filtering
  filtered_data <- reactive({
    
    data <- dig_data
    
    # Filter by treatment group
    if (input$filter_treatment != "All") {
      data <- subset(
        data,
        Treatment == input$filter_treatment
      )
    }
    
    # Filter by sex
    if (input$filter_sex != "All") {
      data <- subset(
        data,
        Sex == input$filter_sex
      )
    }
    
    # Filter by age range
    data <- subset(
      data,
      Age >= input$filter_age[1] &
        Age <= input$filter_age[2]
    )
    
    return(data)
  })
  # Reset all patient filters
  observeEvent(input$reset_filters, {
    
    updateSelectInput(
      session,
      "filter_treatment",
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "filter_sex",
      selected = "All"
    )
    
    updateSliderInput(
      session,
      "filter_age",
      value = c(21, 90)
    )
    
  })
  
  # Interactive data explorer
  
  # Display the number of patients matching sidebar filters
  output$explorer_count <- renderText({
    
    paste(
      "Patients matching sidebar filters:",
      format(nrow(filtered_data()), big.mark = ","),
      "out of",
      format(nrow(dig_data), big.mark = ",")
    )
    
  })
  
  # Interactive patient data table
  output$patient_table <- DT::renderDT({
    
    # Use the existing reactive dataset
    data <- filtered_data()
    
    validate(
      need(
        nrow(data) > 0,
        "No patients match the selected filters."
      )
    )
    
    # Select and label relevant clinical variables
    explorer_data <- data.frame(
      
      "Treatment Group" = data$Treatment,
      
      "Age (Years)" = data$Age,
      
      "Sex" = data$Sex,
      
      "Race" = data$Race,
      
      "Ejection Fraction (%)" =
        round(data$Ejection_Fraction, 2),
      
      "BMI (kg/m2)" =
        round(data$Body_Mass_Index, 2),
      
      "Systolic BP (mmHg)" =
        data$Systolic_BP,
      
      "Diastolic BP (mmHg)" =
        data$Diastolic_BP,
      
      "Heart Rate (bpm)" =
        data$Heart_Rate,
      
      "Hospitalization" = factor(
        data$Hospitalization,
        levels = c(0, 1),
        labels = c("No", "Yes")
      ),
      
      "Mortality Status" =
        data$Mortality,
      
      "Primary Endpoint" = factor(
        data$Primary_Endpoint,
        levels = c(0, 1),
        labels = c("No", "Yes")
      ),
      
      check.names = FALSE
    )
    
    # Generate the interactive table
    DT::datatable(
      explorer_data,
      
      rownames = FALSE,
      
      filter = "top",
      
      selection = "none",
      
      class = "stripe hover compact",
      
      options = list(
        
        pageLength = 10,
        
        lengthMenu = c(10, 25, 50, 100),
        
        scrollX = TRUE,
        
        autoWidth = TRUE,
        
        searching = TRUE,
        
        ordering = TRUE,
        
        paging = TRUE,
        
        info = TRUE,
        
        language = list(
          search = "Search patients:",
          emptyTable = "No patient records available"
        )
      )
    )
    
  }, server = TRUE)
  
  
  # Treatment group distribution
  output$treatment_distribution <- renderPlot({
    
    treatment_counts <- as.data.frame(
      table(filtered_data()$Treatment)
    )
    
    names(treatment_counts) <- c("Treatment", "Count")
    
    treatment_counts$Percentage <- 
      round(treatment_counts$Count /
              sum(treatment_counts$Count) * 100, 2)
    
    ggplot(treatment_counts,
           aes(x = Treatment, y = Count, fill = Treatment)) +
      geom_col(width = 0.6) +
      geom_text(
        aes(label = paste0(Count, "\n(", Percentage, "%)")),
        vjust = -0.5,
        size = 4
      ) +
      scale_fill_manual(
        values = c(
          "Placebo" = "#3c8dbc",
          "Digoxin" = "#f39c12"
        )
      ) +
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.20))
      ) +
      labs(
        title = "Treatment Allocation",
        x = "Study Arm",
        y = "Patient Count"
      ) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none")
  })
  output$ef_distribution <- renderPlot({
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    ggplot(filtered_data(), aes(x = Ejection_Fraction)) +
      geom_histogram(
        binwidth = 4,
        fill = "#2c7bb6",
        color = "white",
        na.rm = TRUE
      ) +
      geom_vline(
        aes(xintercept = mean(Ejection_Fraction, na.rm = TRUE)),
        color = "#d7191c",
        linetype = "dashed",
        linewidth = 1
      ) +
      labs(
        title = "Ejection Fraction Distribution",
        subtitle = "Dashed line indicates cohort mean",
        x = "Left Ventricular Ejection Fraction (%)",
        y = "Patient Count"
      ) +
      theme_minimal(base_size = 11)
    
  })
  # Age comparison by treatment
  output$age_by_treatment <- renderPlot({
    
    ggplot(
      subset(filtered_data(), !is.na(Treatment) & !is.na(Age)),
      aes(x = Treatment, y = Age, fill = Treatment)
    ) +
      geom_boxplot(width = 0.5, alpha = 0.8) +
      scale_fill_manual(
        values = c(
          "Placebo" = "#3c8dbc",
          "Digoxin" = "#f39c12"
        )
      ) +
      labs(
        title = "Age by Study Arm",
        x = "Study Arm",
        y = "Age (Years)"
      ) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none")
  })
  # Ejection fraction by treatment
  output$ef_by_treatment <- renderPlot({
    
    ggplot(
      subset(filtered_data(),
             !is.na(Treatment) & !is.na(Ejection_Fraction)),
      aes(x = Treatment, y = Ejection_Fraction,
          fill = Treatment)
    ) +
      geom_violin(alpha = 0.5, trim = TRUE) +
      geom_boxplot(width = 0.15, alpha = 0.8) +
      scale_fill_manual(
        values = c(
          "Placebo" = "#3c8dbc",
          "Digoxin" = "#f39c12"
        )
      ) +
      labs(
        title = "Baseline EF by Study Arm",
        x = "Study Arm",
        y = "Ejection Fraction (%)"
      ) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none")
  })
  
  # Baseline summary statistics
  # Reactive baseline summary statistics
  output$treatment_summary <- renderTable({
    
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    placebo <- subset(
      filtered_data(),
      Treatment == "Placebo"
    )
    
    digoxin <- subset(
      filtered_data(),
      Treatment == "Digoxin"
    )
    
    # Handle empty groups and missing values
    safe_mean <- function(x) {
      if (all(is.na(x))) {
        return(NA_real_)
      }
      mean(x, na.rm = TRUE)
    }
    
    # Calculate baseline statistics
    baseline_summary <- function(data) {
      c(
        nrow(data),
        safe_mean(data$Age),
        safe_mean(data$Ejection_Fraction),
        safe_mean(data$Systolic_BP),
        safe_mean(data$Diastolic_BP),
        safe_mean(data$Heart_Rate),
        safe_mean(data$Body_Mass_Index)
      )
    }
    
    data.frame(
      Characteristic = c(
        "Total Patients",
        "Mean Age (years)",
        "Mean EF (%)",
        "Mean SBP (mmHg)",
        "Mean DBP (mmHg)",
        "Mean Heart Rate (bpm)",
        "Mean BMI (kg/m2)"
      ),
      Placebo = round(baseline_summary(placebo), 2),
      Digoxin = round(baseline_summary(digoxin), 2)
    )
    
  }, striped = TRUE,
  bordered = TRUE,
  spacing = "s",
  digits = 2,
  na = "N/A")
  # Hospitalization outcomes
  
  output$hosp_total <- renderValueBox({
    
    valueBox(
      value = format(
        sum(filtered_data()$Hospitalization == 1,
            na.rm = TRUE),
        big.mark = ","
      ),
      subtitle = "Hospitalized Patients",
      icon = icon("hospital"),
      color = "blue"
    )
    
  })
  output$hosp_rate <- renderValueBox({
    
    rate <- if (nrow(filtered_data()) == 0) {
      "N/A"
    } else {
      paste0(
        round(
          mean(filtered_data()$Hospitalization,
               na.rm = TRUE) * 100, 2
        ),
        "%"
      )
    }
    
    valueBox(
      value = rate,
      subtitle = "Hospitalization Percentage",
      icon = icon("percent"),
      color = "green"
    )
    
  })
  
  output$hosp_none <- renderValueBox({
    
    valueBox(
      value = format(
        sum(filtered_data()$Hospitalization == 0,
            na.rm = TRUE),
        big.mark = ","
      ),
      subtitle = "Not Hospitalized",
      icon = icon("users"),
      color = "purple"
    )
    
  })
  # Hospitalization percentage by treatment
  
  output$hosp_by_treatment <- renderPlot({
    
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    hosp_rates <- aggregate(
      Hospitalization ~ Treatment,
      data = filtered_data(),
      FUN = mean
    )
    
    hosp_rates$Percentage <- hosp_rates$Hospitalization * 100
    
    ggplot(hosp_rates,
           aes(x = Treatment,
               y = Percentage,
               fill = Treatment)) +
      
      geom_col(width = 0.6) +
      
      geom_text(
        aes(label = paste0(round(Percentage, 2), "%")),
        vjust = -0.5,
        size = 4
      ) +
      
      scale_fill_manual(
        values = c(
          "Placebo" = "#367FA9",
          "Digoxin" = "#F39C12"
        )
      ) +
      
      scale_y_continuous(
        limits = c(0, 110),
        breaks = seq(0, 100, 25)
      ) +
      
      labs(
        title = "Hospitalization by Study Arm",
        x = "Study Arm",
        y = "Hospitalized Patients (%)"
      ) +
      
      theme_minimal() +
      
      theme(
        legend.position = "none",
        plot.title = element_text(hjust = 0.5)
      )
    
  })
  # Hospitalization frequency distribution
  
  output$hosp_distribution <- renderPlot({
    
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    hosp_data <- filtered_data()
    
    hosp_data$Hosp_Category <- factor(
      pmin(hosp_data$Number_of_Hospitalizations, 10),
      levels = 0:10,
      labels = c(as.character(0:9), "10+")
    )
    
    ggplot(hosp_data, aes(x = Hosp_Category)) +
      
      geom_bar(
        fill = "#367FA9",
        color = "white"
      ) +
      
      labs(
        title = "Hospitalization Frequency",
        subtitle = "10 or more admissions grouped together",
        x = "Number of Hospitalizations",
        y = "Number of Patients"
      ) +
      
      theme_minimal() +
      
      theme(
        plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5)
      )
    
  })
  # Hospitalization summary table
  
  output$hosp_summary <- renderTable({
    
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    placebo <- subset(
      filtered_data(),
      Treatment == "Placebo"
    )
    
    digoxin <- subset(
      filtered_data(),
      Treatment == "Digoxin"
    )
    
    hospitalization_summary <- function(data) {
      
      if (nrow(data) == 0) {
        return(c(0, 0, 0, NA, NA, NA, 0))
      }
      
      c(
        nrow(data),
        sum(data$Hospitalization == 1),
        sum(data$Hospitalization == 0),
        mean(data$Hospitalization) * 100,
        mean(data$Number_of_Hospitalizations),
        median(data$Number_of_Hospitalizations),
        sum(data$Number_of_Hospitalizations)
      )
    }
    
    data.frame(
      Characteristic = c(
        "Total Patients",
        "Hospitalized Patients",
        "Not Hospitalized",
        "Hospitalization (%)",
        "Mean Hospitalizations",
        "Median Hospitalizations",
        "Total Hospitalization Events"
      ),
      
      Placebo = round(
        hospitalization_summary(placebo), 2
      ),
      
      Digoxin = round(
        hospitalization_summary(digoxin), 2
      )
    )
    
  }, striped = TRUE,
  bordered = TRUE,
  spacing = "s",
  digits = 2,
  na = "N/A")
  # Mortality Outcomes
  
  # Total deceased patients
  output$mort_total <- renderValueBox({
    
    valueBox(
      value = format(
        sum(filtered_data()$Mortality == "Deceased",
            na.rm = TRUE),
        big.mark = ","
      ),
      subtitle = "Deceased Patients",
      icon = icon("users"),
      color = "red"
    )
  })
  
  # Mortality percentage
  output$mort_rate <- renderValueBox({
    
    rate <- if (nrow(filtered_data()) == 0) {
      "N/A"
    } else {
      paste0(
        round(
          mean(filtered_data()$Mortality == "Deceased",
               na.rm = TRUE) * 100,
          2
        ),
        "%"
      )
    }
    
    valueBox(
      value = rate,
      subtitle = "Mortality Percentage",
      icon = icon("percent"),
      color = "yellow"
    )
  })
  
  # Total alive patients
  output$mort_alive <- renderValueBox({
    
    valueBox(
      value = format(
        sum(filtered_data()$Mortality == "Alive",
            na.rm = TRUE),
        big.mark = ","
      ),
      subtitle = "Alive Patients",
      icon = icon("heart"),
      color = "green"
    )
  })
  # Mortality by treatment group
  
  output$mort_by_treatment <- renderPlot({
    
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    mortality_data <- filtered_data()
    
    mortality_data$Death_Event <- 
      as.numeric(mortality_data$Mortality == "Deceased")
    
    mortality_rates <- aggregate(
      Death_Event ~ Treatment,
      data = mortality_data,
      FUN = mean
    )
    
    mortality_rates$Percentage <- 
      mortality_rates$Death_Event * 100
    
    ggplot(mortality_rates,
           aes(x = Treatment,
               y = Percentage,
               fill = Treatment)) +
      
      geom_col(width = 0.6) +
      
      geom_text(
        aes(label = paste0(round(Percentage, 2), "%")),
        vjust = -0.5,
        size = 4
      ) +
      
      scale_fill_manual(
        values = c(
          "Placebo" = "#367FA9",
          "Digoxin" = "#F39C12"
        )
      ) +
      
      scale_y_continuous(
        limits = c(0, 110),
        breaks = seq(0, 100, 25)
      ) +
      
      labs(
        title = "Mortality by Study Arm",
        x = "Treatment Group",
        y = "Deceased Patients (%)"
      ) +
      
      theme_minimal() +
      
      theme(
        legend.position = "none",
        plot.title = element_text(hjust = 0.5)
      )
  })
  # Primary endpoint by treatment group
  
  output$endpoint_by_treatment <- renderPlot({
    
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    endpoint_rates <- aggregate(
      Primary_Endpoint ~ Treatment,
      data = filtered_data(),
      FUN = mean
    )
    
    endpoint_rates$Percentage <- 
      endpoint_rates$Primary_Endpoint * 100
    
    ggplot(endpoint_rates,
           aes(x = Treatment,
               y = Percentage,
               fill = Treatment)) +
      
      geom_col(width = 0.6) +
      
      geom_text(
        aes(label = paste0(round(Percentage, 2), "%")),
        vjust = -0.5,
        size = 4
      ) +
      
      scale_fill_manual(
        values = c(
          "Placebo" = "#367FA9",
          "Digoxin" = "#F39C12"
        )
      ) +
      
      scale_y_continuous(
        limits = c(0, 110),
        breaks = seq(0, 100, 25)
      ) +
      
      labs(
        title = "Primary Endpoint by Study Arm",
        x = "Treatment Group",
        y = "Patients with Endpoint (%)"
      ) +
      
      theme_minimal() +
      
      theme(
        legend.position = "none",
        plot.title = element_text(hjust = 0.5)
      )
  })
  # Clinical outcome summary statistics
  
  output$outcome_summary <- renderTable({
    
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    placebo <- subset(
      filtered_data(),
      Treatment == "Placebo"
    )
    
    digoxin <- subset(
      filtered_data(),
      Treatment == "Digoxin"
    )
    
    outcome_statistics <- function(data) {
      
      if (nrow(data) == 0) {
        return(c(0, 0, 0, NA, 0, 0, NA, NA))
      }
      
      c(
        nrow(data),
        
        sum(data$Mortality == "Alive"),
        
        sum(data$Mortality == "Deceased"),
        
        mean(data$Mortality == "Deceased") * 100,
        
        sum(data$Primary_Endpoint == 1),
        
        sum(data$Primary_Endpoint == 0),
        
        mean(data$Primary_Endpoint) * 100,
        
        mean(data$Follow_Up_Days)
      )
    }
    
    data.frame(
      Characteristic = c(
        "Total Patients",
        "Alive Patients",
        "Deceased Patients",
        "Mortality (%)",
        "Primary Endpoint Occurred",
        "Primary Endpoint Not Occurred",
        "Primary Endpoint (%)",
        "Mean Follow-up (Days)"
      ),
      
      Placebo = round(
        outcome_statistics(placebo), 2
      ),
      
      Digoxin = round(
        outcome_statistics(digoxin), 2
      )
    )
    
  }, striped = TRUE,
  bordered = TRUE,
  spacing = "s",
  digits = 2,
  na = "N/A")
  
  
  # Systolic blood pressure by treatment
  output$bp_by_treatment <- renderPlot({
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    ggplot(
      subset(filtered_data(), !is.na(Treatment) & !is.na(Systolic_BP)),
      aes(x = Treatment, y = Systolic_BP, fill = Treatment)
    ) +
      geom_violin(alpha = 0.25, color = NA) +
      geom_boxplot(width = 0.25, alpha = 0.85, outlier.alpha = 0.3) +
      scale_fill_manual(
        values = c(
          "Placebo" = "#4575b4",
          "Digoxin" = "#e66101"
        )
      ) +
      labs(
        title = "Baseline Systolic BP Across Study Arms",
        x = "Assigned Arm",
        y = "Systolic BP (mmHg)"
      ) +
      theme_minimal(base_size = 10) +
      theme(legend.position = "none")
    
  })
  
  
  # Heart rate distribution
  output$heart_rate_distribution <- renderPlot({
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    
    ggplot(filtered_data(), aes(x = Heart_Rate)) +
      geom_histogram(
        binwidth = 5,
        fill = "#1b9e77",
        color = "white",
        na.rm = TRUE
      ) +
      geom_vline(
        aes(xintercept = median(Heart_Rate, na.rm = TRUE)),
        color = "#d95f02",
        linetype = "dashed",
        linewidth = 1
      ) +
      labs(
        title = "Resting Heart Rate Distribution",
        subtitle = "Dashed line indicates cohort median",
        x = "Resting Heart Rate (bpm)",
        y = "Patient Count"
      ) +
      theme_minimal(base_size = 11)
    
  })
  
  
  # Relationship between age and ejection fraction
  output$age_vs_ef <- renderPlot({
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    ggplot(filtered_data(), aes(x = Age, y = Ejection_Fraction)) +
      geom_point(
        color = "#5e3c99",
        alpha = 0.25,
        size = 1.4,
        na.rm = TRUE
      ) +
      geom_smooth(
        method = "loess",
        formula = y ~ x,
        color = "#e66101",
        fill = "#fdb863",
        se = TRUE,
        na.rm = TRUE
      ) +
      labs(
        title = "Ejection Fraction Across Patient Age",
        subtitle = "Smoothed trend with 95% confidence band",
        x = "Patient Age (Years)",
        y = "Ejection Fraction (%)"
      ) +
      theme_minimal(base_size = 11)
    
  })
  
  
  # Age distribution histogram
  output$age_distribution <- renderPlot({
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    ggplot(filtered_data(), aes(x = Age)) +
      geom_histogram(
        binwidth = 5,
        fill = "#3c8dbc",
        color = "white",
        na.rm = TRUE
      ) +
      labs(
        title = "Distribution of Patient Age",
        x = "Age (Years)",
        y = "Number of Patients"
      ) +
      theme_minimal(base_size = 11)
    
  })
  
  
  # Sex distribution bar chart
  output$sex_distribution <- renderPlot({
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    ggplot(
      subset(filtered_data(), !is.na(Sex)),
      aes(x = Sex, fill = Sex)
    ) +
      geom_bar(width = 0.6) +
      geom_text(
        stat = "count",
        aes(label = after_stat(count)),
        vjust = -0.5
      ) +
      scale_fill_manual(
        values = c(
          "Male" = "#3c8dbc",
          "Female" = "#e67e80"
        )
      ) +
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      labs(
        title = "Patient Sex Distribution",
        x = "Sex",
        y = "Number of Patients"
      ) +
      theme_minimal(base_size = 11) +
      theme(legend.position = "none")
    
  })
  
  
  # Race distribution bar chart
  output$race_distribution <- renderPlot({
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    ggplot(
      subset(filtered_data(), !is.na(Race)),
      aes(x = Race, fill = Race)
    ) +
      geom_bar(width = 0.6) +
      geom_text(
        stat = "count",
        aes(label = after_stat(count)),
        vjust = -0.5
      ) +
      scale_fill_manual(
        values = c(
          "White" = "#00a65a",
          "Nonwhite" = "#605ca8"
        )
      ) +
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      labs(
        title = "Patient Race Distribution",
        x = "Race",
        y = "Number of Patients"
      ) +
      theme_minimal(base_size = 11) +
      theme(legend.position = "none")
    
  })
  
  
  # Age distribution by sex
  output$age_by_sex <- renderPlot({
    validate(
      need(nrow(filtered_data()) > 0,
           "No patients match the selected filters.")
    )
    
    ggplot(
      subset(filtered_data(), !is.na(Sex) & !is.na(Age)),
      aes(x = Sex, y = Age, fill = Sex)
    ) +
      geom_boxplot(
        width = 0.5,
        alpha = 0.8
      ) +
      scale_fill_manual(
        values = c(
          "Male" = "#3c8dbc",
          "Female" = "#e67e80"
        )
      ) +
      labs(
        title = "Patient Age by Sex",
        x = "Sex",
        y = "Age (Years)"
      ) +
      theme_minimal(base_size = 11) +
      theme(legend.position = "none")
    
  })
  
  
  # Total number of patients
  output$total_patients <- renderValueBox({
    
    valueBox(
      value = format(nrow(filtered_data()), big.mark = ","),
      subtitle = "Total Patients",
      icon = icon("users"),
      color = "aqua"
    )
    
  })
  
  # Mean age of patients
  output$mean_age <- renderValueBox({
    
    valueBox(
      value = if (nrow(filtered_data()) == 0) {
        "N/A"
      } else {
        round(mean(filtered_data()$Age, na.rm = TRUE), 2)
      },
      subtitle = "Mean Age (Years)",
      icon = icon("calendar"),
      color = "green"
    )
    
  })
  
  # Number of patients in the Digoxin group
  output$digoxin_patients <- renderValueBox({
    
    valueBox(
      value = format(
        sum(filtered_data()$Treatment == "Digoxin", na.rm = TRUE),
        big.mark = ","
      ),
      subtitle = "Digoxin Group",
      icon = icon("pills"),
      color = "yellow"
    )
    
  })
  
  # Number of patients in the placebo group
  output$placebo_patients <- renderValueBox({
    
    valueBox(
      value = format(
        sum(filtered_data()$Treatment == "Placebo", na.rm = TRUE),
        big.mark = ","
      ),
      subtitle = "Placebo Group",
      icon = icon("flask"),
      color = "blue"
    )
    
  })
  
  # Number of hospitalized patients
  output$hospitalized_patients <- renderValueBox({
    
    valueBox(
      value = format(
        sum(filtered_data()$Hospitalization == 1, na.rm = TRUE),
        big.mark = ","
      ),
      subtitle = "Hospitalized Patients",
      icon = icon("hospital"),
      color = "purple"
    )
    
  })
  
  # Number of deceased patients
  output$deceased_patients <- renderValueBox({
    
    valueBox(
      value = format(
        sum(filtered_data()$Mortality == "Deceased", na.rm = TRUE),
        big.mark = ","
      ),
      subtitle = "Deceased Patients",
      icon = icon("heartbeat"),
      color = "red"
    )
    
  })
  
}


# Run the Shiny application
shinyApp(ui = ui, server = server)
