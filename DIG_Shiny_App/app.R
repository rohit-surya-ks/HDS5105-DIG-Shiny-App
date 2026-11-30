
# Load required libraries
library(shiny)
library(shinydashboard)
library(ggplot2)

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
    )
  ),
  
  # Dashboard content
  dashboardBody(
    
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
        
        fluidRow(
          box(
            title = "Patient Outcomes",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            p("Explore hospitalization, mortality
              and primary clinical endpoints.")
          )
        )
      ),
      
      # Data explorer tab
      tabItem(
        tabName = "explorer",
        h2("Data Explorer"),
        
        fluidRow(
          box(
            title = "DIG Dataset",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            p("Explore the DIG dataset using interactive
              tables and filters.")
          )
        )
      )
    )
  )
)

# Server logic

# Server logic
server <- function(input, output, session) {
  
# Treatment group distribution
  output$treatment_distribution <- renderPlot({
    
    treatment_counts <- as.data.frame(
      table(dig_data$Treatment)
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
    
    ggplot(dig_data, aes(x = Ejection_Fraction)) +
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
      subset(dig_data, !is.na(Treatment) & !is.na(Age)),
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
      subset(dig_data,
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
  output$treatment_summary <- renderTable({
    
    placebo <- subset(dig_data, Treatment == "Placebo")
    digoxin <- subset(dig_data, Treatment == "Digoxin")
    
    baseline_summary <- function(data) {
      c(
        nrow(data),
        mean(data$Age, na.rm = TRUE),
        mean(data$Ejection_Fraction, na.rm = TRUE),
        mean(data$Systolic_BP, na.rm = TRUE),
        mean(data$Diastolic_BP, na.rm = TRUE),
        mean(data$Heart_Rate, na.rm = TRUE),
        mean(data$Body_Mass_Index, na.rm = TRUE)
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
    
  }, striped = TRUE, bordered = TRUE,
  spacing = "s", digits = 2)
  
  
  # Systolic blood pressure by treatment
  output$bp_by_treatment <- renderPlot({
    
    ggplot(
      subset(dig_data, !is.na(Treatment) & !is.na(Systolic_BP)),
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
    
    ggplot(dig_data, aes(x = Heart_Rate)) +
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
    
    ggplot(dig_data, aes(x = Age, y = Ejection_Fraction)) +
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
    
    ggplot(dig_data, aes(x = Age)) +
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
    
    ggplot(
      subset(dig_data, !is.na(Sex)),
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
    
    ggplot(
      subset(dig_data, !is.na(Race)),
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
    
    ggplot(
      subset(dig_data, !is.na(Sex) & !is.na(Age)),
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
      value = format(nrow(dig_data), big.mark = ","),
      subtitle = "Total Patients",
      icon = icon("users"),
      color = "aqua"
    )
    
  })
  
  # Mean age of patients
  output$mean_age <- renderValueBox({
    
    valueBox(
      value = round(mean(dig_data$Age, na.rm = TRUE), 2),
      subtitle = "Mean Age (Years)",
      icon = icon("calendar"),
      color = "green"
    )
    
  })
  
  # Number of patients in the Digoxin group
  output$digoxin_patients <- renderValueBox({
    
    valueBox(
      value = format(
        sum(dig_data$Treatment == "Digoxin", na.rm = TRUE),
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
        sum(dig_data$Treatment == "Placebo", na.rm = TRUE),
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
        sum(dig_data$Hospitalization == 1, na.rm = TRUE),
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
        sum(dig_data$Mortality == "Deceased", na.rm = TRUE),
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
