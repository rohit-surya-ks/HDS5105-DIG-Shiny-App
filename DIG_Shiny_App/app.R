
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
        
        fluidRow(
          box(
            title = "Clinical Profile",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            p("Explore blood pressure, heart rate,
              body mass index and ejection fraction.")
          )
        )
      ),
      
      # Treatment comparison tab
      tabItem(
        tabName = "treatment",
        h2("Treatment Comparison"),
        
        fluidRow(
          box(
            title = "Digoxin versus Placebo",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            p("Compare patient characteristics and outcomes
              between the digoxin and placebo groups.")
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
      theme_minimal(base_size = 13)
    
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
      theme_minimal(base_size = 13) +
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
      theme_minimal(base_size = 13) +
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
      theme_minimal(base_size = 13) +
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
      color = "darkred"
    )
    
  })
  
}


# Run the Shiny application
shinyApp(ui = ui, server = server)
