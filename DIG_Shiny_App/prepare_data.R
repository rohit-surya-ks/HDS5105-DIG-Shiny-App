
# DIG Trial - Data Preparation

# Function to prepare clinical variables
prepare_dig_data <- function(dig_raw) {
  
  # Preserve the original dataset
  dig_data <- dig_raw
  
  # Treatment group
  dig_data$Treatment <- factor(
    dig_data$TRTMT,
    levels = c(0, 1),
    labels = c("Placebo", "Digoxin")
  )
  
  # Patient sex
  dig_data$Sex <- factor(
    dig_data$SEX,
    levels = c(1, 2),
    labels = c("Male", "Female")
  )
  
  # Patient race
  dig_data$Race <- factor(
    dig_data$RACE,
    levels = c(1, 2),
    labels = c("White", "Nonwhite")
  )
  
  # Age at randomization
  dig_data$Age <- dig_data$AGE
  
  # Create age categories
  dig_data$Age_Group <- cut(
    dig_data$Age,
    breaks = c(-Inf, 50, 60, 70, 80, Inf),
    labels = c(
      "Under 50",
      "50-59",
      "60-69",
      "70-79",
      "80 and above"
    ),
    right = FALSE
  )
  
  # Clinical measurements
  dig_data$Ejection_Fraction <- dig_data$EJF_PER
  dig_data$Body_Mass_Index <- dig_data$BMI
  dig_data$Systolic_BP <- dig_data$SYSBP
  dig_data$Diastolic_BP <- dig_data$DIABP
  dig_data$Heart_Rate <- dig_data$HEARTRTE
  dig_data$Serum_Creatinine <- dig_data$CREAT
  dig_data$Serum_Potassium <- dig_data$KLEVEL
  dig_data$Heart_Failure_Duration <- dig_data$CHFDUR
  
  # Vital status
  dig_data$Mortality <- factor(
    dig_data$DEATH,
    levels = c(0, 1),
    labels = c("Alive", "Deceased")
  )
  
  # Preserve outcome and clinical history codes
  # until their coding is confirmed
  dig_data$Hospitalization <- dig_data$HOSP
  dig_data$Primary_Endpoint <- dig_data$DWHF
  dig_data$Diabetes <- dig_data$DIABETES
  dig_data$Hypertension <- dig_data$HYPERTEN
  dig_data$NYHA_Class <- dig_data$FUNCTCLS
  
  # Follow-up and hospitalization variables
  dig_data$Follow_Up_Days <- dig_data$DEATHDAY
  dig_data$Number_of_Hospitalizations <- dig_data$NHOSP
  
  # Return the prepared dataset
  return(dig_data)
}
