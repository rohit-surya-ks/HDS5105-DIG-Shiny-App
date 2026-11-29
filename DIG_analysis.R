# HDS5105 Assignment 5
# Import and inspect DIG Trial dataset

# Load dataset
dig_data <- read.csv("data/DIG-1.csv")

# Inspect dimensions
dim(dig_data)

# View column names
names(dig_data)

# Preview first rows
head(dig_data)

# Inspect structure and variable types
str(dig_data)

# Summary statistics
summary(dig_data)

# Check missing values per variable
colSums(is.na(dig_data))