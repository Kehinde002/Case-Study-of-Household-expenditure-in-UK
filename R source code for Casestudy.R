# Load packages
library(haven)
library(dplyr)
library(ggplot2)

# Load the Stata .dta file
lcf_data <- read_dta("LCF.dta")

# View the first few rows of the data
head(lcf_data)

# Get a summary of the data structure and types
str(lcf_data)

# Get a statistical summary of each column
summary(lcf_data)

# Convert A094r (Occupational Class) to factor
lcf_data$occupational_class <- factor(lcf_data$A094r,
                                      levels = c(1, 2, 3, 4, 5),
                                      labels = c("Higher managerial, administrative and professional occupations",
                                                 "Intermediate occupations",
                                                 "Routine and manual occupations",
                                                 "Never worked and long term unemployed, students and occupation not stated",
                                                 "Other economically inactive"))

# Convert A121r (Tenure Type) to factor
lcf_data$tenure_type <- factor(lcf_data$A121r,
                               levels = c(1, 2, 3),
                               labels = c("Public rented",
                                          "Private rented",
                                          "Owned"))

# Convert G018r (Number of Adults) to factor
lcf_data$num_adults_factor <- factor(lcf_data$G018r,
                                     levels = c(1, 2, 3, 4),
                                     labels = c("1 adult",
                                                "2 adults",
                                                "3 adults",
                                                "4 and more adults"))

# Convert G019r (Number of Children) to factor
lcf_data$num_children_factor <- factor(lcf_data$G019r,
                                       levels = c(1, 2, 3),
                                       labels = c("No children",
                                                  "One child",
                                                  "Two or more children"))


# rename it for clarity to ensure we're using the 'expenditure' column
# that is already provided in the dataset and has a clearer label.
lcf_data$household_expenditure <- lcf_data$expenditure

# Check the structure of the new variables
str(lcf_data$occupational_class)
str(lcf_data$tenure_type)
str(lcf_data$num_adults_factor)
str(lcf_data$num_children_factor)
str(lcf_data$household_expenditure)

# Check for missing values in household_expenditure
sum(is.na(lcf_data$household_expenditure))

# Check for missing values in occupational_class
sum(is.na(lcf_data$occupational_class))

# Check for missing values in tenure_type
sum(is.na(lcf_data$tenure_type))

# Check for missing values in num_adults_factor
sum(is.na(lcf_data$num_adults_factor))

# Check for missing values in num_children_factor
sum(is.na(lcf_data$num_children_factor))

# If any of these return a number greater than 0, we have missing values.
# For a multiple regression, rows with NA in any of the model variables are typically excluded by default.



# Histogram of household expenditure
ggplot(lcf_data, aes(x = household_expenditure)) +
  geom_histogram(binwidth = 50, fill = "skyblue", color = "black") + # Adjust binwidth as needed
  labs(title = "Distribution of Household Expenditure",
       x = "Household Expenditure",
       y = "Frequency") +
  theme_minimal()

# We can also look at a boxplot to spot outliers
ggplot(lcf_data, aes(y = household_expenditure)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Boxplot of Household Expenditure",
       y = "Household Expenditure") +
  theme_minimal()

# Expenditure by Occupational Class
ggplot(lcf_data, aes(x = occupational_class, y = household_expenditure, fill = occupational_class)) +
  geom_boxplot() +
  labs(title = "Household Expenditure by Occupational Class",
       x = "Occupational Class",
       y = "Household Expenditure") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Rotate labels for readability

# Expenditure by Tenure Type
ggplot(lcf_data, aes(x = tenure_type, y = household_expenditure, fill = tenure_type)) +
  geom_boxplot() +
  labs(title = "Household Expenditure by Tenure Type",
       x = "Tenure Type",
       y = "Household Expenditure") +
  theme_minimal()

# Expenditure by Number of Adults
ggplot(lcf_data, aes(x = num_adults_factor, y = household_expenditure, fill = num_adults_factor)) +
  geom_boxplot() +
  labs(title = "Household Expenditure by Number of Adults",
       x = "Number of Adults",
       y = "Household Expenditure") +
  theme_minimal()

# Expenditure by Number of Children
ggplot(lcf_data, aes(x = num_children_factor, y = household_expenditure, fill = num_children_factor)) +
  geom_boxplot() +
  labs(title = "Household Expenditure by Number of Children",
       x = "Number of Children",
       y = "Household Expenditure") +
  theme_minimal()

library(car)
# Fit a preliminary model including all our independent variables
prelim_model <- lm(household_expenditure ~ occupational_class + tenure_type +
                     num_adults_factor + num_children_factor,
                   data = lcf_data)

# Check VIF for multicollinearity
vif(prelim_model)

# Expenditure by Occupational Class
ggplot(lcf_data, aes(x = occupational_class, y = household_expenditure, fill = occupational_class)) +
  geom_boxplot() +
  labs(title = "Household Expenditure by Occupational Class",
       x = "Occupational Class",
       y = "Household Expenditure") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1)) + # Increased angle and adjusted justification
  guides(fill = guide_legend(title = "Occupational Class")) # Add a legend title for clarity

# Define the file name for the plot
plot_filename <- "Household_Expenditure_by_Occupational_Class.png"

# Open a graphics device (PNG file)
png(plot_filename, width = 1000, height = 700, res = 100) 

# Generate the plot
ggplot(lcf_data, aes(x = occupational_class, y = household_expenditure, fill = occupational_class)) +
  geom_boxplot() +
  labs(title = "Household Expenditure by Occupational Class",
       x = "Occupational Class",
       y = "Household Expenditure") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1, size = 10), # Adjusted text size slightly
        legend.position = "right") + 
  guides(fill = guide_legend(title = "Occupational Class"))

# Close the graphics device
dev.off()

cat(paste0("Plot saved to: ", file.path(getwd(), plot_filename), "\n"))

# Re-run the preliminary model 
prelim_model <- lm(household_expenditure ~ occupational_class + tenure_type +
                     num_adults_factor + num_children_factor,
                   data = lcf_data)

# Generate diagnostic plots
# This will produce 4 plots. 
plot(prelim_model)

# Create a log-transformed dependent variable
lcf_data$log_household_expenditure <- log(lcf_data$household_expenditure)

# Check the distribution of the transformed variable
ggplot(lcf_data, aes(x = log_household_expenditure)) +
  geom_histogram(fill = "salmon", color = "black", binwidth = 0.1) +
  labs(title = "Distribution of Log-Transformed Household Expenditure",
       x = "Log(Household Expenditure)",
       y = "Frequency") +
  theme_minimal()

# Also check the boxplot
ggplot(lcf_data, aes(y = log_household_expenditure)) +
  geom_boxplot(fill = "salmon") +
  labs(title = "Boxplot of Log-Transformed Household Expenditure",
       y = "Log(Household Expenditure)") +
  theme_minimal()

# Fit the model again with the log-transformed dependent variable
model_transformed <- lm(log_household_expenditure ~ occupational_class + tenure_type +
                          num_adults_factor + num_children_factor,
                        data = lcf_data)

# Generate diagnostic plots for the transformed model
plot(model_transformed)

# Summarize the transformed model
summary(model_transformed)