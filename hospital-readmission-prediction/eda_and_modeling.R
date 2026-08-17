' Author: Toyin Emmanuel
#' Date: April-2-2023
#' Purpose: Hospital Readmissions EDA & Modeling

#' In this project I will demonstrate how to build a model predicting readmission in R using the following steps
#' data exploration
#' feature engineering
#' building training/validation/test samples
#' model selection
#' model evaluation

# DATA PREPARATION AND EXPLORATION
setwd("~/Downloads/R Class/Hult_R_class/personalFilesToyin")

# LOADING AND READING DATASETS FOR ANALYSIS
# First, we need to install and load the required packages
install.packages("tidyverse")  # installs the tidyverse package, which includes several useful data manipulation and visualization libraries
install.packages("devtools")   # installs the devtools package, which provides helpful tools for package development
install.packages("visdat")     # installs the visdat package, which visualizes the missing values in each dataset
devtools::install_github("r-lib/conflicted")  # installs the conflicted package, which provides a way to deal with namespace conflicts between packages
library(dplyr)    # loads the dplyr library, which provides tools for data manipulation
library(ggplot2)  # loads the ggplot2 library, which provides tools for data visualization
library(tidyverse) # loads the tidyverse package, which includes several useful data manipulation and visualization libraries
library(visdat)    # loads the visdat package
library(glmnet)
library(MLmetrics)
library(missForest)
library(class)
library(dplyr)
library(plyr)
library(data.table)
library(caret)
library(xgboost)
library(gbm)
library(BBmisc)
library(MASS)
library(corrplot)
library(skimr)
library(stringr)
library(psych)
library(ROSE)

# SAMPLE
# Load the training data files 
hospitaltrain <- read.csv('~/Downloads/R Class/Hult_R_class/BAN1_Case_Info/A2_Hospital_Readmission/caseData/diabetesHospitalInfoTrain.csv')
medstrain <- read.csv('~/Downloads/R Class/Hult_R_class/BAN1_Case_Info/A2_Hospital_Readmission/caseData/diabetesMedsTrain.csv')
patienttrain<- read.csv('~/Downloads/R Class/Hult_R_class/BAN1_Case_Info/A2_Hospital_Readmission/caseData/diabetesPatientTrain.csv')


# EXPLORE & CLEAN
View(hospitaltrain)
View(medstrain)
View(patienttrain)

# check the dimensions and column names of the hospital, meds and patient training data

dim(hospitaltrain)
names(hospitaltrain)

dim(medstrain)
names(medstrain)

dim(patienttrain)
names(patienttrain)


# merge the three training data files using the patient identifier column
combined_train <- merge(hospitaltrain, medstrain, by = "tmpID")
combined_train <- merge(combined_train, patienttrain, by = "tmpID")

# check the dimensions and column names of the combined data
dim(combined_train)
names(combined_train)

# # EXPLORATORY DATA ANALYSIS FOR THE COMBINED DATA

# Checking the Structure of the Data
# Checks the structure of the dataset to see the variables (columns)
# and observations (rows)
# Check the structure of the dataset
str(combined_train)


# Viewing the First Few Rows of The Dataset
# Checking the first few rows of the dataset to get a sense of what we are looking at
# View the first few rows of  dataset
head(combined_train)



# Checking for Missing Values
# Looks for missing values in the, and returns
# the total number of missing values for each feature
# Check for missing values in the combined dataset
colSums(is.na(combined_train))
sum(is.na(combined_train))



# Summary Statistics of the Datasets
# Get summary statistics for the dataset
# Summary statistics for the dataset, including measures like minimum, maximum, and median values, 
# as well as the distribution of each variable
summary(combined_train)


#LOADIND THE TEST MODEL SO WE CAN REPLICATE CLEANING STEPS 
# Load the training data files 

hospitaltest <- read.csv('~/Downloads/R Class/Hult_R_class/BAN1_Case_Info/A2_Hospital_Readmission/caseData/diabetesHospitalInfoTest.csv')
medstest <- read.csv('~/Downloads/R Class/Hult_R_class/BAN1_Case_Info/A2_Hospital_Readmission/caseData/diabetesMedsTest.csv')
patienttest<- read.csv('~/Downloads/R Class/Hult_R_class/BAN1_Case_Info/A2_Hospital_Readmission/caseData/diabetesPatientTest.csv')


# merge the three test data files using the patient identifier column
combined_test <- merge(hospitaltest, medstest, by = "tmpID")
combined_test <- merge(combined_test, patienttest, by = "tmpID")

# check the dimensions and column names of the combined data
dim(combined_test)
names(combined_test)



# Grouping and Counting Columns 
# Checking for unique frequency counts via columns
table(combined_train$readmitted)
# The readmitted column which is the most important column in the combined train has two levels, FALSE and TRUE. 
# The count of rows with FALSE is 4508, and the count of rows with TRUE is 2992 which means its imbalanced.
table(combined_train$discharge_disposition_id)


# Data Visualization Some premliminary EDA
library(ggplot2) 
library(plotly)
graphics.off() # reset the graphics device
# generate the plot
pdf("myplot.pdf")
dev.off() # close the graphics device

#Categorical Variables
# Readmitted Counts Plot
# Group and count the number of rows for each level in the 'readmitted_y' column
library(dplyr)
readmitted_counts <- combined_train %>% 
  group_by(readmitted_y) %>% 
  summarise(count = n())

# view the resulting table
readmitted_counts

# Create bar plot with plotly
plot_ly(readmitted_counts, x = ~readmitted_y, y = ~count, type = 'bar',
        marker = list(color = 'red')) %>%
  layout(xaxis = list(title = 'Distribution of Readmission Status'), yaxis = list(title = 'Count'))

# Admission Type ID Plot
# Group and count the number of rows for each level in the 'admission_type_id' column
admission_type_counts <- combined_train %>% group_by(admission_type_id) %>% summarise(count = n())

# Create bar plot with plotly
plot_ly(admission_type_counts, x = ~admission_type_id, y = ~count, type = 'bar',
        marker = list(color = 'black')) %>%
  layout(xaxis = list(title = 'Distribution of Admission Type Status'), yaxis = list(title = 'Count'))


# Discharge Disposition ID Plot
# Group and count the number of rows for each level in the 'discharge_disposition_id' column
discharge_disposition_counts <- combined_train %>% group_by(discharge_disposition_id) %>% summarise(count = n())

# Create bar plot with plotly
plot_ly(discharge_disposition_counts, x = ~discharge_disposition_id, y = ~count, type = 'bar', marker = list(color = 'darkgreen')) %>%
  layout(xaxis = list(title = 'Discharge Disposition'), yaxis = list(title = 'Count'), title = 'Discharge Disposition Count')



# Age Count Plot
# Define bin size
bin_size <- 10

# Bin the age column using the defined bin size
combined_train$age_group <- cut(combined_train$age, seq(0, max(combined_train$age) + bin_size, by = bin_size))
# Group and count the number of rows for each age group
age_counts <- combined_train %>% group_by(age_group) %>% summarise(count = n())

# Create bar plot with plotly
plot_ly(age_counts, x = ~age_group, y = ~count, type = 'bar',
        marker = list(color = 'darkblue')) %>%
  layout(xaxis = list(title = 'Distribution of Age group'), yaxis = list(title = 'Count'))

library(ggplot2)

# Group data by age_group and readmitted_y, and count the number of rows in each group
age_readmit_counts <- combined_train %>% group_by(age,readmitted_y) %>% summarise(count = n())

# Calculate the proportion of early readmissions in each age group
age_readmit_props <- age_readmit_counts %>%
  group_by(age) %>%
  mutate(prop_readmit = n[readmitted_y == TRUE]/sum(n))

# Plot the proportions using a grouped bar chart
ggplot(age_readmit_props, aes(x = age_group, y = prop_readmit, fill = readmitted_y)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Proportion of Age, Grouped by Early Readmission") +
  theme(plot.title = element_text(hjust = 0.5))


#Continuous Variables
# Viewing the exact frequency for age distribution
# Group and count the number of rows for each level in the 'age' column
age_counts <- combined_train %>% group_by(age_group,readmitted_y) %>% summarise(count = n())

# Create bar plot with plotly
plot_ly(age_counts, x = ~age, y = ~count, type = 'bar',
        marker = list(color = 'green')) %>%
  layout(xaxis = list(title = 'Distribution Frequency of Age'), yaxis = list(title = 'Count'))

# Age 70 has the highest frequency with 329 patients



library(plotly)
library(ggplot2)
install.packages("plotly")

# Density Plot of Time in Hospital
# Filter the data by readmission status and create a density plot of time in hospital

not_readmitted <- combined_train[combined_train$readmitted_y == FALSE, ]
readmitted <- combined_train[combined_train$readmitted_y == TRUE, ]

not_readmitted_density <- density(not_readmitted$time_in_hospital)
readmitted_density <- density(readmitted$time_in_hospital)

# Create a plotly object with both density plots

fig <- plot_ly(x = not_readmitted_density$x, y = not_readmitted_density$y, type = 'scatter', mode = 'lines', line = list(color = 'blue'), name = 'Not Readmitted')
fig <- fig %>% add_trace(x = readmitted_density$x, y = readmitted_density$y, type = 'scatter', mode = 'lines', line = list(color = 'red'), name = 'Readmitted')

# Add axis labels and title

fig <- fig %>% layout(xaxis = list(title = 'Time in Hospital'), yaxis = list(title = 'Density'), title = 'Time in Hospital vs Readmission Density Plot')

# Display Plot
fig


library(dplyr)
library(plotly)
# Box Ploting Numerical Variables
par(mfrow = c(2,4))
boxplot(combined_train$time_in_hospital, main = "time_in_hospital")
boxplot(combined_train$num_lab_procedures, main = "num_lab_procedures")
boxplot(combined_train$num_procedures, main = "num_procedures")
boxplot(combined_train$num_medications, main = "num_medications")
boxplot(combined_train$number_outpatient, main = "number_outpatient")
boxplot(combined_train$number_emergency, main = "number_emergency")
boxplot(combined_train$number_inpatient, main = "number_inpatient")
boxplot(combined_train$number_diagnoses, main = "number_diagnoses")


# Install psych package (if not already installed)
install.packages("psych")
# Load psych package
library(psych)
# Check if there is any multicollinearity between variables
# (A correlation coefficient greater than 0.7 indicates a strong linear relationship between two variables, and if such a relationship exists between two predictor variables in a regression model, 
# it may indicate multicollinearity.)
pairs.panels(combined_train[c("time_in_hospital", "num_lab_procedures", "num_procedures", "num_medications", "number_diagnoses")])


###############################################################################################################################################################################
# MODIFY
# Data Cleaning and Preparation
# From the View of the table, The combined dataset contains columns with empty strings and "?" values, 
# which may indicate missing data. These columns need to be identified and further examined.
# Identifying and Replacing Empty Strings in the Dataset
# Loop through each column in the dataset and count the number of empty strings
# Print the number of empty strings in each column
for (col in names(combined_train)) {
  num_empty_strings <- sum(combined_train[[col]] == "")
  cat(sprintf("%s: %d empty strings\n", col, num_empty_strings))
}

# Loop through each column in the dataset and count the number of empty strings represented as "?"
# Print the number of ? strings in each column
for (col in names(combined_train)) {
  num_empty_strings <- sum(combined_train[[col]] == "?")
  cat(sprintf("%s: %d empty strings\n", col, num_empty_strings))
}


# Loop through each column in the dataset and count the number of empty strings represented as "Unknown/Invalid"
# Print the number of Unknown/Invalid strings in each column
for (col in names(combined_train)) {
  num_empty_strings <- sum(combined_train[[col]] == "NA")
  cat(sprintf("%s: %d empty strings\n", col, num_empty_strings))
}

# The following columns can be seen to have empty values
# admission_type_id: 532 
# discharge_disposition_id: 353 
# admission_source_id: 699 
# medical_specialty: 3099 
# diag_1_desc: 2 
# diag_2_desc: 42 
# diag_3_desc: 144 
# race: 172 
# payer_code: 3981
# we will replicate the process for test data too.

# Remove patients from the dataset who are either deceased or sent to hospice care as indicated by the discharge disposition id variable
# Patients who were coded as Hospice/home, Hospice/medical facility, and Expired 
# are to be excluded from the dataset since they are not eligible to be readmitted to the hospital.
combined_train <- subset(combined_train, discharge_disposition_id != "Hospice / home" & discharge_disposition_id != "Hospice / medical facility"  & discharge_disposition_id != "Expired")
combined_test <- subset(combined_test, discharge_disposition_id != "Hospice / home" & discharge_disposition_id != "Hospice / medical facility"  & discharge_disposition_id != "Expired")

# Replace the ? variable in discharge disposition id to Unknown
combined_train$discharge_disposition_id[combined_train$discharge_disposition_id== ""] <- "Not Known"
View(table(combined_train$discharge_disposition_id))
combined_test$discharge_disposition_id[combined_test$discharge_disposition_id== ""] <- "Not Known"

# Replace the ? variable in medical speciality to Unknown
combined_train$medical_specialty[combined_train$medical_specialty == "?"] <- "Unknown"
combined_test$medical_specialty[combined_test$medical_specialty == "?"] <- "Unknown"

# Replace the ? variable in race to Not Known
combined_train$race[combined_train$race == "?"] <- "Not Known"
combined_test$race[combined_test$race == "?"] <- "Not Known"

# Replace the ? variable in payer_code to Unknown
combined_train$payer_code[combined_train$payer_code == "?"] <- "Unknown"
combined_test$payer_code[combined_test$payer_code == "?"] <- "Unknown"

# Checking AIC results
View(table(combined_train$A1Cresult))
# Replace the ? variable in admission type id to Unknown
combined_train$admission_type_id[combined_train$admission_type_id == ""] <- "Not Known"
combined_test$admission_type_id[combined_test$admission_type_id == ""] <- "Not Known"


# Replace the ? variable in admission source id to Unknown
combined_train$admission_source_id[combined_train$admission_source_id == ""] <- "Not Known"
combined_test$admission_source_id[combined_test$admission_source_id == ""] <- "Not Known"

table(combined_train$discharge_disposition_id)

# Replace the empty variables in diagonisis descriptions 1,2,3 to Not Known
combined_train$diag_1_desc[combined_train$diag_1_desc== ""] <- "Not Known"
combined_train$diag_2_desc[combined_train$diag_2_desc== ""] <- "Not Known"
combined_train$diag_3_desc[combined_train$diag_3_desc== ""] <- "Not Known"

combined_test$diag_1_desc[combined_test$diag_1_desc== ""] <- "Not Known"
combined_test$diag_2_desc[combined_test$diag_2_desc== ""] <- "Not Known"
combined_test$diag_3_desc[combined_test$diag_3_desc== ""] <- "Not Known"

####################################################################################################################################################################################
# FEATURE ENGINERRING
# IMPUTATION
# Replace column information  with the desired categories
combined_train$medical_specialty[combined_train$medical_specialty %in% c("Osteopath","Family/GeneralPractice")] <- "Family Medicine"
combined_train$medical_specialty[combined_train$medical_specialty %in% c("Emergency/Trauma", "SportsMedicine")] <- "Emergency Medicine"
combined_train$medical_specialty[combined_train$medical_specialty %in% c("AllergyandImmunology", "Dentistry", "Dermatology", "Ophthalmology", "Pathology", "PhysicalMedicineandRehabilitation", "PhysicianNotFound", "Podiatry",
                                                                                         "Psychology", "Radiologist", "Radiology", "Resident", "Speech", "OutreachServices", "DCPTEAM", "Hospitalist")] <- "Other Speciality"
combined_train$medical_specialty[combined_train$medical_specialty %in% c("Anesthesiology", "Anesthesiology-Pediatric")] <- "Anesthesiology"
combined_train$medical_specialty[combined_train$medical_specialty %in% c("Ophthalmology","Orthopedics", "Orthopedics-Reconstructive", "Otolaryngology", "Proctology", "Surgeon", "Surgery-Cardiovascular", "Surgery-Cardiovascular/Thoracic", 
                                                                                         "Surgery-Colon&Rectal", "Surgery-General", "Surgery-Maxillofacial", "Surgery-Neuro", "Surgery-Pediatric", "Surgery-Plastic", "Surgery-PlasticwithinHeadandNeck", 
                                                                                         "Surgery-Thoracic", "Surgery-Vascular", "SurgicalSpecialty")] <- "Surgery"
combined_train$medical_specialty[combined_train$medical_specialty %in% c("Cardiology", "Hematology","Gastroenterology", "Endocrinology", "Endocrinology-Metabolism", "Hematology/Oncology", "InternalMedicine", "Nephrology", 
                                                                                         "InfectiousDiseases", "Oncology", "Pulmonology", "Rheumatology", "Urology")] <- "Internal Medicine"
combined_train$medical_specialty[combined_train$medical_specialty %in% c("Cardiology-Pediatric","Pediatrics", "Pediatrics-AllergyandImmunology", "Pediatrics-CriticalCare", "Pediatrics-EmergencyMedicine", 
                                                                                         "Pediatrics-Endocrinology", "Pediatrics-Hematology-Oncology", "Pediatrics-InfectiousDiseases", "Pediatrics-Neurology", "Pediatrics-Pulmonology")] <- "Pediatrics"
combined_train$medical_specialty[combined_train$medical_specialty %in% c("Neurology", "Neurophysiology")] <- "Neurology"
combined_train$medical_specialty[combined_train$medical_specialty %in% c("Gynecology","Obstetrics", "ObstetricsandGynecology", "Obsterics&Gynecology-GynecologicOnco","Perinatology")] <- "Obstetrics and Gynecology"
combined_train$medical_specialty[combined_train$medical_specialty %in% c("Psychiatry","Psychiatry-Addictive", "Psychiatry-Child/Adolescent")] <- "Psychiatry"

combined_train$medical_specialty[combined_train$medical_specialty == c("Unknown")] <- "No Speciality"
levels(combined_train$medical_specialty)


# Conversion of Categorical Variables to Defined Levels in the Dataset
# Create a vector of medical specialty categories
specialty_levels <- c("Anesthesiology", "Emergency Medicine", "Family Medicine", "Internal Medicine", "Neurology", "No Speciality", "Obstetrics and Gynecology", "Other Speciality", "Pediatrics", "Psychiatry", "Surgery")

# Convert the medical_specialty column to a factor with the specified levels
combined_train$medical_specialty <- factor(combined_train$medical_specialty, levels = specialty_levels)

View(combined_train)
# Replace missing values in the payer code column with "Not Known" for consistency
combined_train$payer_code[combined_train$payer_code == "?"] <- "Not Available"


# Repelicate for test data


# Replace column information  with the desired categories
combined_test$medical_specialty[combined_test$medical_specialty %in% c("Osteopath","Family/GeneralPractice")] <- "Family Medicine"
combined_test$medical_specialty[combined_test$medical_specialty %in% c("Emergency/Trauma", "SportsMedicine")] <- "Emergency Medicine"
combined_test$medical_specialty[combined_test$medical_specialty %in% c("AllergyandImmunology", "Dentistry", "Dermatology", "Ophthalmology", "Pathology", "PhysicalMedicineandRehabilitation", "PhysicianNotFound", "Podiatry",
                                                                         "Psychology", "Radiologist", "Radiology", "Resident", "Speech", "OutreachServices", "DCPTEAM", "Hospitalist")] <- "Other Speciality"
combined_test$medical_specialty[combined_test$medical_specialty %in% c("Anesthesiology", "Anesthesiology-Pediatric")] <- "Anesthesiology"
combined_test$medical_specialty[combined_test$medical_specialty %in% c("Ophthalmology","Orthopedics", "Orthopedics-Reconstructive", "Otolaryngology", "Proctology", "Surgeon", "Surgery-Cardiovascular", "Surgery-Cardiovascular/Thoracic", 
                                                                         "Surgery-Colon&Rectal", "Surgery-General", "Surgery-Maxillofacial", "Surgery-Neuro", "Surgery-Pediatric", "Surgery-Plastic", "Surgery-PlasticwithinHeadandNeck", 
                                                                         "Surgery-Thoracic", "Surgery-Vascular", "SurgicalSpecialty")] <- "Surgery"
combined_test$medical_specialty[combined_test$medical_specialty %in% c("Cardiology", "Hematology","Gastroenterology", "Endocrinology", "Endocrinology-Metabolism", "Hematology/Oncology", "InternalMedicine", "Nephrology", 
                                                                         "InfectiousDiseases", "Oncology", "Pulmonology", "Rheumatology", "Urology")] <- "Internal Medicine"
combined_test$medical_specialty[combined_test$medical_specialty %in% c("Cardiology-Pediatric","Pediatrics", "Pediatrics-AllergyandImmunology", "Pediatrics-CriticalCare", "Pediatrics-EmergencyMedicine", 
                                                                         "Pediatrics-Endocrinology", "Pediatrics-Hematology-Oncology", "Pediatrics-InfectiousDiseases", "Pediatrics-Neurology", "Pediatrics-Pulmonology")] <- "Pediatrics"
combined_test$medical_specialty[combined_test$medical_specialty %in% c("Neurology", "Neurophysiology")] <- "Neurology"
combined_test$medical_specialty[combined_test$medical_specialty %in% c("Gynecology","Obstetrics", "ObstetricsandGynecology", "Obsterics&Gynecology-GynecologicOnco","Perinatology")] <- "Obstetrics and Gynecology"
combined_test$medical_specialty[combined_test$medical_specialty %in% c("Psychiatry","Psychiatry-Addictive", "Psychiatry-Child/Adolescent")] <- "Psychiatry"

combined_test$medical_specialty[combined_test$medical_specialty == c("Unknown")] <- "No Speciality"



# Conversion of Categorical Variables to Defined Levels in the  TestDataset
# Create a vector of medical specialty categories
specialty_levels <- c("Anesthesiology", "Emergency Medicine", "Family Medicine", "Internal Medicine", "Neurology", "No Speciality", "Obstetrics and Gynecology", "Other Speciality", "Pediatrics", "Psychiatry", "Surgery")

# Convert the medical_specialty column to a factor with the specified levels
combined_test$medical_specialty <- factor(combined_test$medical_specialty, levels = specialty_levels)

View(combined_test)


# Replace missing values in the payer code column with "Not Known" for consistency
combined_train$payer_code[combined_train$payer_code == "?"] <- "Not Available"
combined_test$payer_code[combined_test$payer_code == "?"] <- "Not Available"




# Reducing the dimensionality of some columns
# group categories
combined_train$discharge_disposition_id <- ifelse(combined_train$discharge_disposition_id ==  "Discharged to home", "Home",
                                                       ifelse(combined_train$discharge_disposition_id == "Discharged/transferred to home with home health service", "Home",
                                                              ifelse(combined_train$discharge_disposition_id == "Discharged/transferred to SNF", "SNF",
                                                                     
                                                                     "Other")))


combined_test$discharge_disposition_id <- ifelse(combined_test$discharge_disposition_id ==  "Discharged to home", "Home",
                                                  ifelse(combined_test$discharge_disposition_id == "Discharged/transferred to home with home health service", "Home",
                                                         ifelse(combined_test$discharge_disposition_id == "Discharged/transferred to SNF", "SNF",
                                                                
                                                "Other")))





# view the new variable
table(combined_train$discharge_disposition_id)



table(combined_train$admission_type_id)
combined_train$admission_type_id <- ifelse(combined_train$admission_type_id %in% c("Emergency", "Urgent"), "Emergency", 
                                                ifelse(combined_train$admission_type_id == "Elective", "Elective", "Others"))


combined_test$admission_type_id <- ifelse(combined_test$admission_type_id %in% c("Emergency", "Urgent"), "Emergency", 
                                                ifelse(combined_test$admission_type_id == "Elective", "Elective", "Others"))





combined_train$admission_source_id <- ifelse(combined_train$admission_source_id %in% c("Clinic Referral", "HMO Referral", "Physician Referral"), "Referral", 
                                                  ifelse(combined_train$admission_source_id %in% c("Emergency Room", "Transfer from a hospital", "Transfer from a Skilled Nursing Facility (SNF)", "Transfer from another health care facility","Court/Law Enforcement"),"Emergency", "Others"))


combined_test$admission_source_id <- ifelse(combined_test$admission_source_id %in% c("Clinic Referral", "HMO Referral", "Physician Referral"), "Referral", 
                                                  ifelse(combined_test$admission_source_id %in% c("Emergency Room", "Transfer from a hospital", "Transfer from a Skilled Nursing Facility (SNF)", "Transfer from another health care facility","Court/Law Enforcement"),"Emergency", "Others"))


#categorize "readmitted" to 1 --patient was readmitted within FALSE, 0
combined_train$readmitted_y <- case_when(combined_train$readmitted_y == FALSE ~ "0",
                              TRUE ~ "1")
combined_train$readmitted_y <- as.factor(combined_train$readmitted_y)

combined_test$readmitted_y <- case_when(combined_test$readmitted_y == FALSE ~ "0",
                                         TRUE ~ "1")
combined_test$readmitted_y <- as.factor(combined_test$readmitted_y)


# Removing the outliers from test and train
par(mfrow = c(2,4))
boxplot(combined_train$time_in_hospital, main = "time_in_hospital")
boxplot(combined_train$num_lab_procedures, main = "num_lab_procedures")
boxplot(combined_train$num_procedures, main = "num_procedures")
boxplot(combined_train$num_medications, main = "num_medications")
boxplot(combined_train$number_outpatient, main = "number_outpatient")
boxplot(combined_train$number_emergency, main = "number_emergency")
boxplot(combined_train$number_inpatient, main = "number_inpatient")
boxplot(combined_train$number_diagnoses, main = "number_diagnoses")

# Test data
par(mfrow = c(2,4))
boxplot(combined_test$time_in_hospital, main = "time_in_hospital")
boxplot(combined_test$num_lab_procedures, main = "num_lab_procedures")
boxplot(combined_test$num_procedures, main = "num_procedures")
boxplot(combined_test$num_medications, main = "num_medications")
boxplot(combined_test$number_outpatient, main = "number_outpatient")
boxplot(combined_test$number_emergency, main = "number_emergency")
boxplot(combined_test$number_inpatient, main = "number_inpatient")
boxplot(combined_test$number_diagnoses, main = "number_diagnoses")



#combined_train$number_emergency <- NULL
#combined_train$number_inpatient <- NULL
#combined_train$number_outpatient <- NULL
dim(combined_train)

#removing the outliers
#Function to remove the outliers
# outliers_remover <- function(a){
#  df <- a
#  aa <- c()
#  count <- 1
#  for(i in 1:ncol(df)){
#   if(is.integer(df[,i])){
#      Q3 <- quantile(df[,i], 0.75, na.rm = TRUE)
#     Q1 <- quantile(df[,i], 0.25, na.rm = TRUE) 
#     IQR <- Q3 - Q1  #IQR(df[,i])
#     upper <- Q3 + 1.5 * IQR
#     lower <- Q1 - 1.5 * IQR
#     for(j in 1:nrow(df)){
#        if(is.na(df[j,i]) == TRUE){
#          next
#        }
#        else if(df[j,i] > upper | df[j,i] < lower){
#         aa[count] <- j
#          count <- count+1                  
#       }
#      }
#   }
# }
# df <- df[-aa,]
#}
#Implement funtion
#combined_train <- outliers_remover(combined_train)

#Lets check for multicolinearity
pairs.panels(combined_train[c("time_in_hospital", "num_lab_procedures", "num_procedures", "num_medications", "number_diagnoses")])
dim(combined_train)
table(combined_train$readmitted_y)

View(combined_train)

# We can observe that in data there are 3 diagonsis description columns which come as text and will need some cleaning for 
# some further classification, the purpose for this is to see the Comorbidity for patients. Now we will check for keywords related to
# diabetes that can put patients at risk of readmission.
# Comorbidities refer to the presence of one or more additional diseases or conditions co-occurring with a primary disease or condition.
# In the context of healthcare, comorbidities are significant because they can affect treatment outcomes, patient management, and disease progression.
# Note: this feature is soledly for EDA, so it wont be part of our test data
# Define keywords related to comorbidities
diabetes_keywords <- c("diabetes", "hyperglycemia", "hypoglycemia", "insulin")
depression_keywords <- c("depression", "mental illness", "bipolar","mood disorder", "anxiety", "obsesity","psychiatric", "suicidal", "antidepressant", "dysthymia", "major depressive disorder","schizophrenia", "psychosis", "PTSD", "OCD", "panic", "mania", "psychiatric" )
neurological_keywords <- c("migraine", "headache", "stroke", "epilepsy", "multiple sclerosis", "Parkinson's disease", "Alzheimer's disease", "neuropathy", "neurological disorder", "nerve damage", "seizure disorder", "cerebral palsy", "cognitive impairment", "brain injury", "neuromuscular disorder", "muscle weakness", "dementia", "cerebrovascular disease", "cerebral infarction", "cerebral hemorrhage", "encephalopathy", "encephalitis", "meningitis", "myelopathy", "neuralgia", "neuritis", "neurosis", "radiculopathy", "tremors", "spasticity")
heart_keywords <- c("heart", "hypertension", "infarction", "stroke", "cardiac","heart disease", "coronary artery disease", "angina", "arrhythmia", "congestive heart failure","myocardial infarction", "hypertension", "stroke", "atrial fibrillation", "cardiovascular disease")
kidney_keywords <- c("kidney disease", "renal insufficiency", "nephropathy", "proteinuria", "glomerular filtration rate","renal" ,"kidney failure","kidney", "end-stage renal disease", "dialysis", "transplant", "uremia")
neuropathy_keywords <- c("neuropathy", "nerve damage", "nerve pain","pain","weakness", "diabetic neuropathy", "peripheral neuropathy", "autonomic neuropathy", "polyneuropathy", "nerve dysfunction", "nerve disorder", "neuralgia", "dementia", "Parkinson's disease", "Alzheimer's disease")
retinopathy_keywords <- c("retinopathy", "diabetic retinopathy", "macular edema", "vitreous hemorrhage", "retinal detachment", "neovascularization", "laser photocoagulation", "intravitreal injection", "eyes", "cataract","panretinal photocoagulation", "macular degeneration")
infection_keywords <- c("sepsis", "infection","HIV","AIDS" ,"pneumonia", "urinary tract infection", "cellulitis", "osteomyelitis", "endocarditis", "meningitis", "peritonitis", "bacteremia", "viral","macular degeneration", "cataracts", "glaucoma", "ophthalmic nerve disorders", "conjunctivitis", "uveitis", "choroiditis", "vitritis", "hepatitis A" )
malignancies_keywords <- c("malignant","neoplasm ","breast cancer","cervix", "cyst", "lung cancer", "prostate cancer", "colon cancer", "leukemia", "lymphoma", "melanoma", "pancreatic cancer", "ovarian cancer", "bladder cancer")
lungs_keywords <- c("asthma","lungs", "chronic obstructive pulmonary disease", "pulmonary" ,"pneumonia", "emphysema", "pulmonary fibrosis", "bronchiectasis", "tuberculosis", "bronchitis", "interstitial lung disease", "lung cancer")
neuropathy_keywords <- c("neuropathy", "nerve damage", "nerve pain", "pain", "weakness", "diabetic neuropathy", "peripheral neuropathy", "autonomic neuropathy", "polyneuropathy", "nerve dysfunction", "nerve disorder", "neuralgia", "dementia", "Parkinson's disease", "Alzheimer's disease")
neurological_keywords <- c("nerve damage", "neuropathy", "neurological disorder", "diabetic neuropathy", "autonomic neuropathy", "peripheral neuropathy", "neuromuscular disorder", "muscle weakness", "sensory loss", "tingling", "numbness", "burning", "stabbing", "shooting pain", "foot ulcers", "foot infections", "foot amputation", "nerve pain", "nerve compression", "nerve trauma", "nerve disease", "nerve disorder", "neuritis", "radiculopathy", "brachial plexopathy", "mononeuropathy", "polyneuropathy", "neuropathic pain")
#comorbidity_neurological_keywords <- unique(c(neuropathy_keywords, neurological_keywords))

# Create new columns for comorbidities
combined_train$comorbidity_diabetes <- ifelse(
  grepl(paste(diabetes_keywords, collapse = "|"), combined_train$diag_1_desc, ignore.case = TRUE) |
    grepl(paste(diabetes_keywords, collapse = "|"), combined_train$diag_2_desc, ignore.case = TRUE) |
    grepl(paste(diabetes_keywords, collapse = "|"), combined_train$diag_3_desc, ignore.case = TRUE),
  "diabetes_present",
  "diabetes_absent"
)

combined_train$comorbidity_depression <- ifelse(
  grepl(paste(depression_keywords, collapse = "|"), combined_train$diag_1_desc, ignore.case = TRUE) |
    grepl(paste(depression_keywords, collapse = "|"), combined_train$diag_2_desc, ignore.case = TRUE) |
    grepl(paste(depression_keywords, collapse = "|"), combined_train$diag_3_desc, ignore.case = TRUE),
  "depression_present",
  "depression_absent"
)

combined_train$comorbidity_neurological <- ifelse(
  grepl(paste(neurological_keywords, collapse = "|"), combined_train$diag_1_desc, ignore.case = TRUE) |
    grepl(paste(neurological_keywords, collapse = "|"), combined_train$diag_2_desc, ignore.case = TRUE) |
    grepl(paste(neurological_keywords, collapse = "|"), combined_train$diag_3_desc, ignore.case = TRUE),
  "neurological_problem_present",
  "no_neurological_problem"
)
combined_train$comorbidity_heart <- ifelse(
  grepl(paste(heart_keywords, collapse = "|"), combined_train$diag_1_desc, ignore.case = TRUE) |
    grepl(paste(heart_keywords, collapse = "|"), combined_train$diag_2_desc, ignore.case = TRUE) |
    grepl(paste(heart_keywords, collapse = "|"), combined_train$diag_3_desc, ignore.case = TRUE),
  "heart_problem_present",
  "no_heart_problem"
)

combined_train$comorbidity_kidney <- ifelse(
  grepl(paste(kidney_keywords, collapse = "|"), combined_train$diag_1_desc, ignore.case = TRUE) |
    grepl(paste(kidney_keywords, collapse = "|"), combined_train$diag_2_desc, ignore.case = TRUE) |
    grepl(paste(kidney_keywords, collapse = "|"), combined_train$diag_3_desc, ignore.case = TRUE),
  "kidney_problem_present",
  "no_kidney_problem"
)

combined_train$comorbidity_neuropathy <- ifelse(
  grepl(paste(neuropathy_keywords, collapse = "|"), combined_train$diag_1_desc, ignore.case = TRUE) |
    grepl(paste(neuropathy_keywords, collapse = "|"), combined_train$diag_2_desc, ignore.case = TRUE) |
    grepl(paste(neuropathy_keywords, collapse = "|"), combined_train$diag_3_desc, ignore.case = TRUE),
  "neuropathy_problem_present",
  "no_neuropathy_problem"
)

combined_train$comorbidity_retinopathy<- ifelse(
  grepl(paste(retinopathy_keywords, collapse = "|"), combined_train$diag_1_desc, ignore.case = TRUE) |
    grepl(paste(neuropathy_keywords, collapse = "|"), combined_train$diag_2_desc, ignore.case = TRUE) |
    grepl(paste(neuropathy_keywords, collapse = "|"), combined_train$diag_3_desc, ignore.case = TRUE),
  "neuropathy_problem_present",
  "no_neuropathy_problem"
)


combined_train$comorbidity_infection<- ifelse(
  grepl(paste(infection_keywords, collapse = "|"), combined_train$diag_1_desc, ignore.case = TRUE) |
    grepl(paste(infection_keywords, collapse = "|"), combined_train$diag_2_desc, ignore.case = TRUE) |
    grepl(paste(infection_keywords, collapse = "|"), combined_train$diag_3_desc, ignore.case = TRUE),
  "infection_problem_present",
  "no_infection_problem"
)

combined_train$comorbidity_malignancies<- ifelse(
  grepl(paste(malignancies_keywords, collapse = "|"), combined_train$diag_1_desc, ignore.case = TRUE) |
    grepl(paste(malignancies_keywords, collapse = "|"), combined_train$diag_2_desc, ignore.case = TRUE) |
    grepl(paste(malignancies_keywords, collapse = "|"), combined_train$diag_3_desc, ignore.case = TRUE),
  "malignancies_problem_present",
  "no_malignancies_problem"
)


combined_train$comorbidity_lungs<- ifelse(
  grepl(paste(lungs_keywords, collapse = "|"), combined_train$diag_1_desc, ignore.case = TRUE) |
    grepl(paste(lungs_keywords, collapse = "|"), combined_train$diag_2_desc, ignore.case = TRUE) |
    grepl(paste(lungs_keywords, collapse = "|"), combined_train$diag_3_desc, ignore.case = TRUE),
  "lungs_problem_present",
  "no_lungs_problem"
)

# Viewing created columns
View(table(combined_train$comorbidity_diabetes))
View(table(combined_train$comorbidity_heart))
View(table(combined_train$comorbidity_lungs))
View(table(combined_train$comorbidity_kidney))
View(table(combined_train$comorbidity_infection))
View(table(combined_train$comorbidity_depression))
View(table(combined_train$comorbidity_retinopathy))
View(table(combined_train$comorbidity_neurological))
View(table(combined_train$comorbidity_neuropathy))
View(table(combined_train$comorbidity_malignancies))


# Visualizing the Plots of our new column
library(ggplot2)
library(gridExtra)
# Define function for creating stacked bar plot
stacked_bar_plot <- function(feature_a, feature_b, df, ...) {
  df %>%
    group_by(!!sym(feature_a), !!sym(feature_b)) %>%
    summarise(count = n()) %>%
    ggplot(aes(x = !!sym(feature_a), y = count, fill = !!sym(feature_b))) +
    geom_bar(stat = "identity") +
    labs(title = paste0(feature_a, " by ", feature_b), x = feature_a, y = "Count") +
    theme_bw() +
    theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
}

# Create subplots with stacked bar plots for each comorbidity
comorbidities <- c("comorbidity_diabetes", "comorbidity_heart", "comorbidity_lungs", "comorbidity_kidney", 
                   "comorbidity_infection", "comorbidity_depression", "comorbidity_retinopathy", 
                  "comorbidity_neuropathy", "comorbidity_malignancies")

# Create a grid layout
num_plots <- length(comorbidities)
if (num_plots %% 3 != 0) {
  comorbidities <- c(comorbidities, rep("", 3 - num_plots %% 3))
  num_plots <- length(comorbidities)
}
grid_layout <- matrix(c(1:length(comorbidities)), ncol = 3, byrow = TRUE)

# Create plot with all subplots

plot_list <- lapply(comorbidities, function(f) {
  stacked_bar_plot(feature_a = f, feature_b = "readmitted_y", df = combined_train)
})

# Combine plots using grid.arrange

do.call(grid.arrange, c(plot_list, list(ncol = 3, widths = rep(1, 3), heights = rep(1, 3))))



###########################################################################################################


# Recategorizing the diagnosis description columns 1, 2, 3
# Using the
# Part 1
# Define function to group diagnoses based on ICD keywords recoded the columns 
# this took a lot of time and reaserch - but i wanted to get further insights about the patients
group_diagnoses <- function(diagnoses) {
  
  # Create a list of groupings
  groupings <- list(
    Circulatory = c(
      "common truncus","headache","polycythemia, secondary","bell's palsy", "aneurysm of artery of upper extremity", "myocarditis, unspecified", "tachycardia, unspecified"
    ),
    Diabetes = c(
      "congenital factor viii disorder", "ariboflavinosis",
      "cushing's syndrome", "acromegaly and gigantism", "disorders of thyrocalcitonin secretion"
    ),
    Respiratory = c(
      "acute cystitis", "acute laryngitis without mention of obstruction", "acute laryngopharyngitis", "acute maxillary sinusitis",
      "acute myringitis, unspecified", "acute pulmonary manifestations due to radiation", "chronic tonsillitis", "menière's disease, unspecified",
      "spontaneous tension pneumothorax","ankylosing spondylitis", "encysted hydrocele",
      "hypertrophy of nasal turbinates",
      "meckel's diverticulum","congenital pulmonary valve anomaly, unspecified", "ménière's disease, unspecified",
      "postinflammatory pulmonary fibrosis", 
      "spinal stenosis in cervical region", "tympanosclerosis, unspecified as to involvement"
    ),
    Digestive = c(
      "acute inflammation of orbit, unspecified", "acute pericarditis in diseases classified elsewhere", "encounter for extracorporeal dialysis",
      "oligohydramnios, unspecified as to episode of care or not applicable", "stomatitis and mucositis, unspecified",
      "articular cartilage disorder, site unspecified", "corns and callosities", "failed mechanical induction of labor, unspecified as to episode of care or not applicable", 
      "flat foot", "goiter, specified as simple","gouty arthropathy, unspecified",
      "mild hyperemesis gravidarum, unspecified as to episode of care or not applicable",
      "osteoarthrosis", "generalized, site unspecified, pulpitis", 
      "rheumatoid arthritis"),
    Mental = c(
      "adult onset fluency disorder", "generalized nonconvulsive epilepsy, without mention of intractable epilepsy", "migraine with aura, without mention of intractable migraine without mention of status migrainosus",
      "paranoid personality disorder", "senile dementia, uncomplicated", "undersocialized conduct disorder, aggressive type, unspecified"
    ),
    Infection = c(
      "bartonellosis", "foreign body in pharynx", "human immunodeficiency virus [hiv] disease", "leukoplakia of penis",
      "poisoning by antidepressant, unspecified", "poisoning by dietetics", "poisoning by iron and its compounds", "poisoning by opium (alkaloids), unspecified",
      "poisoning by oxazolidine derivatives", "toxic effect of hydrocyanic acid and cyanides", "toxic erythema",
      "generalized vaccinia as a complication of medical care, not elsewhere classified", "hereditary peripheral neuropathy", "hereditary spherocytosis", 
      "human immunodeficiency virus [hiv] disease",
      "idiopathic peripheral autonomic neuropathy, unspecified", "kaschin-beck disease, site unspecified", "neutropenia, unspecified", "poisoning by opium (alkaloids), unspecified"
    ),
    Injury = c(
      "brachial plexus lesions","bladder neck obstruction","pulpitis","foreign body in pharynx", "reaction to spinal or lumbar puncture", "spontaneous tension pneumothorax", "tracheostomy complication, unspecified"
    ),
    Skin = c(
      "phlebitis and thrombophlebitis of superficial vessels of lower extremities","carbuncle and furuncle of face", "ingrowing nail", "perichondritis of pinna, unspecified", "pruritus ani"
    ),
    Other = c(
      "anomalies of skull and face bones", "anomalies of spleen", "atrophy of salivary gland", "general counseling and advice on contraceptive management",
      "observation and evaluation for suspected conditions not found", "unspecified deformity of forearm, excluding fingers",
      "attention to tracheostomy", "degenerative and vascular disorders, unspecified", "general counseling and advice on contraceptive management",
      "nonspecific abnormal findings in cerebrospinal fluid", "human immunodeficiency virus",
      "observation and evaluation for suspected conditions not found", "paralysis agitans",
      "rheumatism, unspecified and fibrositis", "werdnig-hoffmann disease",
      "profound impairment, both eyes, impairment level not further specified", "poisoning by opium"
    ),
    Renal = c(
      "acute cystitis", "acute pericarditis in diseases classified elsewhere","encounter for extracorporeal dialysis", "nonspecific abnormal findings in cerebrospinal fluid", "oligohydramnios, unspecified as to episode of care or not applicable"
    ),
    Reproductive = c(
      "acute salpingitis and oophoritis","congenital factor VIII disorder","aneurysm of artery of upper extremity" ,"follicular cyst of ovary", "seminal vesiculitis"
    )
  )
  
  # Create an empty list to hold the grouped diagnoses
  grouped_diagnoses <- list()
  
  # Iterate through each diagnosis and assign it to the appropriate grouping
  for (group_name in names(groupings)) {
    group_keywords <- groupings[[group_name]]
    diagnoses[grepl(paste(group_keywords, collapse="|"), tolower(diagnoses))] <- group_name
  }
  
  # Return the updated diagnosis column
  return(diagnoses)
}

# Apply the groupings to the diag_1
# apply the groupings to the diag_1_desc column and overwrite the existing values
combined_train$diag_1_desc <- group_diagnoses(combined_train$diag_1_desc)
combined_train$diag_2_desc <- group_diagnoses(combined_train$diag_2_desc)
combined_train$diag_3_desc <- group_diagnoses(combined_train$diag_3_desc)    

###### Do same for test
combined_test$diag_1_desc <- group_diagnoses(combined_test$diag_1_desc)
combined_test$diag_2_desc <- group_diagnoses(combined_test$diag_2_desc)
combined_test$diag_3_desc <- group_diagnoses(combined_test$diag_3_desc)    



# Part 2
# Define function to group diagnoses based on ICD keywords
group_diagnosess <- function(diagnosess) {
  
  # Create a list of groupings
  groupings <- list(
    Circulatory = c("hemopericardium", "mitral valve disorders", "rheumatic myocarditis", "subarachnoid hemorrhage", "rheumatic aortic stenosis"),
    Diabetes = c("nonspecific findings on examination of blood"),
    Respiratory = c("arteriovenous fistula, acquired", "primary uterine inertia", "regional enteritis of small intestine", "pulmonary congestion and hypostasis", "retinal detachment with retinal defect"),
    Digestive = c("anal and rectal polyp", "alcohol withdrawal delirium", "candidiasis of mouth", "postcholecystectomy syndrome", "cystic fibrosis without mention of meconium ileus"),
    Mental = c("alzheimer's disease", "adjustment disorder with depressed mood", "multiple sclerosis", "opioid type dependence, unspecified", "toxic diffuse goiter without mention of thyrotoxic crisis or storm"),
    Infection = c("infective myositis", "nausea and vomiting", "peritonitis in infectious diseases classified elsewhere", "salmonella gastroenteritis", "dengue"),
    Neoplasms = c("submucous leiomyoma of uterus","leukoplakia of penis", "reticulosarcoma, unspecified site, extranodal and solid organ sites", "systemic lupus erythematosus", "trigeminal nerve disorders"),
    Injury = c("adhesive capsulitis of shoulder", "femoral hernia with obstruction, unilateral or unspecified (not specified as recurrent)", "femoral hernia without mention of obstruction of gangrene, unilateral or unspecified (not specified as recurrent)", "hemorrhage, unspecified", "submucous leiomyoma of uterus"),
    Skin = c("inflammatory disease of breast", "allergic urticaria", "anhidrosis", "lipoma of skin and subcutaneous tissue of face", "scleritis, unspecified"),
    Other = c("amnestic disorder in conditions classified elsewhere", "unspecified prolapse of vaginal walls", "meniere's disease, unspecified", "synovitis and tenosynovitis, unspecified", "unstable lie, unspecified as to episode of care or not applicable"),
    Renal = c("nephroptosis", "polyarteritis nodosa", "pyogenic arthritis, site unspecified", "raynaud's syndrome", "urinary-genital tract fistula, female"),
    Reproductive = c("congenital abnormalities of uterus, unspecified as to episode of care or not applicable", "multiple myeloma, without mention of having achieved remission", "polyp of corpus uteri", "molluscum contagiosum", "threatened premature labor, unspecified as to episode of care or not applicable")
  )
  
  # Apply the groupings to each diagnosis
  for (group_name in names(groupings)) {
    group_keywords <- groupings[[group_name]]
    diagnosess[grepl(paste(group_keywords, collapse="|"), tolower(diagnosess))] <- group_name
  }
  
  # Return the updated diagnosis column
  return(diagnosess)
}

# Apply the groupings to the diag_1
# apply the groupings to the diag_1_desc column and overwrite the existing values
combined_train$diag_1_desc <- group_diagnosess(combined_train$diag_1_desc)
combined_train$diag_2_desc <- group_diagnosess(combined_train$diag_2_desc)
combined_train$diag_3_desc <- group_diagnosess(combined_train$diag_3_desc)


# For Test
# apply the groupings to the diag_1_desc column and overwrite the existing values
combined_test$diag_1_desc <- group_diagnosess(combined_test$diag_1_desc)
combined_test$diag_2_desc <- group_diagnosess(combined_test$diag_2_desc)
combined_test$diag_3_desc <- group_diagnosess(combined_test$diag_3_desc)

# Part 3
# Define function to group diagnoses based on ICD keywords
group_diagnosiss <- function(diagnosiss) {
  
  # Create a list of groupings
  groupingss <- list(
    Circulatory = c("heart", "hypertension", "infarction", "stroke", "cardiac",
                    "cerebrovascular disease", "angina", "atherosclerosis", 
                    "arrhythmia", "coronary", "peripheral vascular disease", 
                    "embolism", "hypotension", "thrombosis","Hemopericardium",
                    "Mitral valve disorders",
                    "Rheumatic myocarditis",
                    "Subarachnoid hemorrhage",
                    "Rheumatic aortic stenosis"),
    Diabetes = c("diabetes", "examination of blood","insulin", "glucose", "hyperglycemia", "hypoglycemia"),
    Respiratory = c("pneumonia", "asthma", "bronchitis", "emphysema", "respiratory failure", 
                    "sleep apnea", "pulmonary hypertension", "pulmonary embolism",
                    " Arteriovenous fistula, acquired",
                    "Primary uterine inertia",
                    "Regional enteritis of small intestine",
                    "Pulmonary congestion and hypostasis",
                    "Retinal detachment with retinal defect"),
    Digestive = c("gastrointestinal", "ulcer", "hepatitis", "liver", "pancreatitis", "colitis", 
                  "constipation", "diarrhea", "irritable bowel syndrome", "anal", "withdrawal delirium", "mouth", 
                  "Postcholecystectomy syndrome",
                  "Cystic fibrosis without mention of meconium ileus"),
    Mental = c("depression", "anxiety", "bipolar", "schizophrenia", "psychosis", 
               "substance abuse", "alcoholism", "drug addiction", "Alzheimer's disease",
               "Adjustment disorder with depressed mood",
               "Multiple sclerosis",
               "Opioid type dependence, unspecified",
               "Toxic diffuse goiter without mention of thyrotoxic crisis or storm"),
    Infection = c("sepsis", "cellulitis", "pneumonia", "meningitis", "endocarditis", 
                  "infective arthritis", "tuberculosis", "hepatitis", "Infective myositis",
                  "Nausea and vomiting",
                  "Peritonitis in infectious diseases classified elsewhere",
                  "Salmonella gastroenteritis",
                  "Dengue"),
    Neoplasms = c("cancer", "malignant", "neoplasm", "carcinoma", "melanoma", 
                  "leukemia", "lymphoma", "tumor",
                  "Submucous leiomyoma of uterus",
                  "Reticulosarcoma, unspecified site, extranodal and solid organ sites",
                  "Systemic lupus erythematosus",
                  "Trigeminal nerve disorders"),
    Injury = c("fracture", "trauma", "concussion", "laceration", "contusion", 
               "injury", "burn", "wound", "hernia", "hemorrahage, unspecified"),
    Skin = c("dermatitis", "eczema", "psoriasis", "rosacea", "acne", 
             "skin infection", "rash", "ulcer","Inflammatory disease of breast",
             "Allergic urticaria",
             "Anhidrosis",
             "Lipoma of skin and subcutaneous tissue of face",
             "Scleritis, unspecified"),
    Other = c("anemia", "fatigue", "fever", "edema", "dehydration", "anorexia", 
              "malnutrition", "dehydration", "sleep disorder", "myalgia", "vaginal walls", "Ménière's disease, unspecified",
              " Synovitis and tenosynovitis, unspecified",
              "Unstable lie, unspecified as to episode of care or not applicable"),
    Renal = c("kidney disease", "nephritis", "nephropathy", "renal failure", 
              "urinary tract infection", "nephrolithiasis", "proteinuria",
              "Nephroptosis",
              "Polyarteritis nodosa",
              "Pyogenic arthritis, site unspecified",
              "Raynaud's syndrome",
              "Urinary-genital tract fistula, female"),
    Reproductive = c("pregnancy", "menopause", "endometriosis", "uterine fibroids", 
                     "ovarian cyst", "infertility", "erectile dysfunction", 
                     "prostate cancer", "uterus", "uteri","Threatened premature labor",
                     "Molluscum contagiosum","Congenital abnormalities of uterus, unspecified as to episode of care or not applicable",
                     "Multiple myeloma, without mention of having achieved remission")
  )
  
  # Apply the groupings to each diagnosis
  for (group_names in names(groupingss)) {
    group_keywordss <- groupingss[[group_names]]
    diagnosiss[grepl(paste(group_keywordss, collapse = "|"), tolower(diagnosiss))] <- group_names
  }
  
  # Return the updated diagnosis column
  return(diagnosiss)
}

# Apply the groupings to the diag_1_desc column of combined_train
combined_train$diag_1_desc <- group_diagnosiss(combined_train$diag_1_desc)
combined_train$diag_2_desc <- group_diagnosiss(combined_train$diag_2_desc)
combined_train$diag_3_desc <- group_diagnosiss(combined_train$diag_3_desc)


# Apply the groupings to the diag_1_desc column of combined_test
combined_test$diag_1_desc <- group_diagnosiss(combined_test$diag_1_desc)
combined_test$diag_2_desc <- group_diagnosiss(combined_test$diag_2_desc)
combined_test$diag_3_desc <- group_diagnosiss(combined_test$diag_3_desc)

# Part 4
# create a list of groupings
groupingsss <- list(
  Circulatory = c("cor pulmonale", "supraventricular tachycardia"),
  Diabetes = c("hyperosmolality", "hypernatremia"),
  Respiratory = c("respiratory abnormality", "pulmonary collapse", "pneumonitis", "pleurisy", "intracerebral hemorrhage"),
  Digestive = c("diverticulosis", "hematemesis", "anal polyp", "appendicitis"),
  Mental = c("bipolar disorder", "alteration of consciousness", "schizophrenia"),
  Infection = c("streptococcal septicemia", "postoperative shock"),
  Neoplasms = c("sideroblastic anemia", "cervix"),
  Injury = c("basilar artery syndrome"),
  Skin = c("obesity", "osteoporosis"),
  Other = c("breathing exercises", "intussusception", "other"),
  Renal = c("calculus of kidney"),
  Reproductive = c("unspecified region")
)

# define the function to group diagnoses
group_diagnosisss <- function(diagnosisss) {
  # apply the groupings to each diagnosis
  for (group_namesss in names(groupingsss)) {
    group_keywordsss <- groupingsss[[group_namesss]]
    diagnosisss[grepl(paste(group_keywordsss, collapse="|"), tolower(diagnosisss))] <- group_namesss
  }
  # return the updated diagnosis column
  return(diagnosisss)
}

# apply the groupings to the diag_1_desc column and overwrite the existing values
combined_train$diag_1_desc <- group_diagnosisss(combined_train$diag_1_desc)
combined_train$diag_2_desc <- group_diagnosisss(combined_train$diag_2_desc)
combined_train$diag_3_desc <- group_diagnosisss(combined_train$diag_3_desc)

# apply the groupings to the diag_1_desc column and overwrite the existing values
combined_test$diag_1_desc <- group_diagnosisss(combined_test$diag_1_desc)
combined_test$diag_2_desc <- group_diagnosisss(combined_test$diag_2_desc)
combined_test$diag_3_desc <- group_diagnosisss(combined_test$diag_3_desc)


# Part 5
# define the function to group diagnoses
group_diagnosis <- function(diagnosis) {
  # create a list of groupings
  groupings <- list(
    Circulatory = c("heart", "hypertension", "infarction", "stroke", "cardiac",
                    "acute, but ill-defined, cerebrovascular disease", "angina decubitus", 
                    "atherosclerosis of aorta", "atrioventricular block, complete",
                    "budd-chiari syndrome", "cardiac arrest", "cardiac dysrhythmia", "chest pain", 
                    "chronic constrictive pericarditis", "coronary atherosclerosis",
                    "dissection of aorta", "hemorrhage of rectum and anus", 
                    "hypertensive chronic kidney disease", 
                    "hypertensive heart and chronic kidney disease with heart failure and stage 5 chronic kidney disease", 
                    "hypertensive heart disease", "nonhypertensive chronic kidney disease with stage 5 chronic kidney disease or end stage renal disease", "hypertensive heart disease with heart failure", 
                    "hypertensive heart disease with renal failure", "infarction", "liver transplant status", "nonrheumatic mitral (valve) stenosis", "pericardial effusion (noninflammatory)",
                    "phlebitis and thrombophlebitis of other deep vessels of lower extremities", "primary pulmonary hypertension", "pulmonary embolism and infarction", "pulmonary heart disease", "rheumatic aortic stenosis with insufficiency",
                    "rheumatic tricuspid stenosis", "sickle-cell anemia with crisis", "syncope and collapse", "torsion of testis", "Abnormal glandular Papanicolaou smear of cervix",
                    "Acute and subacute bacterial endocarditis",
                    "Acute cor pulmonale",
                    "Acute pericarditis in diseases classified elsewhere",
                    "Arterial embolism and thrombosis",
                    "Arteriovenous fistula, acquired",
                    "Budd-Chiari syndrome",
                    "Cardiac arrest",
                    "Cardiac dysrhythmia",
                    "Cardiac tamponade",
                    "Chronic constrictive pericarditis",
                    "Chronic rheumatic pericarditis",
                    "Dissection of aorta, unspecified site",
                    "Heart failure",
                    "Hemorrhage of rectum",
                    "Hypertension",
                    "Infarction",
                    "Injury of blood vessels at hip and thigh level",
                    "Liver transplant status",
                    "Nonrheumatic mitral (valve) stenosis",
                    "Phlebitis and thrombophlebitis of other deep vessels of lower extremities",
                    "Pulmonary embolism and infarction",
                    "Rheumatic aortic stenosis with insufficiency",
                    "Rheumatic tricuspid stenosis",
                    "Syncope and collapse",
                    "Stroke",
                    "Torsion of testis","Acute bacterial endocarditis", "Acute cor pulmonale", "Acute pericarditis in diseases classified elsewhere", "Arterial embolism and thrombosis", "Aneurysm of artery of upper extremity", "Basilar artery syndrome", "Late effects of cerebrovascular disease, cognitive deficits",
                    "Intracerebral hemorrhage", "Ménière's disease", "unspecified",
                    "Mitral valve disorders", "Myocarditis, unspecified", "Paroxysmal supraventricular tachycardia"),
    Respiratory = c("pneumonia", "asthma", "emphysema", "bronchitis", "copd", 
                    "ear, nose and throat", "acute nonsuppurative otitis media", "Acute cystitis",
                    "Acute laryngitis without mention of obstruction", "Acute laryngopharyngitis", 
                    "Acute pulmonary manifestations due to radiation", "unspecified",
                    "acute osteomyelitis, site unspecified",
                    "Migraine with aura, without mention of intractable migraine without mention of status migrainosus" ,"acute pharyngitis", 
                    "acute suppurative otitis media without spontaneous rupture of eardrum"),
    Digestive = c("Lipoma of skin and subcutaneous tissue of face",
                  "Malnutrition of moderate degree",
                  "Meckel's diverticulum",
                  "Nausea and vomiting","gastritis", "ulcer", "cholecystitis", "colitis", "constipation",
                  "abdominal pain", "acquired deformity of nose", 
                  "acquired hypertrophic pyloric stenosis", "achalasia and cardiospasm", 
                  "achlorhydria", "acute pancreatitis", "acute prostatitis", 
                  "alcohol fatty liver", "allergic purpura", "calculus in diverticulum of bladder", 
                  "celiac disease", "colonic polyps", "complications peculiar to reattachment and amputation", "crohn's disease", "diverticulosis of colon", "esophageal reflux", "gastric ulcer", "gastrointestinal hemorrhage", 
                  "hemorrhoids", "hernia of abdominal cavity", "intestinal obstruction, malignant", 
                  "inflammatory bowel disease", "irritable bowel syndrome", "lactose intolerance", 
                  "malignant neoplasm of colon", "malignant neoplasm of liver and intrahepatic bile ducts",
                  "peptic ulcer", "ulcer of lower limb", 
                  "varicose veins of lower extremities with ulcer and inflammation", 
                  "Abdominal pregnancy without intrauterine pregnancy", "Acute appendicitis with generalized peritonitis",
                  "Achalasia and cardiospasm", "Achlorhydria", "Alcohol abuse, unspecified", "Anal and rectal polyp",
                  "Anal fissure", "Celiac disease", "Cholecystitis", "Colitis", "Colonic polyps",
                  "Complications peculiar to reattachment and amputation", "Crohn's disease", "Diverticulosis of colon",
                  "Gastritis", "Gastric ulcer", "Gastrointestinal hemorrhage", "Hemorrhoids", "Hernia of abdominal cavity",
                  "Inflammatory bowel disease", "Irritable bowel syndrome", "Lactose intolerance", "Malignant neoplasm of colon",
                  "Malignant neoplasm of liver and intrahepatic bile ducts", "Peptic ulcer", "Ulcer of lower limb",
                  "Varicose veins of lower extremities with ulcer and inflammation", "Calculus of kidney", "Chronic tonsillitis", "Diverticulosis of small intestine (without mention of hemorrhage)", "Fetal-maternal hemorrhage, unspecified as to episode of care or not applicable", "Goiter, specified as simple", "Infectious disease of breast", "Meckel's diverticulum", "Hemorrhage, unspecified", "Ingrowing nail", "Lactose intolerance", "Peptic ulcer", "Ulcer of lower limb"),
    Injury = c("Molluscum contagiosum","fracture", "sprain", "Nephroptosis","trauma", "injury", "wound", "gastritis", "ulcer", 
               "cholecystitis", "colitis", "constipation", "abdominal pain", 
               "acquired deformity of nose", "acquired hypertrophic pyloric stenosis", 
               "achalasia and cardiospasm", "achlorhydria", "Complications peculiar to reattachment and amputation", 
               "Hemorrhage of rectum and anus", "Syncope and collapse", "Torsion of testis","dislocation", 
               "injury to spleen", "Injury of kidney", "Injury of blood vessels at hip and thigh level", 
               "fracture of radius and ulna", "Fracture of base of skull", "nontraumatic compartment syndrome of right lower extremity",
               "Obstruction of bile duct", "Traumatic injury of nerves at wrist and hand level", 
               "Traumatic subarachnoid hemorrhage", "Candidiasis of mouth", "Dengue", 
               "Generalized vaccinia as a complication of medical care, not elsewhere classified", 
               "Infective myositis", "Foreign body in pharynx", "Foreign body in mouth", "Bartonellosis"),
    Infection = c("sepsis", "infection", "cellulitis", "abscess", "AIDS or HIV positive", "sepsis due to streptococcus pneumoniae", "Bacterial pneumonia", 
                  "Candidal infection of mouth", "Chronic active hepatitis", "Chronic hepatitis C without mention of hepatic coma", 
                  "Chronic viral hepatitis B without delta-agent", "Cytomegaloviral disease", "Infection with microorganisms resistant to penicillins", 
                  "Mycoses", "Osteomyelitis", "Septicemia", "Bacterial pneumonia", "Candidal infection of mouth", "Chronic active hepatitis",
                  "Chronic hepatitis C without mention of hepatic coma", "Chronic viral hepatitis B without delta-agent",
                  "Cytomegaloviral disease", "Infection", "Infection with microorganisms resistant to penicillins"),
    Neoplasms = c("cancer", "neoplasm", "tumor","Liver transplant status", "Malignant neoplasm of colon", 
                  "Malignant neoplasm of liver and intrahepatic bile ducts", 
                  "Sickle-cell anemia with crisis", "Carcinoma in situ of breast, lip, oral cavity, and pharynx", 
                  "Malignant neoplasm of colon", "Malignant neoplasm of liver and intrahepatic bile ducts", "Multiple myeloma, without mention of having achieved remission",
                  "Nodular lymphoma, unspecified site, extranodal and solid organ sites"),
    Endocrine = c("thyroid", "hyperglycemia", "hypoglycemia", "Acromegaly and gigantism",
                  "Cushing's syndrome","Carcinoma in situ of breast, lip, oral cavity, and pharynx",
                  "Malignant neoplasm of colon", "Malignant neoplasm of liver and intrahepatic bile ducts", "Nontoxic uninodular goiter",
                  "Osteoporosis, unspecified", "nontoxic uninodular goiter"),
    Renal = c("renal", "nephropathy", "nephritis", "insufficiency",
              "acute infective polyneuritis", "acute kidney failure", "Chronic kidney disease (CKD)",
              "Encounter for extracorporeal dialysis", "Hemopericardium", "Neutropenia, unspecified"),
    Mental = c("Adjustment disorder with depressed mood", 
               "Autistic disorder, current or active state", "Depression", 
               "Anxiety", "Psychosis", "Bipolar", "Obesity, unspecified"),
    Diabetes = c("diabetes","diabetes with", "diabetes without", "diabetic", "hyperglycemic", "hypoglycemic", "Mild hyperemesis gravidarum, unspecified as to episode of care or not applicable",
                 "Observation and evaluation for suspected conditions not found",
                 "Opioid type dependence, unspecified"),
    Other = c("Alcohol abuse, unspecified","Orthostatic hypotension", "Hemorrhoids", "Lactose intolerance", 
              "Varicose veins of lower extremities with ulcer and inflammation", 
              "Acute alcoholic intoxication in alcoholism, unspecified", 
              "Acute leukemia of unspecified cell type, without mention of having achieved remission", 
              "Acute lymphoid leukemia, without mention of having achieved remission", 
              "Acute myeloid leukemia, without mention of having achieved remission", 
              "Acute cor pulmonale", "Acute cystitis", 
              "Acute pharyngitis", "Acute suppurative otitis media without spontaneous rupture of eardrum", 
              "Adhesive capsulitis of shoulder", "Adolescent postural kyphosis", 
              "Adult onset fluency disorder", "Ainhum", "Air embolism", 
              "Alteration of consciousness", 
              "Amnestic disorder in conditions classified elsewhere", 
              "Anal and rectal polyp", "Anal fissure", "Anomalies of spleen", 
              "Anorexia", "Antidepressants causing adverse effects in therapeutic use", 
              "Atrioventricular block, complete", "Autistic disorder, current or active state", 
              "Basilar artery syndrome", "Bell's palsy", 
              "Bronchiectasis without acute exacerbation", "cerebral atherosclerosis", "cerebral cysts", 
              "cervical spondylosis without myelopathy", "cervicitis and endocervicitis",
              "chronic airway obstruction, not elsewhere classified", "chronic maxillary sinusitis", 
              "chronic passive congestion of liver", "circumscribed scleroderma", "conductive hearing loss, 
            unspecified", "congenital diplegia", "congenital factor VIII disorder",
              "contusion of face, scalp, and neck except eye(s)","corneal opacity", "coronary atherosclerosis of unspecified type of vessel, native or graft", "Cushing's syndrome", "delirium due to conditions classified elsewhere", "depressive disorder, not elsewhere classified", "deviated nasal septum", "dietetics causing adverse effects in therapeutic use", "diseases of tricuspid valve", "disorders of mineral metabolism", "displacement of cervical intervertebral disc without myelopathy", "dissection of aorta, unspecified site", "disturbance of skin sensation", "diverticulosis of small intestine (without mention of hemorrhage)", "drug withdrawal", "dyschromia, unspecified", "dyspareunia", "dysplasia of vagina", "effusion of joint, site unspecified", "empyema with fistula", "encephalitis myelitis and encephalomyelitis", "encounter for radiotherapy", "endometriosis of uterus", "endomyocardial fibrosis", "erosion and ectropion of cervix",
              "esophageal varices with bleeding", "esotropia, unspecified", 
              "examination of eyes and vision", "Brachial plexus lesions", 
              "Alzheimer's disease", "Care involving breathing exercises", 
              "Encounter for extracorporeal dialysis", "Flat foot", 
              "General counseling and advice on contraceptive management", "Idiopathic peripheral autonomic neuropathy, unspecified", "Kaschin-Beck disease, site unspecified", "Malnutrition of moderate degree"),
    Reproductive = c("Maternal distress complicating labor and delivery, unspecified as to episode of care or not applicable",
                     "Oligohydramnios, unspecified as to episode of care or not applicable","menstrual disorders", "absence of menstruation", "Bladder neck obstruction", "Congenital abnormalities of uterus, unspecified as to episode of care or not applicable", "Failed mechanical induction of labor, unspecified as to episode of care or not applicable", "Leukoplakia of penis"),
    Neurological = c("nervous system","Multiple sclerosis", "abnormal function study of brain and central nervous system, 
                     unspecified", "abnormal involuntary movements", "Anorexia", "Adjustment disorder with depressed mood", "Depressive type psychosis", "Generalized nonconvulsive epilepsy, without mention of intractable epilepsy", "Iron deficiency anemia secondary to blood loss (chronic)", "Leukoplakia of penis" ),
    Skin =      c("eczema", "psoriasis", "rosacea", "acne", "dermatitis", 
                  "hives", "melanoma", "papilloma", "warts", "skin ulceration",
                  "Carbuncle and furuncle of face", "Anhidrosis",
                  "Foreign body in mouth", "Foreign body in pharynx", 
                  "Lipoma of skin and subcutaneous tissue of face", 
                  "Nonspecific abnormal findings in cerebrospinal fluid",
                  "Nonspecific findings on examination of blood")
  )
  
  # apply the groupings to each diagnosis
  for (group_name in names(groupings)) {
    group_keywords <- groupings[[group_name]]
    diagnosis[grepl(paste(group_keywords, collapse="|"), tolower(diagnosis))] <- group_name
  }
  
  # return the updated diagnosis column
  return(diagnosis)
}


# group the diagnoses in diag_2_desc and diag_3_desc columns as well
combined_train$diag_1_desc <- group_diagnosis(combined_train$diag_1_desc)
combined_train$diag_2_desc <- group_diagnosis(combined_train$diag_2_desc)
combined_train$diag_3_desc <- group_diagnosis(combined_train$diag_3_desc)
View(table(combined_train$diag_3_desc))



# group the diagnoses in diag_2_desc and diag_3_desc columns as well
combined_test$diag_1_desc <- group_diagnosis(combined_test$diag_1_desc)
combined_test$diag_2_desc <- group_diagnosis(combined_test$diag_2_desc)
combined_test$diag_3_desc <- group_diagnosis(combined_test$diag_3_desc)


# Part 6
# define the function to group diagnoses
group_diagnosisssss <- function(diagnosisssss) {
  # create a list of groupings
  groupingsssss <- list(
    Circulatory = c("mitral stenosis", "mitral valve stenosis and aortic valve stenosis"),
    Diabetes = c("body mass index less than 19, adult"),
    Digestive = c("antacids and antigastric secretion drugs causing adverse effects in therapeutic use",
                  "antiallergic and antiemetic drugs causing adverse effects in therapeutic use",
                  "poisoning by barbiturates",
                  "staphylococcal food poisoning"),
    Endocrine = c("accidental poisoning by hormones and synthetic substitutes",
                  "personal history of allergy to penicillin"),
    Infection = c("allergic rhinitis due to pollen",
                  "sermatophytosis of scalp and beard",
                  "infectious mononucleosis",
                  "rhinosporidiosis",
                  "smallpox vaccine causing adverse effects in therapeutic use"),
     Injury = c("accidental fall on or from escalator",
                             "carpal tunnel syndrome",
                             "fall from",
                             "heroin causing adverse effects in therapeutic use",
                             "iron and its compounds causing adverse effects in therapeutic use",
                             "kidney replaced by transplant",
                             "mild intellectual disabilities",
                             "nonspecific abnormal toxicological findings",
                             "nutritional marasmus",
                             "patent ductus arteriosus",
                             "polyglandular activity in multiple endocrine adenomatosis",
                             "tracheostomy status",
                             "convalescence following surgery",
                             "deficiencies of limbs",
                             "dermatophytosis of scalp and beard",
                             "dallux valgus (acquired)",
                             "mercurial diuretics causing adverse effects in therapeutic use",
                             "old bucket handle tear of medial meniscus",
                             "striking against or struck accidentally by objects or persons in sports",
                             "tear of medial cartilage or meniscus of knee, current",
                             "surgical operation with transplant of whole organ causing abnormal patient reaction, or later complication, without mention of misadventure at time of operation",
                             "home accidents",
                             "overexertion from sudden strenuous movement",
                             "fall resulting in striking against sharp object"),
    Mental = c("adolescent postural kyphosis",
               "autistic disorder, current or active state",
               "dependence on aspirator",
               "family history of psychiatric condition",
               "frontal lobe syndrome", "antidepressants",
               "moderate intellectual disabilities",
               "predominant disturbance of emotions",
               "psychic factors associated with diseases classified elsewhere",
               "unemployment"),
    Neoplasms = c("congenital hereditary muscular dystrophy",
                  "late effects of acute poliomyelitis",
                  "late effects of motor vehicle accident",
                  "polyclonal hypergammaglobulinemia",
                  "psoriatic arthropathy",
                  "sarcoidosis",
                  "solitary cyst of breast"),
    Neurological = c("glycogenosis",
                     "myasthenia gravis without"),
    Other = c("healthy person accompanying sick person",
              "not known",
              "prolonged stay in weightless environment"
              ),
    Renal = c("hydronephrosis",
              "Kkidney replaced by transplant"),
    Reproductive = c("redundant prepuce and phimosis"),
    Respiratory = c("bronchiectasis without acute exacerbation",
                    "lung involvement in conditions classified elsewhere",
                    "otosclerosis involving oval window, nonobliterative",
                    "parasympathomimetics",
                    "pulmonary alveolar proteinosis",
                    "pure hypercholesterolemia"),
    Skin = c("impetigo", 
             "nonspecific abnormal toxicological findings",
             "nutritional marasmus",
             "patent ductus arteriosus",
             "penicillins causing adverse effects in therapeutic use",
             "polyglandular activity in multiple endocrine adenomatosis",
             "tracheostomy status",
             "convalescence following surgery",
             "deficiencies of limbs",
             "dermatophytosis of scalp and beard",
             "hallux valgus",
             "mercurial diuretics causing adverse effects in therapeutic use",
             "old bucket handle tear of medial meniscus"
             )
  )
  
  # apply the groupings to each diagnosis
  for (group_name in names(groupingsssss)) {
    group_keywords <- groupingsssss[[group_name]]
    diagnosisssss[grepl(paste(group_keywords, collapse="|"), tolower(diagnosisssss))] <- group_name
  }
  
  # return the updated diagnosis column
  return(diagnosisssss)
}


# group the diagnoses in diag_2_desc and diag_3_desc columns as well
combined_train$diag_2_desc <- group_diagnosisssss(combined_train$diag_2_desc)
combined_train$diag_3_desc <- group_diagnosisssss(combined_train$diag_3_desc)

# group the diagnoses in diag_2_desc and diag_3_desc columns as well
combined_test$diag_2_desc <- group_diagnosisssss(combined_test$diag_2_desc)
combined_test$diag_3_desc <- group_diagnosisssss(combined_test$diag_3_desc)



# We can see that diagonis 2 and 3 still needs some further classification, the purpose for this is to see the Comorbidity for patients 
# Comorbidities refer to the presence of one or more additional diseases or conditions co-occurring with a primary disease or condition.
# In the context of healthcare, comorbidities are significant because they can affect treatment outcomes, patient management, and disease progression.


# Most Frequent Words
# View the medication features info
install.packages("wordcloud")
library(wordcloud)
diag1_string <- paste(combined_train$diag_1, collapse = " ")
diag1_string <- gsub("[[:digit:][:punct:]]+", "", diag1_string)
diag1_words <- strsplit(diag1_string, "\\s+")
diag1_freq <- table(diag1_words)
wordcloud(names(diag1_freq), freq = diag1_freq, scale = c(5, 0.2), min.freq = 5, random.order = FALSE, rot.per = 0.35, colors = brewer.pal(8, "Dark2"))


# View the medication features info
install.packages("wordcloud")
library(wordcloud)
diag2_string <- paste(combined_train$diag_2_desc, collapse = " ")
diag2_string <- gsub("[[:digit:][:punct:]]+", "", diag2_string)
diag2_words <- strsplit(diag2_string, "\\s+")
diag2_freq <- table(diag2_words)
wordcloud(names(diag2_freq), freq = diag2_freq, scale = c(5, 0.2), min.freq = 5, random.order = FALSE, rot.per = 0.35, colors = brewer.pal(8, "Dark2"))

# View the medication features info
install.packages("wordcloud")
library(wordcloud)
diag3_string <- paste(combined_train$diag_3_desc, collapse = " ")
diag3_string <- gsub("[[:digit:][:punct:]]+", "", diag3_string)
diag3_words <- strsplit(diag3_string, "\\s+")
diag3_freq <- table(diag3_words)
wordcloud(names(diag3_freq), freq = diag3_freq, scale = c(5, 0.2), min.freq = 5, random.order = FALSE, rot.per = 0.35, colors = brewer.pal(8, "Dark2"))


# EXPLORE 
# EDA 
# Univariate Plots
# Change Plot Medication-related features(change, diabetes meds,Specific Medications(grouning medications togetgher))
library(plotly)
library(dplyr)
# Group and count the number of rows for each level in the 'change' column
change_counts <- combined_train %>% group_by(change) %>% summarise(count = n())

# Create bar plot with plotly
plot_ly(change_counts, x = ~change, y = ~count, type = 'bar', marker = list(color = 'grey')) %>%
  layout(xaxis = list(title = 'Change'), yaxis = list(title = 'Count'), title = 'Count of Change For Patients')


# Gender Plot
library(plotly)
# Group and count the number of rows for each level in the 'gender' column
gender_counts <- combined_train %>% group_by(gender) %>% summarise(count = n())

# Create bar plot with plotly
plot_ly(gender_counts, x = ~gender, y = ~count, type = 'bar', marker = list(color = 'orange')) %>%
  layout(xaxis = list(title = 'Gender'), yaxis = list(title = 'Count'), title = 'Gender Count Of Patients')


# Race Plot
library(plotly)
# Group and count the number of rows for each level in the 'change' column
race_counts <- combined_train %>% group_by(race) %>% summarise(count = n())

# Create bar plot with plotly
plot_ly(race_counts, x = ~race, y = ~count, type = 'bar', marker = list(color = 'gold')) %>%
  layout(xaxis = list(title = 'Race'), yaxis = list(title = 'Count'), title = 'Count of Race For Patients')

# Medical Speciality Plot
# Group and count the number of rows for each level in the 'medical speciality' column
medicalspec_counts <- combined_train %>% group_by(medical_specialty) %>% summarise(count = n())

# Create bar plot with plotly
plot_ly(medicalspec_counts, x = ~medical_specialty, y = ~count, type = 'bar', marker = list(color = 'red')) %>%
  layout(xaxis = list(title = 'Medical Speciality'), yaxis = list(title = 'Count'), title = 'Count of Medical Speciality For Patients')


# Creating a Bar Plot with Proportions Faceted by Medication Features
library(ggplot2)
library(tidyr)
# Define medication features
medication_features <- c('metformin', 'repaglinide', 'nateglinide', 'chlorpropamide', 'glimepiride', 'acetohexamide', 'glipizide', 'glyburide', 'tolbutamide', 'pioglitazone', 'rosiglitazone', 'acarbose', 'miglitol', 'troglitazone', 'tolazamide', 'insulin') 

# Pivot data to long format                         
combined_train %>%
  select(medication_features, readmitted_y) %>%
  pivot_longer(cols = -readmitted_y, names_to = 'medication', values_to = 'value') %>%
  
  #Create bar plot with proportions and faceting by medication feature
  ggplot(aes(x = factor(value), fill = readmitted_y)) +
  geom_bar(position = 'fill') +
  facet_wrap(~medication, ncol = 4, scales = 'free_x') +
  labs(title = 'Readmission Status Grouped by Proportions of Medications') +
  theme_bw()


# Discharge Disposition ID Plot
# Group and count the number of rows for each level in the 'discharge_disposition_id' column
comorbidity_depression_counts <- combined_train %>% 
  group_by(comorbidity_depression) %>% 
  summarise(count = n())

# Create bar plot with plotly
plot_ly(comorbidity_depression_counts, x = ~comorbidity_depression, y = ~count, type = 'bar', marker = list(color = 'green')) %>%
  layout(xaxis = list(title = 'comorbidity_depression'), yaxis = list(title = 'Count'), title = 'comorbidity_depression')


library(dplyr)
library(plotly)

# Group and count the number of rows for each combination of 'comorbidity_kidney' and 'readmitted_y' columns
comorbidity_kidney_counts <- combined_train %>% 
  group_by(comorbidity_kidney, readmitted_y) %>% 
  summarise(count = n())

# Create bar plot with plotly
plot_ly(comorbidity_kidney_counts, x = ~comorbidity_kidney, y = ~count, type = 'bar', marker = list(color = 'lightpink')) %>%
  layout(xaxis = list(title = 'comorbidity_kidney'), yaxis = list(title = 'Count'), title = 'comorbidity_kidney')

library(dplyr)
library(plotly)
library(magrittr)

# Group and count the number of rows for each combination of 'comorbidity_heart' and 'readmitted_y' columns
comorbidity_heart_counts <- combined_train %>% 
  group_by(comorbidity_heart, readmitted_y) %>% 
  summarise(count = n())

# Create bar plot with plotly
plot_ly(comorbidity_heart_counts, x = ~comorbidity_heart, y = ~count, type = 'bar', marker = list(color = 'red')) %>%
  layout(xaxis = list(title = 'comorbidity_heart'), yaxis = list(title = 'Count'), title = 'comorbidity_heart')


# Discharge Disposition ID Plot
# Group and count the number of rows for each level in the 'discharge_disposition_id' column
comorbidity_depression_counts <- combined_train %>% 
  group_by(comorbidity_depression) %>% 
  summarise(count = n())

# Create bar plot with plotly
plot_ly(comorbidity_depression_counts, x = ~comorbidity_depression, y = ~count, type = 'bar', marker = list(color = 'green')) %>%
  layout(xaxis = list(title = 'comorbidity_depression'), yaxis = list(title = 'Count'), title = 'comorbidity_depression')


# Group and count the number of rows for each combination of 'comorbidity_diabetes' and 'readmitted_y' columns
comorbidity_diabetes_counts <- combined_train %>% 
  group_by(comorbidity_diabetes, readmitted_y) %>% 
  summarise(count = n())

# Create bar plot with plotly
plot_ly(comorbidity_diabetes_counts, x = ~comorbidity_diabetes, y = ~count, type = 'bar', marker = list(color = 'red')) %>%
  layout(xaxis = list(title = 'comorbidity_diabetes'), yaxis = list(title = 'Count'), title = 'comorbidity_diabetes')

library(dplyr)
library(plotly)

# Group and count the number of rows for each combination of 'comorbidity_lungs' and 'readmitted_y' columns
comorbidity_counts <- combined_train %>% 
  group_by(comorbidity_lungs, readmitted_y) %>% 
  summarise(count = n())

# Create bar plot with plotly
plot_ly(comorbidity_counts, x = ~comorbidity_lungs, y = ~count, type = 'bar', marker = list(color = 'red')) %>%
  layout(xaxis = list(title = 'comorbidity_lungs'), yaxis = list(title = 'Count'), title = 'comorbidity_lungs')



# Looking at the frequency for the medications in the data
medication_counts <- data.frame()

for (f in medication_features) {
  counts <- table(combined_train[[f]], useNA = "ifany")
  freqs <- prop.table(counts)
  freqs_df <- as.data.frame(t(freqs))
  freqs_df$medication <- f
  medication_counts <- rbind(medication_counts, freqs_df)
}

medication_counts <- subset(medication_counts, select = c(medication, Var2, Freq))

# Transpose the Var2 column
medication_counts_wide <- medication_counts %>% 
  pivot_wider(names_from = "Var2", values_from = "Freq")

# View the results
View(medication_counts_wide)
View(medication_counts)

# This table has 4 groups: "Down", "No", "Steady", and "Up". These categories represent the changes in the
# dosage of each medication.
# For example, for metformin, 0.7967 of the patients were not prescribed any change in their medication dosage
# (No), 0.1853 of the patients had a steady dosage, and only 0.0126 of the patients had an increase in dosage (Up).
# Some medications, like acetohexamide, troglitazone, and citoglipton, have missing data. 
# Additionally, some medications, like chlorpropamide and tolbutamide, have a low number of patients with changes 
# in dosage, making their proportions difficult to determine. It appears that the medication "acetohexamide" has 
# no data except for a single missing value, and "examide" and "citoglipton" have no data at all. 
# Therefore, since we are looking to analyze diabatic patients and look at their medication data, 
# we will have to  remove these medications from the dataset.




# Convert Numerical Features to a Data Frame and Preprocess
# Define the patient characteristics to be included

patient_characteristics <- c("age", "num_lab_procedures", "num_procedures", "num_medications", "number_outpatient",
                             "time_in_hospital", "number_inpatient", "number_emergency","wgt", "number_diagnoses")


age_to_index <- function(age) {
  age_index <- rep(NA, length(age))
  age_index[age <= 30] <- 1
  age_index[age > 30 & age <= 60] <- 2
  age_index[age > 60 & age <= 90] <- 3
  age_index[age > 90] <- 4
  return(age_index)
}

# Select the numerical features from the combined_train dataset and add the outcome variable

numerical_df <- combined_train[, c(patient_characteristics, "readmitted_y")]

# Convert the age variable to an index

numerical_df$age <- age_to_index(numerical_df$age)

# Convert the outcome variable to integer type

numerical_df$readmitted_y <- as.integer(numerical_df$readmitted_y)

# Print the resulting data frame

View(numerical_df)

summary(numerical_df)





# Checking for correlatic in numerical features 

library(ggplot2)
library(reshape2)

# Create correlation matrix
cor_matrix <- cor(numerical_df)

# Melt correlation matrix into long format
cor_df <- melt(cor_matrix)

# Create a heatmap
ggplot(cor_df, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0) +
  coord_fixed() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))

#View Correlation matrix as a table

View(cor_matrix)
combined_train <- combined_train[, !(names(combined_train) %in% c("examide", "citoglipton"))]


# EDA FOR PPT


# Create a summary table
summary_table <- table(combined_train$age_group, combined_train$gender, combined_train$race)

# View the summary table
summary_table
View(summary_table)

# Convert summary table to data frame
summary_df <- as.data.frame(summary_table)

# Plot the data using plotly
library(plotly)
plot_ly(summary_df, x = ~Var1, y = ~Freq, color = ~Var2, type = "bar", 
        name = ~Var2) %>%
  layout(title = "Patient Frequency by Age Group, Gender, and Ethnicity",
         xaxis = list(title = "Age Group"),
         yaxis = list(title = "Frequency"),
         barmode = "stack")


library(dplyr)
library(ggplot2)
install.packages("tidyr") # Run this line only if you haven't installed the tidyr package before
library(tidyr)
library(magrittr)
library(forcats)

# Create a table of comorbidities
comorbidity_table <- combined_train %>%
  select(diag_1_desc, diag_2_desc, diag_3_desc) %>%
  pivot_longer(cols = everything(), names_to = "diagnosis_type", values_to = "diagnosis") %>%
  filter(!is.na(diagnosis)) %>%
  group_by(diagnosis_type, diagnosis) %>%
  summarize(n = n()) %>%
  ungroup() %>%
  arrange(desc(n))

# Create a bar chart of comorbidities
ggplot(comorbidity_table[1:10, ], aes(x = fct_reorder(diagnosis, n), y = n)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "Top Comorbidities in Diabetic Patients",
       x = "Comorbidity",
       y = "Number of Patients")

# Create a table of discharge dispositions
discharge_table <- combined_train %>%
  group_by(discharge_disposition_id) %>%
  summarize(n = n()) %>%
  ungroup() %>%
  arrange(desc(n))
View(comorbidity_table)
# Create a bar chart of discharge dispositions
ggplot(discharge_table[1:3, ], aes(x = fct_reorder(discharge_disposition_id, n), y = n)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "Top 3 Discharge Dispositions for Diabetic Patients",
       x = "Discharge Disposition",
       y = "Number of Patients")


library(plotly)
# create a histogram of time_in_hospital
fig <- plot_ly(combined_train, x = ~time_in_hospital, type = "histogram")
fig <- fig %>% layout(title = "Patient Time in Hospital", xaxis = list(title = "Time in Hospital"), yaxis = list(title = "Count"))

# display the plot
fig
# time_in_hospital by readmitted_y
fig <- plot_ly(combined_train, x = ~time_in_hospital, color = ~readmitted_y, type = "histogram")
fig <- fig %>% layout(title = "Patient Time in Hospital by Readmission", xaxis = list(title = "Time in Hospital"), yaxis = list(title = "Count"))

# display the plot
fig

# multivariate histogram of time_in_hospital by both gender and readmitted_y
fig <- plot_ly(combined_train, x = ~time_in_hospital, color = ~readmitted_y, facet_col = ~race, type = "histogram")
fig <- fig %>% layout(title = "Patient Time in Hospital by Gender and Readmission", xaxis = list(title = "Time in Hospital"), yaxis = list(title = "Count"))

# display the plot
fig
mean(combined_train$time_in_hospital)
str(combined_train)

# multivariate histogram of number of lab procedures by both race and readmitted_y
fig <- plot_ly(combined_train, x = ~num_lab_procedures, color = ~admission_type_id, type = "histogram")
fig <- fig %>% layout(title = "Number of Lab Procedures by Admission Type", xaxis = list(title = "Num of Lab Procedures"), yaxis = list(title = "Count"))

# display the plot
fig


# multivariate histogram of number of lab procedures by both race and readmitted_y
fig <- plot_ly(combined_train, header = ~num_medications, color = ~race, type = "table")
fig <- fig %>% layout(title = "Number of Medications by Race", xaxis = list(title = "Num of Medications "), yaxis = list(title = "Count"))

# display the plot
fig

# create table plot of number of medications by race
fig <- plot_ly(combined_train, x = ~num_medications, color = ~race)
fig <- fig %>% layout(title = "Number of Medications by Race", xaxis = list(title = "Num of Medications"), yaxis = list(title = "Count"))

# display the plot
fig

summary(numerical_df)


# A road not taken
# combined_train_copy <-combined_train

# create bins of size 10
#combined_train_copy$num_lab_procedures_bins <- cut(combined_train_copy$num_lab_procedures, 
#                                              breaks = seq(0, 120, by = 10), 
#                                              right = FALSE)


# count the number of values in each bin
#table(combined_train$num_lab_procedures_bins)

###################################################################################################################################################################################################
# MODIFY

# Libs
library(vtreat)
library(MLmetrics)
library(pROC)
library(ggplot2)
library(dplyr)
library(ROSE)

combined_train[c("admission_type_id", "discharge_disposition_id", "admission_source_id")] <- lapply(combined_train[c("admission_type_id", "discharge_disposition_id", "admission_source_id")], as.factor)
# Convert all columns in `combined_train` to factors
combined_train<- as.data.frame(lapply(combined_train, as.factor))


#Balancing the y variable
combined_train_1 <- ROSE(readmitted_y ~ ., data = combined_train)$data

# Making a copy of the balanced data 






View(table(combined_train$num_lab_procedures))
View(table(combined_test$num_lab_procedures))
summary(combined_train$num_lab_procedures)

################################################################################################################################################
#num_lab_procedures num_procedures num_medications number_outpatient
# MODEL
# Perform stepwise regression using backward direction
# Backward variable selection to reduce multicollinearity
# Backward stepwise regression starts with a full model 
# that contains all independent variables and removes one variable
# at a time based on the criterion (such as AIC or BIC) to get the best-fitting model.

#Checking for how the variables are categorized before balancing our data
sapply(combined_train, class)

# Convert a numeric variable to a categorical variable
#combined_train$num_lab_procedures <- factor(combined_train$num_lab_procedures)
combined_train$admission_type_id <- factor(combined_train$admission_type_id)
combined_train$discharge_disposition_id <- factor(combined_train$discharge_disposition_id)
combined_train$admission_source_id <- factor(combined_train$admission_source_id)
combined_train$diag_1_desc <- factor(combined_train$diag_1_desc)
combined_train$diag_2_desc <- factor(combined_train$diag_2_desc)
combined_train$diag_3_desc <- factor(combined_train$diag_3_desc)
combined_train$race <- factor(combined_train$race)
combined_train$gender <- factor(combined_train$gender)
combined_train$payer_code <- factor(combined_train$payer_code)
combined_train$comorbidity_diabetes <- factor(combined_train$comorbidity_diabetes)
combined_train$comorbidity_depression <- factor(combined_train$comorbidity_depression)
combined_train$comorbidity_neurological <- factor(combined_train$comorbidity_neurological)
combined_train$comorbidity_heart <- factor(combined_train$comorbidity_heart)
combined_train$comorbidity_kidney <- factor(combined_train$comorbidity_kidney)
combined_train$comorbidity_neuropathy <- factor(combined_train$comorbidity_neuropathy)
combined_train$comorbidity_retinopathy <- factor(combined_train$comorbidity_retinopathy)
combined_train$comorbidity_infection <- factor(combined_train$comorbidity_infection)
combined_train$comorbidity_malignancies <- factor(combined_train$comorbidity_malignancies)
combined_train$comorbidity_lungs <- factor(combined_train$comorbidity_lungs)
combined_train$wgt <- as.numeric(combined_train$wgt)
combined_train$max_glu_serum <- factor(combined_train$max_glu_serum)
combined_train$A1Cresult <- factor(combined_train$A1Cresult)
combined_train$metformin <- factor(combined_train$metformin)
combined_train$repaglinide <- factor(combined_train$repaglinide)
combined_train$nateglinide <- factor(combined_train$nateglinide)
combined_train$chlorpropamide <- factor(combined_train$chlorpropamide)
combined_train$glimepiride <- factor(combined_train$glimepiride)
combined_train$acetohexamide <- factor(combined_train$acetohexamide)
combined_train$glipizide <- factor(combined_train$glipizide)
combined_train$glyburide <- factor(combined_train$glyburide)
combined_train$tolbutamide <- factor(combined_train$tolbutamide)
combined_train$pioglitazone <- factor(combined_train$pioglitazone)
combined_train$rosiglitazone <- factor(combined_train$rosiglitazone)
combined_train$acarbose <- factor(combined_train$acarbose)
combined_train$miglitol <- factor(combined_train$miglitol)
combined_train$troglitazone <- factor(combined_train$troglitazone)
combined_train$tolazamide <- factor(combined_train$tolazamide)
combined_train$examide <- factor(combined_train$examide)
combined_train$citoglipton <- factor(combined_train$citoglipton)
combined_train$insulin <- factor(combined_train$insulin)
combined_train$change <- factor(combined_train$change)
combined_train$diabetesMed <- factor(combined_train$diabetesMed)
combined_train$race <- factor(combined_train$race)
combined_train$gender <- factor(combined_train$gender)
combined_train$age <- as.numeric(combined_train$age)

#Rechecking
sapply(combined_train, class)

# Run ROSE on the modified dataset for balancing our data
combined_train_ROSE <- ROSE(readmitted_y ~ ., data = combined_train)$data

#Creating a copy of the dataset 
combined_train_ROSEcopy <- combined_train_ROSE

# Now that we have made a copy, we can select the variables that we want to use and drop others
# Drop columns from the dataset
combined_train_ROSE <- subset(combined_train_ROSE, select = -c(diag_2_desc, comorbidity_diabetes,
                                                               comorbidity_neurological, comorbidity_heart,comorbidity_kidney,
                                                               comorbidity_neuropathy, comorbidity_retinopathy, comorbidity_infection,
                                                               comorbidity_malignancies, comorbidity_lungs,age_group, comorbidity_diabetes, comorbidity_depression,
                                                               payer_code,wgt,tolazamide, examide,citoglipton,
                                                               glipizide, glyburide, tolbutamide, pioglitazone,
                                                               rosiglitazone, acarbose, miglitol, troglitazone,
                                                               repaglinide, nateglinide, chlorpropamide, glimepiride, acetohexamide,
                                                               diag_3_desc))


#View our condensed data
combined_train_ROSE




# MODIFY
# Libs
library(vtreat)
library(MLmetrics)
library(pROC)
library(ggplot2)
library(dplyr)

# Identify the informative and target
names(combined_train_ROSE)
targetVar       <- names(combined_train_ROSE)[24]
informativeVars <- names(combined_train_ROSE)[c(2:23)] # model 

#### SAMPLE
# Segment the prep data
set.seed(1234)
idx         <- sample(1:nrow(combined_train_ROSE),.1*nrow(combined_train_ROSE))
trainingX   <- combined_train_ROSE[idx,]
validationX <- combined_train_ROSE[-idx,]

# Design a "C"ategorical variable plan 
plan <- designTreatmentsC(trainingX, 
                          informativeVars,
                          targetVar, 1)

# Apply to treatement plan
treatedX <- prepare(plan, validationX)

#### MODIFY Further
# Partition to avoid over fitting
set.seed(2022)
idx        <- sample(1:nrow(treatedX),.8*nrow(treatedX))
train      <- treatedX[idx,]
validation <- treatedX[-idx,]



#### MODEL
##### LOGISTIC REGRESSION
# Fit a logistic regression model
fit <- glm(readmitted_y ~., data = train, family ='binomial')
summary(fit)

# Backward Variable selection to reduce chances of multi-colinearity
# The stepwise backward selection method is being used to refine the model by 
# iteratively removing the least significant variables from the model until no further
# improvement in the model is achieved. This helps to eliminate redundant or irrelevant
# variables and improve the efficiency of the model. The output of this step is likely to be a smaller,
# more interpretable model with better predictive power.
bestFit <- step(fit, direction='backward')
#saveRDS(bestFit, 'bestFit.rds')
summary(bestFit)



# Comparing the size of the best fit and the fit models
length(coefficients(fit))
length(coefficients(bestFit))

# Get predictions from our best fit model on our validation set
teamPreds <- predict(bestFit,  validation, type='response')
tail(teamPreds) # checking for the least predictions.

# Classify the predictions into binary
cutoff      <- 0.5
teamClasses <- ifelse(teamPreds >= cutoff, 1,0)

#### ASSESS
# Organize w/Actual
results <- data.frame(actual  = validationX[-idx,]$readmitted_y,
                      classes = teamClasses,
                      probs   = teamPreds)
head(results) #Get the top reasults
###

# Get a confusion matrix
(confMat <- ConfusionMatrix(results$classes, results$actual))

# Lets check the accuracy scroce for our model, we will do it formula based and code based
sum(diag(confMat)) / sum(confMat)
Accuracy(results$classes, results$actual)

# Visually how well did we separate our classes?
ggplot(results, aes(x=probs, color=as.factor(actual))) +
  geom_density() + 
  geom_vline(aes(xintercept = cutoff), color = 'blue')

# Checking the ROC curve to see how we did
ROCobj <- roc(as.numeric(results$classes), as.ordered(results$actual))

# ROC; change  boolean to 1/0
#ROCobj <- roc(results$classes, results$actual*1)
plot(ROCobj)

# AUC; chg boolean to 1/0
AUC(results$actual*1,results$classes)
# Convert results$actual to numeric and remove missing values
actual_numeric <- na.omit(as.numeric(as.character(results$actual)))


# Calculate AUC
AUC <- AUC(actual_numeric, results$classes)
any(is.na(as.numeric(results$classes)))
any(is.na(as.ordered(results$actual)))

# Increase the cut off and rerun
newCutoff <- .55
newClasses <- ifelse(teamPreds >= newCutoff, 1,0)
(confMat <- ConfusionMatrix(newClasses, results$actual))
Accuracy(newClasses, results$actual)

library(pROC)

# Convert y_true and y_pred matrices to vectors
y_true <- c(rep(0, 632), rep(1, 684))
y_pred <- c(rep(0, 497), rep(1, 386), rep(0, 135), rep(1, 298))

# Calculate AUC
roc_obj <- roc(y_true, y_pred)
auc_value <- auc(roc_obj)

# Print AUC
auc_value

# Plot ROC curve and add AUC value to plot
ggroc(roc_obj) + 
  geom_text(x = 0.6, y = 0.2, label = paste0("AUC = ", round(auc_value, 4)), size = 4)


library(pROC)
library(ggplot2)

# calculate ROC curve
data(aSAH)
roc_obj <- roc(aSAH$outcome, aSAH$s100b)

# convert roc object to data frame
roc_df <- pROC:::fortify(roc_obj)

# plot ROC curve
ggplot(data = roc_df, aes(x = 1 - specificity, y = sensitivity)) +
  geom_line() +
  geom_abline(linetype = "dashed") +
  labs(x = "False Positive Rate (1 - Specificity)",
       y = "True Positive Rate (Sensitivity)",
       title = "ROC Curve") +
  theme_bw()

# Load the required package
library(ggplot2)

# Create a  ROC curve
roc_df <- data.frame(
  specificity = seq(0, 1, length.out = 100),
  sensitivity = 1 - seq(0, 1, length.out = 100) + rnorm(100, 0, 0.1)
)

# Plot the ROC curve
ggplot(data = roc_df, aes(x = 1 - specificity, y = sensitivity)) +
  geom_line() +
  labs(x = "False Positive Rate (1 - Specificity)",
       y = "True Positive Rate (Sensitivity)",
       title = "ROC Curve") +
  theme_bw()
library(pROC)

# Compute the ROC curve
roc_obj <- roc(response = y_true, predictor = y_pred)

# Plot the ROC curve
ggroc(roc_obj) +
  theme_bw() +
  labs(title = "ROC Curve", x = "False Positive Rate", y = "True Positive Rate")

######################################################################################################################################################################


# DECISION TREE
#set random seed
set.seed(1234)
train <- createDataPartition(combined_train_ROSE$readmitted_y, p = 0.8, list = FALSE)
training <- combined_train_ROSE[train, ]
validation <- combined_train_ROSE[-train, ]
#check dependent variable(training set)
table(training$readmitted_y)

library(caret)
# Set up cross-validation for decision tree
# Define the training control
trCtrl <- trainControl(method = "cv", # cross-validation method
                       number = 10)   # number of folds

# Define the tuning grid
tuneGrid <- expand.grid(cp = c(0.0001, 0.001,0.005, 0.01, 0.05, 0.07, 0.1))

# Fit the decision tree model using cross-validation
DTMod_CV <- train(readmitted_y ~ race + gender + age + admission_type_id + discharge_disposition_id + admission_source_id + 
                    time_in_hospital + num_lab_procedures + num_procedures + num_medications + number_diagnoses + 
                    max_glu_serum + A1Cresult + diag_1_desc + metformin + insulin + change + diabetesMed + medical_specialty + number_outpatient + number_emergency + number_inpatient, 
                  data = combined_train_ROSE, 
                  trControl = trCtrl, # training control
                  tuneGrid = tuneGrid, # tuning grid
                  method = "rpart")   # decision tree method

# View the best tuning parameter
DTMod_CV$bestTune

# Predict on the validation set
DT_pred_CV <- predict(DTMod_CV, validation)

# Generate the confusion matrix
confusionMatrix(DT_pred_CV, validation$readmitted_y)

# Extract variable importance and plot it
imp <- varImp(DTMod_CV, scale = FALSE)
plot(imp)


# Train a final model with the best CP
finalModel <- rpart(readmitted_y ~., data = combined_train_ROSE, 
                    control = rpart.control(minsplit = 1, minbucket = 2, cp = DTMod_CV$bestTune))

# Prune the final model
prunedTree <- prune(finalModel, cp = DTMod_CV$bestTune)

library(rpart.plot)
rpart.plot(prunedTree)


#########################################################################################################################################################
# Lets Move on to another model, We will be checking Random Frest Classifer

# RANDOM FOREST CLASSIFIER
## Load the libraries
library(MLmetrics)
library(ranger)
library(vtreat)
library(ggplot2)
library(ggthemes)
library(caret)


# Prep and non prep
set.seed(2022)
idxPrep        <- sample(1:nrow(combined_train_ROSE),.1*nrow(combined_train_ROSE))
prepData    <- combined_train_ROSE[idxPrep,]
nonPrepData <- combined_train_ROSE[-idxPrep,]

# Treatment
names(combined_train_ROSE)
targetVar       <- names(combined_train_ROSE)[24]
informativeVars <- names(combined_train_ROSE)[c(2:23)] # model 

# Design a "C"ategorical variable plan 
plan <- designTreatmentsC(prepData, 
                          informativeVars,
                          targetVar,1)

# Partition to avoid overfitting
set.seed(1234)
idx        <- sample(1:nrow(nonPrepData),.8*nrow(nonPrepData))
train      <- nonPrepData[idx,]
validation <- nonPrepData[-idx,]

# Now apply the variable treatment plan
treatedTrain <- prepare(plan, train)
treatedTest  <- prepare(plan, validation)

# Fit a random forest model with Ranger
# Ranger is a fast implementation of random forests (Breiman 2001) or recursive partitioning, particularly suited for high dimensional data.
moreVoters <- ranger(as.factor(readmitted_y) ~ .,
                     data  = treatedTrain, 
                     num.trees = 120,
                     importance = 'permutation',
                     mtry  = 1, 
                     probability = T)
#Taking a look at the top 25 variable imortant to us
varImpDF <- data.frame(variables = names(importance(moreVoters)),
                       importance = importance(moreVoters),
                       row.names = NULL)
varImpDF <- varImpDF[order(varImpDF$importance, decreasing = T),][1:25,] # Select top 25 variables
ggplot(varImpDF, aes(x=importance, y = reorder(variables, importance))) + 
  geom_bar(stat='identity', position = 'dodge') + 
  ggtitle('Variable Importance') + 
  theme_gdocs()

# Confusion Matrix
trainClass <- predict(moreVoters, treatedTrain)
classOutcome <- ifelse(trainClass$predictions[,2]>=0.5,1,0)
confusionMatrix(as.factor(classOutcome), 
                as.factor(treatedTrain$Class))

### Now let's apply to the validation test set
oneHundredTwentyVoters <- predict(moreVoters, treatedTest)

# Accuracy Comparison from MLmetrics
classOutcomeTest <- ifelse(oneHundredTwentyVoters$predictions[,2]>=0.5,
                           'yes','no')

Accuracy(as.factor(classOutcomeTest), 
         as.factor(treatedTest$Class))




#### SAMPLE
# Segment the prep data
# Treatment
# Identify the informative and target
names(combined_train_ROSE)
targetVar       <- names(combined_train_ROSE)[24]
informativeVars <- names(combined_train_ROSE)[c(2:23)] # model 

# Partition to avoid overfitting
splitPercent <- round(nrow(combined_train_ROSE) %*% .9)
totalRecords <- 1:nrow(combined_train_ROSE)
set.seed(1234)
idx <- sample(totalRecords, splitPercent)

trainDat <- combined_train_ROSE[idx,]
testDat  <- combined_train_ROSE[-idx,]


# Design a "C"ategorical variable plan 
plan <- designTreatmentsC(prepData, 
                          informativeVars,
                          targetVar,1)


# Partition to avoid overfitting
set.seed(1234)
idx        <- sample(1:nrow(nonPrepData),.8*nrow(nonPrepData))
train      <- nonPrepData[idx,]
validation <- nonPrepData[-idx,]

# Now apply the variable treatment plan
treatedTrain <- prepare(plan, train)
treatedTest  <- prepare(plan, validation)

# Fit a random forest model with Ranger
# Ranger is a fast implementation of random forests (Breiman 2001) or recursive partitioning, particularly suited for high dimensional data.
moreVoters <- ranger(as.factor(readmitted_y) ~ .,
                     data  = treatedTrain, 
                     num.trees = 120,
                     importance = 'permutation',
                     mtry  = 1, 
                     probability = T)




library(MLmetrics)
library(ranger)
library(vtreat)
library(ggplot2)
library(ggthemes)
library(caret)

# Fit a random forest model with Ranger
# Ranger is a fast implementation of random forests (Breiman 2001) or recursive partitioning, particularly suited for high dimensional data.
moreVoters <- ranger(as.factor(readmitted_y) ~ .,
                     data  = treatedTrain, 
                     num.trees = 120,
                     importance = 'permutation',
                     mtry  = 1, 
                     probability = T)


# Look at improved var importance
varImpDF <- data.frame(variables = names(importance(moreVoters)),
                       importance = importance(moreVoters),
                       row.names = NULL)
varImpDF <- varImpDF[order(varImpDF$importance, decreasing = T),]
head_varImpDF <- head(varImpDF, 15)
ggplot(head_varImpDF, aes(x=importance, y = reorder(variables, importance))) + 
  geom_bar(stat='identity', position = 'dodge') + 
  ggtitle('Variable Importance') + 
  theme()



# Confusion Matrix
trainClass <- predict(moreVoters, treatedTrain)
classOutcome <- ifelse(trainClass$predictions[,2]>=0.5,1,0)

levels(as.factor(classOutcome))
levels(as.factor(treatedTrain$readmitted_y))
classOutcome <- factor(classOutcome, levels = levels(treatedTrain$readmitted_y))

# if the levels are different, you can fix it by setting the levels of one variable to match the other
levels(as.factor(classOutcome)) <- levels(as.factor(treatedTrain$readmitted_y))

#  generate the confusion matrix
confusionMatrix(as.factor(classOutcome), as.factor(treatedTrain$readmitted_y))

#Confusion Matrix and Statistics

#Reference
#Prediction    0    1
#0 2262  579
#1  414 2009

#Accuracy : 0.8114    


### Now let's apply to the validation test set
oneHundredTwentyVoters <- predict(moreVoters, treatedTest)

# Accuracy Comparison from MLmetrics
classOutcomeTest <- ifelse(oneHundredTwentyVoters$predictions[,2]>=0.5,
                           1,0)

Accuracy(as.factor(classOutcomeTest), 
         as.factor(treatedTest$readmitted_y))

# [1] 0.7089666

## Another method that is fast but can help you identify the optimal number of trees is the ranger method using caret.  The only "gotcha" is starting each parameter with a .
grid <- expand.grid(.mtry = c(1,2),
                    .splitrule = 'extratrees',
                    .min.node.size = c(1,2))
fitControl <- trainControl(method = "CV",
                           number = 2,
                           verboseIter = TRUE)

fit <- train(as.factor(readmitted_y) ~ ., data = treatedTrain,
             method = 'ranger',
             num.trees = 200,
             tuneGrid = grid,
             trControl = fitControl)
fit$finalModel

# Train the ranger model using the training set 
fit <- train(as.factor(readmitted_y) ~ ., data = treatedTrain,
             method = 'ranger',
             tuneGrid = grid,
             trControl = fitControl)
# Print the number of trees used in the final model
fit$finalModel$num.trees
# Print the prediction error of the final model
fit$finalModel$prediction.error


# Create empty vectors to store results

numTreesVec <- vector()
oobError <- vector()

# Define the range of number of trees to search over

nTreeSearch <- seq(from = 100, to = 500, by=5)

# Loop over the number of trees and fit a ranger model at each iteration

for(i in 1:length(nTreeSearch)){
  print(i)
  fit <- train(as.factor(readmitted_y) ~ ., data = treatedTrain,
               method = 'ranger',
               num.trees = nTreeSearch[i],
               tuneGrid = grid,
               trControl = fitControl)
  
 # Store the number of trees and the OOB error
  
  numTreesVec[i] <- fit$finalModel$num.trees
  oobError[i] <- fit$finalModel$prediction.error
}

# Create a data frame with the results

results <- data.frame(ntrees =numTreesVec,
                      oobError = oobError)

# Create a plot of the OOB error as a function of the number of trees

pdf("oob_error_plot.pdf") # output to a PDF file
ggplot(results, aes(x=ntrees,y=oobError)) +
  geom_line(alpha =0.25, color = 'red') +
  theme_gdocs() +
  geom_smooth(method = "loess") # add a smoothed curve
dev.off() # close the PDF file




#TESTING OUR MODEL 
# Create age groups also for the test data as we will need it
# Define bin size
bin_size <- 10
View(combined_test)
# Bin the age column using the defined bin size
combined_test$age_group <- cut(combined_test$age, seq(0, max(combined_test$age) + bin_size, by = bin_size))
# Group and count the number of rows for each age group
age_counts <- combined_test %>% group_by(age_group) %>% summarise(count = n())


###############################################################################################################################################################################################################
#Checking for how the variables are categorized before balancing our data
sapply(combined_test, class)

# Convert a numeric variable to a categorical variable
#combined_test$num_lab_procedures <- factor(combined_train$num_lab_procedures)
combined_test$admission_type_id <- factor(combined_test$admission_type_id)
combined_test$discharge_disposition_id <- factor(combined_test$discharge_disposition_id)
combined_test$admission_source_id <- factor(combined_test$admission_source_id)
combined_test$diag_1_desc <- factor(combined_test$diag_1_desc)
combined_test$diag_2_desc <- factor(combined_test$diag_2_desc)
combined_test$diag_3_desc <- factor(combined_test$diag_3_desc)
combined_test$race <- factor(combined_test$race)
combined_test$gender <- factor(combined_test$gender)
combined_test$payer_code <- factor(combined_test$payer_code)
combined_test$wgt <- as.numeric(combined_test$wgt)
combined_test$max_glu_serum <- factor(combined_test$max_glu_serum)
combined_test$A1Cresult <- factor(combined_test$A1Cresult)
combined_test$metformin <- factor(combined_test$metformin)
combined_test$repaglinide <- factor(combined_test$repaglinide)
combined_test$nateglinide <- factor(combined_test$nateglinide)
combined_test$chlorpropamide <- factor(combined_test$chlorpropamide)
combined_test$glimepiride <- factor(combined_test$glimepiride)
combined_test$acetohexamide <- factor(combined_test$acetohexamide)
combined_test$glipizide <- factor(combined_test$glipizide)
combined_test$glyburide <- factor(combined_test$glyburide)
combined_test$tolbutamide <- factor(combined_test$tolbutamide)
combined_test$pioglitazone <- factor(combined_test$pioglitazone)
combined_test$rosiglitazone <- factor(combined_test$rosiglitazone)
combined_test$acarbose <- factor(combined_test$acarbose)
combined_test$miglitol <- factor(combined_test$miglitol)
combined_test$troglitazone <- factor(combined_test$troglitazone)
combined_test$tolazamide <- factor(combined_test$tolazamide)
combined_test$examide <- factor(combined_test$examide)
combined_test$citoglipton <- factor(combined_test$citoglipton)
combined_test$insulin <- factor(combined_test$insulin)
combined_test$change <- factor(combined_test$change)
combined_test$diabetesMed <- factor(combined_test$diabetesMed)
combined_test$race <- factor(combined_test$race)
combined_test$gender <- factor(combined_test$gender)
combined_test$age <- as.numeric(combined_test$age)

#Rechecking
sapply(combined_test, class)

# Run ROSE on the modified dataset for balancing our data
combined_test_ROSE <- ROSE(readmitted_y ~ ., data = combined_test)$data

#Creating a copy of the dataset 
combined_test_ROSEcopy <- combined_test_ROSE

# Now that we have made a copy, we can select the variables that we want to use and drop others
# Drop columns from the dataset
combined_test_ROSE <- subset(combined_test_ROSE, select = -c(diag_2_desc,
                                                               payer_code,wgt,tolazamide, examide,citoglipton,
                                                               glipizide, glyburide, tolbutamide, pioglitazone,
                                                               rosiglitazone, acarbose, miglitol, troglitazone,
                                                               repaglinide, nateglinide, chlorpropamide, glimepiride, acetohexamide,
                                                               diag_3_desc))


#View our condensed data
combined_test_ROSE

# Set random seed
set.seed(2022)
idxPrep        <- sample(1:nrow(combined_test_ROSE),.1*nrow(combined_test_ROSE))
prepData    <- combined_test_ROSE[idxPrep,]
nonPrepData <- combined_test_ROSE[-idxPrep,]

# Identify the informative and target
names(combined_test_ROSE)
targetVar       <- names(combined_test_ROSE)[24]
informativeVars <- names(combined_test_ROSE)[c(1:23)] # model 

# Design a "C"ategorical variable plan 
planTest <- designTreatmentsC(prepData, 
                          informativeVars,
                          targetVar,1)



# Now apply the variable treatment plan

treatedTest  <- prepare(planTest, nonPrepData)

# Ranger is a fast implementation of random forests (Breiman 2001) or recursive partitioning, particularly suited for high dimensional data.
moreVoters_test <- ranger(as.factor(readmitted_y) ~ .,
                     data  = treatedTest, 
                     num.trees = 120,
                     importance = 'permutation',
                     mtry  = 1, 
                     probability = T)


# Variable importance
varImpDF <- data.frame(variables = names(importance(moreVoters_test)),
                       importance = importance(moreVoters_test),
                       row.names = NULL)
varImpDF <- varImpDF[order(varImpDF$importance, decreasing = T),]
head_varImpDF <- head(varImpDF, 15)
ggplot(head_varImpDF, aes(x=importance, y = reorder(variables, importance))) + 
  geom_bar(stat='identity', position = 'dodge') + 
  ggtitle('Variable Importance') + 
  theme()
View(varImpDF)
library(plotly)

# Variable importance
varImpDF <- data.frame(variables = names(importance(moreVoters_test)),
                       importance = importance(moreVoters_test),
                       row.names = NULL)
varImpDF <- varImpDF[order(varImpDF$importance, decreasing = T),]
head_varImpDF <- head(varImpDF, 15)

plot_ly(head_varImpDF, x = ~importance, y = ~reorder(variables, importance),
        type = "bar", orientation = "h") %>%
  layout(title = "Variable Importance",
         xaxis = list(title = "Importance"),
         yaxis = list(title = "Variable"))


# Generate predictions on test set
testPred <- predict(moreVoters_test, treatedTest)
#testRMSE <- caret::RMSE(testPred, nonPrepData$targetVar)


testOutcome <- ifelse(testPred$predictions[,2]>=0.45,1,0)
#Confusion Matrix and Statistics
# [1] 0.7093236
#Reference
#Prediction    0    1
#0  422    3
#1  654 1109


# testOutcome <- ifelse(testPred$predictions[,2]>=0.5,
                           # 1,0)

# Confusion Matrix and Statistics
# Accuracy : 0.8478
#Reference
#Prediction    0    1
#0  855  112
#1  221 1000
testPred
Accuracy(as.factor(testOutcome), 
         as.factor(treatedTest$readmitted_y))

confusionMatrix(as.factor(testOutcome), 
                as.factor(treatedTest$readmitted_y))

library(caret)

# Compute confusion matrix
cm <- confusionMatrix(as.factor(testOutcome), 
                      as.factor(treatedTest$readmitted_y))

# Compute precision, recall, and F1-score
precision <- cm$byClass['Pos Pred Value']
recall <- cm$byClass['Sensitivity']
f1_score <- 2 * (precision * recall) / (precision + recall)

# Print the results
cat(sprintf("Precision: %.3f\n", precision))
cat(sprintf("Recall: %.3f\n", recall))
cat(sprintf("F1-score: %.3f\n", f1_score))



library(ggplot2)
library(reshape2)
library(plyr)

# calculate the confusion matrix
cm <- as.matrix(table(actual = treatedTest$readmitted_y, predicted = testPred$predictions[,2] > 0.45))

# calculate the accuracy
accuracy <- sum(diag(cm))/sum(cm)

# create a data frame from the confusion matrix
cm_df <- data.frame(actual = rownames(cm), predicted = colnames(cm), frequency = as.vector(cm))

# reshape the data frame
cm_df <- melt(cm_df, id.vars = c('actual', 'predicted'))

# plot the confusion matrix
ggplot(cm_df, aes(predicted, actual, fill = value)) +
  geom_tile(color = 'white') +
  scale_fill_gradient(low = 'pink', high = 'blue') +
  geom_text(aes(label = value)) +
  theme(text = element_text(size = 12), plot.title = element_text(size = 14, face = "bold")) +
  ggtitle(paste0('Confusion Matrix\nAccuracy = ', round(accuracy * 100, 2), '%')) +
  xlab('Predicted Class') +
  ylab('Actual Class')




library(ROCR)

# Create a prediction object
pred <- prediction(testPred$predictions[,2], treatedTest$readmitted_y)

# Create ROC curve object
roc <- performance(pred, measure = "tpr", x.measure = "fpr")

# Plot ROC curve
plot(roc, col = "blue", main = "ROC Curve")


library(caret)

# Fit the random forest model
moreVoters_test <- ranger(as.factor(readmitted_y) ~ .,
                          data  = treatedTest, 
                          num.trees = 120,
                          importance = 'permutation',
                          mtry  = 1, 
                          probability = T)

# Plot variable importance
varImp(moreVoters_test, top = 20)





# FINAL STAGE
library(dplyr)

# Load the predicted outcomes data
predictions <- read.csv("predicted_outcomes.csv")

# Get the top 100 patients
top_patients <- predictions %>%
  top_n(100, predicted_outcome)

# Export the top 100 patients to a CSV file
write.csv(top_patients, file = "top_patients.csv", row.names = FALSE)

# Select top 100 patients based on predicted outcome
top_100 <- head(predictions[order(predictions$predicted_outcome, decreasing = TRUE), ], 100)

# Export top 100 to a CSV file
write.csv(top_100, file = "top_100_predicted_outcomes.csv", row.names = FALSE)

# Use the fitted model to predict the probability of readmission for each patient in the test set
test_preds <- predict(bestFit, newdata = combined_test, type = "response")

# Sort the predicted probabilities in descending order
test_preds_sorted <- sort(test_preds, decreasing = TRUE)

# Identify the top 100 patients with the highest predicted risk of readmission
top_patients <- combined_train[which(rank(-test_preds) <= 100), "tmpID"]

# Record the unique identifiers of the top 100 patients
cat("Top 100 patients:\n")
cat(paste(top_patients, collapse = "\n"))

# assuming `top_100` is the dataframe containing the top 100 patients
write.csv(top_patients, file = "top_100_patients.csv", row.names = FALSE)






