' Author: Toyin Emmanuel
#' Date: Mar-23-2023
#' Purpose: Direct Mail Household EDA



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

# Next, we need to read in the in-house data as `households`
householdsData <- read.csv('https://raw.githubusercontent.com/kwartler/Hult_Visualizing-Analyzing-Data-with-R/main/BAN1_Case_Info/A1_Household_Direct_Mail/inHouse_EDA_10k.csv')

# Load additional datasets for analysis
donationsData <- read.csv("https://raw.githubusercontent.com/kwartler/Hult_Visualizing-Analyzing-Data-with-R/main/BAN1_Case_Info/A1_Household_Direct_Mail/DonationsData_training15K_studentVersion.csv")  # loads a dataset containing donation data
consumerData<- read.csv("https://raw.githubusercontent.com/kwartler/Hult_Visualizing-Analyzing-Data-with-R/main/BAN1_Case_Info/A1_Household_Direct_Mail/consumerData_training15K_studentVersion.csv")  # loads a dataset containing consumer data
magazineData <- read.csv("https://raw.githubusercontent.com/kwartler/Hult_Visualizing-Analyzing-Data-with-R/main/BAN1_Case_Info/A1_Household_Direct_Mail/magazineData_training15K_studentVersion.csv")  # loads a dataset containing magazine subscription data
politicalData <- read.csv("https://raw.githubusercontent.com/kwartler/Hult_Visualizing-Analyzing-Data-with-R/main/BAN1_Case_Info/A1_Household_Direct_Mail/politicalData_training15K_studentVersion.csv")  # loads a dataset containing political affiliation data


#################################################################

# EXPLORING THE INDIVIDUAL DATASETS 

# Checking the Structure of the Datasets
# Checks the structure of each dataset to see the variables (columns)
# and observations (rows)
# Check the structure of each dataset
str(householdsData)
str(donationsData)
str(consumerData)
str(magazineData)
str(politicalData)


# Summary Statistics of the Datasets
# Get summary statistics for each dataset
# Summary statistics for each dataset, including measures like minimum, maximum, and median values, 
# as well as the distribution of each variable
summary(householdsData)
summary(donationsData)
summary(consumerData)
summary(magazineData)
summary(politicalData)


# Viewing the First Few Rows of Each Dataset
# Checking the first few rows of each dataset to get a sense of what we are looking at
# View the first few rows of each dataset
head(householdsData)
head(donationsData)
head(consumerData)
head(magazineData)
head(politicalData)


# Checking for Missing Values
# Looks for missing values in each dataset, and returns
# the total number of missing values for each feature
# Check for missing values in each dataset
colSums(is.na(householdsData))
colSums(is.na(donationsData))
colSums(is.na(consumerData))
colSums(is.na(magazineData))
colSums(is.na(politicalData))


# Visualizing Missing Values
# Visualize the missing values in each dataset to plot and show 
# the proportion of missing values for each variable.
# Visualize missing values in each dataset
vis_miss(householdsData)
vis_miss(donationsData)
vis_miss(consumerData)
vis_miss(magazineData)
vis_miss(politicalData)


# Checking for Duplicate Rows
# Check for duplicate rows in each dataset
sum(duplicated(householdsData))
sum(duplicated(donationsData))
sum(duplicated(consumerData))
sum(duplicated(magazineData))
sum(duplicated(politicalData))
    
############################################################
# MERGING AND CLEANING THE DATASETS
# Merging the Datasets
# Merge the datasets using a left join on the tmpID variable, 
# and save the dataframe as merged_data
# Merge the data frames using a left join on tmpID
merged_data <- merge(householdsData, consumerData, by = 'tmpID', all.x = TRUE)
merged_data <- merge(merged_data, donationsData, by = 'tmpID', all.x = TRUE)
merged_data <- merge(merged_data, magazineData, by = 'tmpID', all.x = TRUE)
merged_data <- merge(merged_data, politicalData, by = 'tmpID', all.x = TRUE)

# View the merged data frame
head(merged_data)

# Counting Missing Values and Selecting Numeric Columns
# only the numeric columns from merged_data and saves the result as merged_num
# count the number of missing values in each column of merged_data
na_counts <- colSums(is.na(merged_data))

# select only the numeric columns from merged_data
merged_num <- merged_data[sapply(merged_data, is.numeric)]

# view the first five rows of merged_num
head(merged_num, n = 5)

# Calculating Coefficient of Variation and Cleaning Numeric Columns
# Calculating Coefficient of Variation
# calculates the coefficient of variation for each numeric column in merged_num,
# which is a measure of relative variability.
# print the coefficient of variation for each numeric column in merged_num
cat("The Coefficient_Of_Variation\n")
for (i in names(merged_num)) {
  coefficient_of_variation <- sd(merged_num[[i]])/mean(merged_num[[i]])
  cat(i, "|", round(coefficient_of_variation, 2), "\n")
}

# Cleaning Numeric Columns
# Removes the dollar sign from the columns and convert to numeric
# remove '$' sign and convert to float for specified columns in merged_data
merged_data$HomePurchasePrice <- as.numeric(gsub("\\$", "", merged_data$HomePurchasePrice))
merged_data$LandValue <- as.numeric(gsub("\\$", "", merged_data$LandValue))
merged_data$EstHomeValue <- as.numeric(gsub("\\$", "", merged_data$EstHomeValue))

# Cleaning Missing Values in the Merged Dataset
# Filling Missing Values in Specific Columns
# fill in missing values in specific columns of merged_data, either with the median value (for numeric columns),
# or with a specified value (for categorical columns).
# fill missing values in the 'HomePurchasePrice' column with the median
median_value <- median(merged_data$HomePurchasePrice, na.rm = TRUE)
merged_data$HomePurchasePrice[is.na(merged_data$HomePurchasePrice)] <- median_value

# count the number of occurrences of each value in the 'DwellingUnitSize' column
table(merged_data$DwellingUnitSize)

# fill missing values in the 'DwellingUnitSize' column with 'Unknown Dwelling'
merged_data$DwellingUnitSize[is.na(merged_data$DwellingUnitSize)] <- 'Unknown Dwelling'

# count the number of occurrences of each value in the updated 'DwellingUnitSize' column
table(merged_data$DwellingUnitSize)

# fill missing values in the 'MedianEducationYears' column with the median
median_value <- median(merged_data$MedianEducationYears, na.rm = TRUE)
merged_data$MedianEducationYears[is.na(merged_data$MedianEducationYears)] <- median_value

# fill missing values in the 'Investor' column with 'No'
merged_data$Investor[is.na(merged_data$Investor)] <- 'No'

# fill missing values in the 'EthnicDescription' column with 'Unknown Ethnicity'
merged_data$EthnicDescription[is.na(merged_data$EthnicDescription)] <- 'Unknown Ethnicity'

# fill missing values in the 'BroadEthnicGroupings' column with 'Unknown Ethnicity'
merged_data$BroadEthnicGroupings[is.na(merged_data$BroadEthnicGroupings)] <- 'Unknown Ethnicity'


# calculate the mode value for the 'PresenceOfChildrenCode' column
mode_value <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}
mode_value <- as.character(mode_value(merged_data$PresenceOfChildrenCode))

# replace missing values in the 'PresenceOfChildrenCode' column with the mode value
merged_data$PresenceOfChildrenCode[is.na(merged_data$PresenceOfChildrenCode)] <- mode_value

# replace missing values in the 'FinancialMagazineInHome' column with '0 financial magazine purchase'
merged_data$FinancialMagazineInHome[is.na(merged_data$FinancialMagazineInHome)] <- '0 financial magazine purchase'

# Removing Rows with Missing Values
# remove rows with missing values in the 'Age', 'Gender' & 'state' column
merged_data <- merged_data[!is.na(merged_data$Age), ]
merged_data <- merged_data[!is.na(merged_data$Gender), ]
merged_data <- merged_data[!is.na(merged_data$state), ]

# Final Cleaning Steps
# replace missing values in the 'FinancialMagazineInHome' column with '0 financial magazine purchase'
merged_data$FinancialMagazineInHome[is.na(merged_data$FinancialMagazineInHome)] <- '0 financial magazine purchase'


# specify the column names to fill missing values for
cols <- c('DonatestoAnimalWelfare', 'DonatestoArtsandCulture', 'DonatestoChildrensCauses', 'DonatestoHealthcare',
          'DonatestoInternationalAidCauses', 'DonatestoVeteransCauses', 'DonatestoHealthcare1',
          'DonatestoInternationalAidCauses1', 'DonatestoWildlifePreservation')

# loop through the specified columns and fill missing values with 'No'
for (col in cols) {
  merged_data[[col]][is.na(merged_data[[col]])] <- "No"
}

# fill missing values in the 'DonatestoWildlifePreservation' column with 'No'
merged_data$DonatestoWildlifePreservation[is.na(merged_data$DonatestoWildlifePreservation)] <- "No"

# fill missing values in the 'FamilyMagazineInHome' column with '0 family-oriented magazine purchase'
merged_data$FamilyMagazineInHome[is.na(merged_data$FamilyMagazineInHome)] <- "0 family-oriented magazine purchase"

# fill missing values in the 'FemaleOrientedMagazineInHome' column with '0 female magazine purchase'
merged_data$FemaleOrientedMagazineInHome[is.na(merged_data$FemaleOrientedMagazineInHome)] <- "0 female magazine purchase"

# fill missing values in the 'ReligiousMagazineInHome' column with '0 religious magazine purchase'
merged_data$ReligiousMagazineInHome[is.na(merged_data$ReligiousMagazineInHome)] <- "0 religious magazine purchase"

# fill missing values in the 'GardeningMagazineInHome' column with '0 gardening magazine purchase'
merged_data$GardeningMagazineInHome[is.na(merged_data$GardeningMagazineInHome)] <- "0 gardening magazine purchase"

# fill missing values in the 'CulinaryInterestMagazineInHome' column with '0 culinary magazine purchase'
merged_data$CulinaryInterestMagazineInHome[is.na(merged_data$CulinaryInterestMagazineInHome)] <- "0 culinary magazine purchase"

# fill missing values in the 'HealthFitnessMagazineInHome' column with '0 health and fitness magazine purchase'
merged_data$HealthFitnessMagazineInHome[is.na(merged_data$HealthFitnessMagazineInHome)] <- "0 health and fitness magazine purchase"

# fill missing values in the 'DoItYourselfMagazineInHome' column with '1 Do-It-Yourself magazine purchase'
merged_data$DoItYourselfMagazineInHome[is.na(merged_data$DoItYourselfMagazineInHome)] <- "1 Do-It-Yourself magazine purchase"

# fill missing values in other columns
merged_data$InterestinCurrentAffairsPoliticsInHousehold[is.na(merged_data$InterestinCurrentAffairsPoliticsInHousehold)] <- "Unknown"
merged_data$PartiesDescription[is.na(merged_data$PartiesDescription)] <- "Unknown"
merged_data$ReligionsDescription[is.na(merged_data$ReligionsDescription)] <- "No"
merged_data$LikelyUnionMember[is.na(merged_data$LikelyUnionMember)] <- "No"
merged_data$supportsAffordableCareAct[is.na(merged_data$supportsAffordableCareAct)] <- "Unknown"
merged_data$supportsGayMarriage[is.na(merged_data$supportsGayMarriage)] <- "Unknown"
merged_data$supportsGunControl[is.na(merged_data$supportsGunControl)] <- "Unknown"
merged_data$supportsTaxesRaise[is.na(merged_data$supportsTaxesRaise)] <- "Unknown"
merged_data$overallsocialviews[is.na(merged_data$overallsocialviews)] <- "Unknown"
merged_data$DonatestoConservativeCauses[is.na(merged_data$DonatestoConservativeCauses)] <- "No"
merged_data$DonatestoLiberalCauses[is.na(merged_data$DonatestoLiberalCauses)] <- "No

# fill missing values in the DonatestoLocalCommunity column with No
# fill missing values in the PoliticalContributerInHome column with 0 political contribution'
merged_data$PoliticalContributerInHome[is.na(merged_data$PoliticalContributerInHome)] <- "0 political contribution"

# fill missing values in the 'ReligiousContributorInHome' column with '0 religious contribution'
merged_data$ReligiousContributorInHome[is.na(merged_data$ReligiousContributorInHome)] <- "0 religious contribution"

# fill missing values in other columns
merged_data$BooksAudioReadinginHousehold[is.na(merged_data$BooksAudioReadinginHousehold)] <- "No"
merged_data$BuyerofAntiquesinHousehold[is.na(merged_data$BuyerofAntiquesinHousehold)] <- "No"
merged_data$BuyerofArtinHousehold[is.na(merged_data$BuyerofArtinHousehold)] <- "No"
merged_data$GeneralCollectorinHousehold[is.na(merged_data$GeneralCollectorinHousehold)] <- "No"
merged_data$HomeOffice[is.na(merged_data$HomeOffice)] <- "No"
merged_data$OtherPetOwner[is.na(merged_data$OtherPetOwner)] <- "No"
merged_data$HorseOwner[is.na(merged_data$HorseOwner)] <- "No"
merged_data$CatOwner[is.na(merged_data$CatOwner)] <- "No"
merged_data$DogOwner[is.na(merged_data$DogOwner)] <- "No"
merged_data$BusinessOwner[is.na(merged_data$BusinessOwner)] <- "No"
merged_data$HomeOwnerRenter[is.na(merged_data$HomeOwnerRenter)] <- "Unknown"
merged_data$UpscaleBuyerInHome[is.na(merged_data$UpscaleBuyerInHome)] <- "0 upscale merchandise purchase"
merged_data$MosaicZ4[is.na(merged_data$MosaicZ4)] <- "Unknown"
merged_data$BookBuyerInHome[is.na(merged_data$BookBuyerInHome)] <- "0 book purchases in home"

# Imputing Missing Values for Numeric Columns
# Our dataset is not 100% clean yet for analysis so we continue the preprocessing
# define function to calculate mode
mode_val <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# calculate mode of Networth column
mode_val <- as.character(mode_val(merged_data$NetWorth))

# fill missing values with mode
merged_data$NetWorth[is.na(merged_data$NetWorth)] <- mode_val

# impute median for Land Value
median_land_value <- median(merged_data$LandValue, na.rm = TRUE)
merged_data$LandValue[is.na(merged_data$LandValue)] <- median_land_value

# impute median for statefips
median_statefips <- median(merged_data$stateFips, na.rm = TRUE)
merged_data$stateFips[is.na(merged_data$stateFips)] <- median_statefips

# impute median for ISPSA
median_ispsa <- median(merged_data$ISPSA, na.rm = TRUE)
merged_data$ISPSA[is.na(merged_data$ISPSA)] <- median_ispsa

# impute median for EstHomeValue
median_EstHomeValue <- median(merged_data$EstHomeValue, na.rm = TRUE)
merged_data$EstHomeValue[is.na(merged_data$EstHomeValue)] <- median_EstHomeValue

# set missing values in county column to "Unknown"
merged_data$county[is.na(merged_data$county)] <- "Unknown"

# check for missing values
sum(is.na(merged_data))


# Exploratory Data Analysis (EDA)
# Performing some basic EDA to get a look and feel of our data

# check shape of the data
dim(merged_data)

# update Gender column values
merged_data$Gender[merged_data$Gender == "F"] <- "Female"
merged_data$Gender[merged_data$Gender == "M"] <- "Male"

# view the first few rows of the data
head(merged_data)

# create box plot for Age
boxplot(merged_data$Age, main="Box plot of Age")

# create histogram for Age
hist(merged_data$Age, main="Histogram of Age")

# create box plot for HomePurchasePrice by PresenceOfChildrenCode
library(ggplot2)
ggplot(merged_data, aes(x=PresenceOfChildrenCode, y=HomePurchasePrice)) +
  geom_boxplot() +
  labs(title="Box plot of Home Purchase Price by Presence of Children", x="Presence of Children", y="Home Purchase Price")

# create scatter plot for HomePurchasePrice by Age and PresenceOfChildrenCode
ggplot(merged_data, aes(x=Age, y=HomePurchasePrice, color=PresenceOfChildrenCode)) +
  geom_point() +
  labs(title="Scatter plot of Home Purchase Price by Age and Presence of Children", x="Age", y="Home Purchase Price")

# print correlation matrix
print("Correlation Matrix")
cor <- cor(merged_data[, sapply(merged_data, is.numeric)])
print(cor)
# create heatmap of correlation matrix
library(ggplot2)
library(reshape2)
melted_cor <- melt(cor)
ggplot(melted_cor, aes(x=Var1, y=Var2, fill=value)) +
  geom_tile() +
  scale_fill_gradient2(low="blue", mid="white", high="red", midpoint=0) +
  theme(axis.text.x = element_text(angle = 90)) +
  labs(title="Correlation Heatmap", x="", y="")

# Data Visualization
# Gender Distribution
df_Gender <- merged_data %>% count(Gender) %>% rename(count = n)

fig <- plot_ly(df_Gender, x = ~Gender, y = ~count, type = "bar", text = ~count) %>%
  plotly::layout(title = "Gender Distribution", xaxis = list(title = "Gender"), yaxis = list(title = "Count"))

fig


# Gender AVG Household Spend
# the average household spend by gender.
df_Gender_Spend <- aggregate(merged_data$y_householdSpend, list(Gender = merged_data$Gender), mean)
df_Gender_Spend <- df_Gender_Spend %>% rename(Avg_HouseholdSpend=`x`)

result <- df_Gender_Spend %>% mutate(Avg_HouseholdSpend = round(Avg_HouseholdSpend, ))

fig <- plot_ly(result, x = ~Gender, y = ~Avg_HouseholdSpend, type = "bar", 
               text = ~paste("$", Avg_HouseholdSpend), textposition = "inside",
               marker = list(color = ~Avg_HouseholdSpend, colorscale = 'fall'),
               name = "Mean Household Spend") %>%
  plotly::layout(title = list(text = "Gender AVG Household Spend", x = 0.5), xaxis = list(title = "Gender"), yaxis = list(title = "Mean Household Spend"))

fig

# EstHomeValue vs Home Purchase Price
# create data
library(ggplot2)
library(plotly)

# create scatter plot with ggplot2
gg <- ggplot(merged_data, aes(x = EstHomeValue, y = HomePurchasePrice)) + 
  geom_point() +
  labs(title = "EstHomeValue vs Home Purchase Price", x = "EstHomeValue", y = "Home Purchase Price")

# convert ggplot2 plot to plotly object
fig <- ggplotly(gg)

# display plotly chart
fig


ggplot(merged_data, aes(x = EstHomeValue, y = HomePurchasePrice)) +
  geom_point(alpha = 0.4, size = 1, color = "#2E8B57") +
  theme_minimal() +
  labs(title = "EstHomeValue vs Home Purchase Price", x = "EstHomeValue", y = "Home Purchase Price")

# Home Purchase Price by Presence of Children
# a box plot and scatter plot, respectively, to show the relationship between HomePurchasePrice and PresenceOfChildrenCode
# create box plot for HomePurchasePrice by PresenceOfChildrenCode
library(ggplot2)
library(plotly)
ggplot(merged_data, aes(x=PresenceOfChildrenCode, y=HomePurchasePrice)) +
  geom_boxplot() +
  labs(title="Box plot of Home Purchase Price by Presence of Children", x="Presence of Children", y="Home Purchase Price")
# create scatter plot for HomePurchasePrice by Age and PresenceOfChildrenCode
ggplot(merged_data, aes(x=Age, y=HomePurchasePrice, color=PresenceOfChildrenCode)) +
  geom_point() +
  labs(title="Scatter plot of Home Purchase Price by Age and Presence of Children", x="Age", y="Home Purchase Price")


# Map of Loyalty Program Members
# Visualization of Loyalty Program Members by Location
# Interactive Map of Loyalty Program Members by Location

# install and load the leaflet package
install.packages("leaflet")
library(leaflet)
# Group the data by location and count the number of loyalty program members
location <- merged_data %>%
  group_by(state, city, lat, lon) %>%
  summarise(Loyalty_Count = n())

# Create a leaflet map and add a tile layer
map <- leaflet(location) %>% 
  addTiles() 

# Add markers to the map for each location with tooltip displaying the loyalty count
map <- map %>% addCircleMarkers(data = location,
                                lng = ~lon, lat = ~lat, 
                                radius = ~sqrt(Loyalty_Count)*2, 
                                color = "deeppink", fillOpacity = 0.8, 
                                clusterOptions = markerClusterOptions(),
                                popup = ~paste("City: ", city, "<br>",
                                               "Loyalty Count: ", Loyalty_Count, "<br>"))
# Add a legend to the map
map <- map %>% addLegend("bottomright", 
                         colors = "deeppink", 
                         labels = "Loyalty Count", 
                         opacity = 1)  
# Add a title to the map
map <- map %>% addControl(html = "<h4>Map of Loyalty Program Members by Location</h4>", 
                            position = "topright")

# Display the map
map

# Bar Chart of Loyalty Program Members by State
# Group the data by state and count the number of loyalty program members
state_counts <- loyalty_counts %>%
  group_by(State) %>%
  summarise(Loyalty_Count = sum(Loyalty_Count))
# Plot a bar chart of loyalty program members by state, with color based on loyalty count
fig <- state_counts %>%
  plot_ly(x = ~State, y = ~Loyalty_Count, type = 'bar',
          marker = list(color = ~Loyalty_Count, colorscale = 'RdBu'),
          text = ~Loyalty_Count, textposition = 'outside') %>%
  plotly::layout(title = list(text = 'Loyalty Program Members by State', x = 0.5),
                 xaxis = list(title = 'State'),
                 yaxis = list(title = 'Loyalty Count'))
fig

# Customer Segmentation and Technographic Analysis

# Load the required packages

library(tidyverse)
library(cluster)

# Define the relevant attributes for segmentation

relevant_attributes <- c('Age', 'y_householdSpend', 'storeVisitFrequency')

# Define target segments using K-means clustering

X <- merged_data %>%
  select(all_of(relevant_attributes)) %>%
  as.matrix()

kmeans_model <- kmeans(X, centers = 5)

merged_data$segment <- kmeans_model$cluster

# Evaluate the segments
segments <- merged_data %>% group_by(segment)

for (segment in unique(merged_data$segment)) {
  segment_data <- subset(merged_data, segment == segment)
  
# examine purchase frequency, average order value, product preferences, etc.
  
  cat(sprintf("Segment %d:\n", segment))
  cat(sprintf("Average purchase frequency: %.2f\n", mean(segment_data$storeVisitFrequency)))
  cat(sprintf("Average order value: %.2f\n\n", mean(segment_data$y_householdSpend)))
}

# Refine the segments by iterating through the process of 
# segmentation and analysis to find the optimal segment definition that maximizes customer engagement and loyalty.

segments <- merged_data %>% group_by(segment)

# Create new columns to indicate if the household has a computer and a home office or not

merged_data$HasComputer <- ifelse(merged_data$ComputerOwnerInHome == "Yes", "Yes", "No")
merged_data$HasHomeOffice <- ifelse(merged_data$HomeOffice == "Yes", "Yes", "No")

# Filter the dataframe to include only the technographic variables of interest
tech_df <- merged_data[c('ISPSA', 'county', 'MosaicZ4', 'TelephonesFullPhone', 'HasComputer', 'HasHomeOffice')]

# Group the dataframe by the technographic variables and count the number of households in each group

tech_grouped <- tech_df %>%
  group_by(ISPSA, county, TelephonesFullPhone, HasComputer, HasHomeOffice) %>%
  summarise(HouseholdCount = n()) %>%
  ungroup()

# Sort the groups by household count in descending order

tech_grouped <- tech_grouped %>%
  arrange(desc(HouseholdCount))

# Print the top 10 technographic segments by household count

head(tech_grouped, 10)


# Identifying Top Customer Spend by County Using Technographic Variables

# Merge the technographic dataframe with the customer spend dataframe

merged_data_2 <- merge(tech_df, merged_data, by='county')

# Group the merged dataframe by the technographic variables and calculate the average customer spending for each group
spend_grouped <- merged_data_2 %>%
  group_by(county) %>%
  summarise(mean_spend = round(mean(y_householdSpend), )) %>%
  ungroup()

# Sort the groups by average customer spending in descending order

spend_grouped <- spend_grouped %>%
  arrange(desc(mean_spend))
# Print the top 10 technographic segments by average customer spending
head(spend_grouped, 10)

# Visualizing the top 10 technographic segments by average customer spending
library(plotly)

# Create a bar plot of the top 10 technographic segments by average customer spending
plot <- plot_ly(spend_grouped[1:10, ], x = ~county, y = ~mean_spend, type = 'bar',
                marker = list(color = ~mean_spend, colorscale = 'Viridis'),
                text = ~paste('$', format(mean_spend, nsmall = 2)),
                hoverinfo = 'text') %>%
  layout(title = list(text = 'Top 10 Technographic Segments by Average Customer Spending', x = 0.5),
         xaxis = list(title = 'County'),
         yaxis = list(title = 'Average Customer Spending'))

# Display the plot
plot


# Data Cleaning and Transformation 
# using gsub() to remove all non-numeric characters from the columns
merged_data$FamilyMagazineInHome <- gsub("\\D", "", merged_data$FamilyMagazineInHome)
merged_data$FemaleOrientedMagazineInHome <- gsub("\\D", "", merged_data$FemaleOrientedMagazineInHome)
merged_data$ReligiousMagazineInHome <- gsub("\\D", "", merged_data$ReligiousMagazineInHome)
merged_data$GardeningMagazineInHome <- gsub("\\D", "", merged_data$GardeningMagazineInHome)
merged_data$CulinaryInterestMagazineInHome <- gsub("\\D", "", merged_data$CulinaryInterestMagazineInHome)
merged_data$BookBuyerInHome <- gsub("\\D", "", merged_data$BookBuyerInHome)
merged_data$UpscaleBuyerInHome <- gsub("\\D", "", merged_data$UpscaleBuyerInHome)
merged_data$ReligiousContributorInHome <- gsub("\\D", "", merged_data$ReligiousContributorInHome)
#merged_data$PoliticalContributorInHome <- gsub("\\D", "", merged_data$PoliticalContributorInHome)
merged_data$FinancialMagazineInHome <- gsub("\\D", "", merged_data$FinancialMagazineInHome)
merged_data$HealthFitnessMagazineInHome <- gsub("\\D", "", merged_data$HealthFitnessMagazineInHome)


# Data Cleaning
# this is an iterative process as we want to make sure the variables are in good status for microsegmentation

# Replace missing values in overallsocialviews 

merged_data$overallsocialviews[merged_data$overallsocialviews == ""] <- "Unknown"

# Replace missing values in magazine ownership variables with 0 if empty

merged_data$FamilyMagazineInHome [merged_data$FamilyMagazineInHome == ""] <- 0
merged_data$ReligiousMagazineInHome <- ifelse(merged_data$ReligiousMagazineInHome == "", 0, merged_data$ReligiousMagazineInHome)
merged_data$FemaleOrientedMagazineInHome <- ifelse(merged_data$FemaleOrientedMagazineInHome == "", 0, merged_data$FemaleOrientedMagazineInHome)
merged_data$GardeningMagazineInHome <- ifelse(merged_data$GardeningMagazineInHome == "", 0, merged_data$GardeningMagazineInHome)
merged_data$CulinaryInterestMagazineInHome <- ifelse(merged_data$CulinaryInterestMagazineInHome == "", 0, merged_data$CulinaryInterestMagazineInHome)
merged_data$FinancialMagazineInHome <- ifelse(merged_data$FinancialMagazineInHome == "", 0, merged_data$FinancialMagazineInHome)
merged_data$DoItYourselfMagazineInHome <- ifelse(merged_data$DoItYourselfMagazineInHome == "", 0, merged_data$DoItYourselfMagazineInHome)

# Replace missing values in pet ownership variables with 'No' if empty

merged_data$DogOwner [merged_data$DogOwner == ""] <- "No"
merged_data$CatOwner [merged_data$CatOwner == ""] <- "No"
merged_data$OtherPetOwner [merged_data$OtherPetOwner == ""] <- "No"
merged_data$HorseOwner [merged_data$HorseOwner == ""] <- "No"

# Replace missing values in 'HomeOffice' with 'No' if empty

merged_data$HomeOffice [merged_data$HomeOffice == ""] <- "No"

# Replace missing values in 'BookBuyerInHome' and 'UpscaleBuyerInHome' with 0 if empty

merged_data$BookBuyerInHome[merged_data$BookBuyerInHome == ""] <- 0
merged_data$UpscaleBuyerInHome [merged_data$UpscaleBuyerInHome == ""] <- 0

# Replace missing values in 'BuyerofAntiquesinHousehold', 'BuyerofArtinHousehold', and 'GeneralCollectorinHousehold' with 'No' if empty

merged_data$BuyerofAntiquesinHousehold [merged_data$BuyerofAntiquesinHousehold == ""] <- "No"
merged_data$BuyerofArtinHousehold [merged_data$BuyerofArtinHousehold == ""] <- "No"
merged_data$GeneralCollectorinHousehold [merged_data$GeneralCollectorinHousehold == ""] <- "No"

# Replace missing values in donation variables with 'No' if empty

merged_data$DonatestoInternationalAidCauses [merged_data$DonatestoInternationalAidCauses  == ""] <- "No"
merged_data$DonatestoVeteransCauses [merged_data$DonatestoVeteransCauses  == ""] <- "No"
merged_data$DonatestoHealthcare1 [merged_data$DonatestoHealthcare1  == ""] <- "No"
merged_data$DonatestoInternationalAidCauses1 [merged_data$DonatestoInternationalAidCauses1  == ""] <- "No"
merged_data$DonatestoWildlifePreservation	 [merged_data$DonatestoWildlifePreservation	  == ""] <- "No"
merged_data$DonatestoAnimalWelfare [merged_data$DonatestoAnimalWelfare == ""] <- "No"
merged_data$DonatestoArtsandCulture [merged_data$DonatestoArtsandCulture  == ""] <- "No"
merged_data$DonatestoLiberalCauses <- ifelse(merged_data$DonatestoLiberalCauses == "", "No", merged_data$DonatestoLiberalCauses )
merged_data$DonatestoConservativeCauses <- ifelse(merged_data$DonatestoConservativeCauses == "", "No", merged_data$DonatestoConservativeCauses)

# Identifying and Replacing Empty Strings in the Dataset
# Loop through each column in the dataset and count the number of empty strings
# Print the number of empty strings in each column
for (col in names(merged_data)) {
  num_empty_strings <- sum(merged_data[[col]] == "")
  cat(sprintf("%s: %d empty strings\n", col, num_empty_strings))
}

# Data Cleaning - Filling in missing values
# Replace empty strings in specific columns with appropriate values
# Fill in empty strings with "Unknown"

merged_data$Investor	 [merged_data$Investor	  == ""] <- "No"
merged_data$BusinessOwner [merged_data$BusinessOwner	  == ""] <- "No"
merged_data$Healthcare[merged_data$Healthcare  == ""] <- "No"
#merged_data$Healthcare[merged_data$Healthcare  == ""] <- "No"
merged_data$DonatestoChildrensCauses <- ifelse(merged_data$DonatestoChildrensCauses == "", "No", merged_data$DonatestoChildrensCauses)

merged_data$supportsAffordableCareAct[merged_data$supportsAffordableCareAct == ""] <- "Unknown"
merged_data$supportsGayMarriage[merged_data$supportsGayMarriage == ""] <- "Unknown"
merged_data$supportsGunControl[merged_data$supportsGunControl == ""] <- "Unknown"
merged_data$supportsTaxesRaise[merged_data$supportsTaxesRaise == ""] <- "Unknown"
merged_data$LikelyUnionMember[merged_data$LikelyUnionMember== ""] <- "No"
merged_data$EthnicDescription[merged_data$EthnicDescription== ""] <- "Unknown Ethnicity"
merged_data$BroadEthnicGroupings[merged_data$BroadEthnicGroupings== ""] <- "Unknown Ethnicity"
merged_data$NetWorth[merged_data$NetWorth== ""] <- "$100000-249999"
merged_data$DwellingUnitSize[merged_data$DwellingUnitSize== ""] <- "Unknown Dwelling"
merged_data$HomeOwnerRenter[merged_data$HomeOwnerRenter== ""] <- "Unknown"
merged_data$MosaicZ4[merged_data$MosaicZ4== ""] <- "Unknown"
merged_data$ReligiousContributorInHome[merged_data$ReligiousContributorInHome== ""] <- 0
merged_data$DoItYourselfMagazineInHome[merged_data$DoItYourselfMagazineInHome== ""] <- 0
merged_data$DonatestoLocalCommunity[merged_data$DonatestoLocalCommunity== ""] <- "No"
merged_data$FinancialMagazineInHome[merged_data$FinancialMagazineInHome== ""] <- 0
merged_data$InterestinCurrentAffairsPoliticsInHousehold[merged_data$InterestinCurrentAffairsPoliticsInHousehold== ""] <- 0
merged_data$ReligiousMagazineInHome[merged_data$IReligiousMagazineInHome== ""] <- 0
merged_data$IReligionsDescription[merged_data$ReligionsDescription== ""] <- "Unknown"
merged_data$ReligiousContributorInHome[merged_data$ReligiousContributorInHome== ""] <- 0
merged_data$ReligionsDescription[merged_data$ReligionsDescription== ""] <- " Unknown"
merged_data$ReligiousMagazineInHome <- ifelse(merged_data$ReligiousMagazineInHome == "", 0, merged_data$ReligiousMagazineInHome)
merged_data$HealthFitnessMagazineInHome <- ifelse(merged_data$HealthFitnessMagazineInHome == "", 0, merged_data$HealthFitnessMagazineInHome)
merged_data$PoliticalContributerInHome[merged_data$PoliticalContributerInHome== ""] <- 0
merged_data$BooksAudioReadinginHousehold[merged_data$BooksAudioReadinginHousehold== ""] <- 0
merged_data$PresenceOfChildrenCode[merged_data$PresenceOfChildrenCode== ""] <- 0
merged_data$DonatestoHealthcare[merged_data$DonatestoHealthcare== ""] <- 0
merged_data$Gender[merged_data$Gender== ""] <- 0
#merged_data <- subset(merged_data, select = -c(GCulinaryInterestMagazineInHome, IReligionsDescription))

# Identifying and Replacing Empty Strings in the Dataset

# Loop through each column in the dataset and count the number of empty strings
# Print the number of empty strings in each column
for (col in names(merged_data)) {
  num_empty_strings <- sum(merged_data[[col]] == "")
  cat(sprintf("%s: %d empty strings\n", col, num_empty_strings))
}

# Now that we are done with all the data preprocessing, its time to start creating our micro-segments
# view the updated structure of the 'merged_data' data frame
str(merged_data)
View(merged_data)

#############################################
# MICRO-SEGMENTATION
#Micro-segment 1: Technologically Savvy Eco-Conscious Fashionistas

# Step One: Data manipulation and analysis
# Calculating the segment for Technologically Savvy Eco-Conscious Fashionistas
tech_eco_conscious_fashionistas <- merged_data %>%
  filter(ResidenceHHGenderDescription == 'Female Only Household',
         HomeOwnerRenter == 'Likely Homeowner',
         is.na(overallsocialviews) | overallsocialviews == 'Unknown',
         storeVisitFrequency > 1,
         (GardeningMagazineInHome > 0 | CulinaryInterestMagazineInHome > 0 | HealthFitnessMagazineInHome > 0),
         ComputerOwnerInHome == 'Yes')
# Calculating the average store visit, number of customers, average household spend, and segment for Technologically Savvy Eco-Conscious Fashionistas
store_visit_freq <- round(mean(tech_eco_conscious_fashionistas$storeVisitFrequency), 0)
num_customers <- nrow(tech_eco_conscious_fashionistas)
avg_household_spend <- round(mean(tech_eco_conscious_fashionistas$y_householdSpend), 0)
segment <- round(mean(tech_eco_conscious_fashionistas$segment), 0)


# Subset Selection and Aggregation
tech_eco_conscious_fas <- merged_data %>%
  filter(ResidenceHHGenderDescription == 'Female Only Household',
         HomeOwnerRenter == 'Likely Homeowner',
         is.na(overallsocialviews) | overallsocialviews == 'Unknown',
         storeVisitFrequency > 1,
         (GardeningMagazineInHome > 0 | CulinaryInterestMagazineInHome > 0 | HealthFitnessMagazineInHome > 0),
         ComputerOwnerInHome == 'Yes') %>%
  select(Age, y_householdSpend, storeVisitFrequency, segment) %>%
  group_by(segment) %>%
  aggregate(cbind(store_visit_freq_mean = storeVisitFrequency, 
                  store_visit_freq_sd = storeVisitFrequency, 
                  num_customers = Age, 
                  avg_household_spend_mean = y_householdSpend, 
                  avg_household_spend_sd = y_householdSpend) ~ segment, 
            data = ., 
            FUN = function(x) c(mean = mean(x), sd = sd(x)))
print(head(tech_eco_conscious_fas))

#Step Two:  Obtain meaningful insights
# Printing the results

cat('Results for Technologically Savvy Eco-Conscious Fashionistas:\n')
cat('----------------------------------------------------------\n')
cat('Average store visit:', store_visit_freq, '\n')
cat('Number of customers:', num_customers, '\n')
cat('Average household spend:', avg_household_spend, '\n')
cat('Segment:', segment, '\n')
cat('Average age:', age_avg, '\n')



# Step Three: Exploratory Data Analysis
# Summary  Staistics
summary(tech_eco_conscious_fashionistas)
summary(merged_data[c("Age", "y_householdSpend", "storeVisitFrequency")])

# Visualizing Home Purchase Price and Store Visits
# Home Purchase Price for Eco-Conscious Fashionistas
library(plotly)

# Create a histogram of HomePurchasePrice for Eco-Conscious Fashionistas
fig <- plot_ly(tech_eco_conscious_fashionistas, x = ~HomePurchasePrice, type = "histogram")

# Add labels and title
fig <- fig %>% layout(xaxis = list(title = "Home Purchase Price"), yaxis = list(title = "Frequency"), title = "Distribution of Home Purchase Price for Tech Savvy Eco-Conscious Fashionistas")

# Show the plot
fig


# Store Visits for Tech Savvy Eco-Conscious Fashionistas
#Average store visits for Tech Savvy Eco-Conscious Fashionistas
store_visit_freq <- round(mean(tech_eco_conscious_fashionistas$storeVisitFrequency),2)
# Create a horizontal bar chart
plot_ly(
  x = c(store_visit_freq), 
  y = c('Tech-Eco-Conscious Fashionistas'),
  type = 'bar',
  orientation = 'h'
) %>% 
  layout(
    xaxis = list(title = 'Average store visits'),
    title = 'Average store visits for Tech Savvy Eco-Conscious Fashionistas'
  )



# Create histograms of relevant variables
fig1 <- tech_eco_conscious_fashionistas %>%
  plot_ly(x = ~Age, type = "histogram") %>%
  layout(xaxis = list(title = "Age"), yaxis = list(title = "Frequency"), title = "Distribution of Age for Tech Savvy Eco-Conscious Fashionistas")

fig2 <- tech_eco_conscious_fashionistas %>%
  plot_ly(x = ~y_householdSpend, type = "histogram") %>%
  layout(xaxis = list(title = "Household Spend"), yaxis = list(title = "Frequency"), title = "Distribution of Household Spend for Tech Savvy Eco-Conscious Fashionistas")

fig3 <- tech_eco_conscious_fashionistas %>%
  plot_ly(x = ~storeVisitFrequency, type = "histogram") %>%
  layout(xaxis = list(title = "Store Visit Frequency"), yaxis = list(title = "Frequency"), title = "Distribution of Store Visit Frequency for Tech Savvy Eco-Conscious Fashionistas")

# Create scatterplot of Age and Household Spend
fig4 <- tech_eco_conscious_fashionistas %>%
  plot_ly(x = ~Age, y = ~y_householdSpend, type = "scatter", mode = "markers") %>%
  layout(xaxis = list(title = "Age"), yaxis = list(title = "Household Spend"), title = "Scatterplot of Age and Household Spend for Tech Savvy Eco-Conscious Fashionistas")

# Create boxplots of relevant variables
fig5 <- tech_eco_conscious_fashionistas %>%
  plot_ly(x = ~segment, y = ~Age, type = "box") %>%
  layout(xaxis = list(title = "Segment"), yaxis = list(title = "Age"), title = "Boxplot of Age by Segment for Tech Savvy Eco-Conscious Fashionistas")

fig6 <- tech_eco_conscious_fashionistas %>%
  plot_ly(x = ~segment, y = ~y_householdSpend, type = "box") %>%
  layout(xaxis = list(title = "Segment"), yaxis = list(title = "Household Spend"), title = "Boxplot of Household Spend by Segment for Tech Savvy Eco-Conscious Fashionistas")

# Display the plots
fig1
fig2
fig3
fig4
fig5
fig6

# Create box plot of store visit frequency for entire dataset
ggplot(tech_eco_conscious_fashionistas, aes(x = "", y = storeVisitFrequency)) +
  geom_boxplot() +
  labs(title = "Distribution of Store Visit Frequency", y = "Store Visit Frequency") +
  coord_flip()


install.packages("corrplot") 
library(corrplot)
# Correlation matrix of selected variables

selected_vars <- tech_eco_conscious_fashionistas[c("Age", "y_householdSpend", "storeVisitFrequency", "segment")]
corr_mat <- cor(selected_vars, use = "complete.obs")
corrplot(corr_mat, type = "upper", tl.col = "black", tl.srt = 45,
         method = "color", col = colorRampPalette(c("darkblue", "white", "darkred"))(100),
         addCoef.col = "black")

library(ggplot2)
library(dplyr)

# Load diamonds dataset
data(tech_eco_conscious_fashionistas)

# Examine the structure of the dataset
str(tech_eco_conscious_fashionistas)

# Summary statistics for numeric variables
summary(tech_eco_conscious_fashionistas %>% select_if(is.numeric))

# Create a scatterplot of price vs carat, colored by cut
ggplot(tech_eco_conscious_fashionistas, aes(x = carat, y = price, color = cut)) +
  geom_point()

# Create a histogram of price, faceted by cut and clarity
ggplot(tech_eco_conscious_fashionistas, aes(x = price)) +
  geom_histogram() +
  facet_grid(cut ~ clarity)

# Create a boxplot of price by cut
ggplot(tech_eco_conscious_fashionistas, aes(x = cut, y = price)) +
  geom_boxplot()

# Count the number of customers who own a computer and subscribe to each magazine

num_gardening <- nrow(tech_eco_conscious_fashionistas[(tech_eco_conscious_fashionistas$ComputerOwnerInHome == 'Yes') & (tech_eco_conscious_fashionistas$GardeningMagazineInHome > 0),])
num_culinary <- nrow(tech_eco_conscious_fashionistas[(tech_eco_conscious_fashionistas$ComputerOwnerInHome == 'Yes') & (tech_eco_conscious_fashionistas$CulinaryInterestMagazineInHome > 0),])
num_health_fitness <- nrow(tech_eco_conscious_fashionistas[(tech_eco_conscious_fashionistas$ComputerOwnerInHome == 'Yes') & (tech_eco_conscious_fashionistas$HealthFitnessMagazineInHome > 0),])

# Calculate the proportion of customers who own a computer and subscribe to each magazine

prop_gardening <- num_gardening / nrow(tech_eco_conscious_fashionistas[tech_eco_conscious_fashionistas$ComputerOwnerInHome == 'Yes',])
prop_culinary <- num_culinary / nrow(tech_eco_conscious_fashionistas[tech_eco_conscious_fashionistas$ComputerOwnerInHome == 'Yes',])
prop_health_fitness <- num_health_fitness / nrow(tech_eco_conscious_fashionistas[tech_eco_conscious_fashionistas$ComputerOwnerInHome == 'Yes',])

# Create a bar chart of the proportion of customers who own a computer and subscribe to each magazine

labels <- c('Gardening', 'Culinary', 'Health/Fitness')
proportions <- c(prop_gardening, prop_culinary, prop_health_fitness)

plot_ly(x = labels, y = proportions, type = "bar",
        text = paste(round(proportions*100, 1), "%"), textposition = "auto",
        marker = list(color = c('#7fc97f','#beaed4','#fdc086'))) %>%
  layout(title = "Proportion of Technologically Savvy Eco-Conscious Fashionistas who own a computer and subscribe to each magazine",
         xaxis = list(title = "Magazine Subscription"),
         yaxis = list(title = "Proportion"))






# VISUALIZING THE DATA
# Map of Tech-Eco-Conscious Fashionistas
# install and load the required packages
install.packages(c("leaflet", "dplyr"))
library(leaflet)
library(dplyr)


# Group data by location and count the number of Tech-Eco-Conscious Fashionistas
location_tech <- tech_eco_conscious_fashionistas %>%
  group_by(state, city, county, lat, lon) %>%
  summarise(num_fashionistas = n())

# Create a leaflet map
m <- leaflet(location_tech) %>%
  addTiles() %>%
  setView(lng = -98.5833, lat = 39.8333, zoom = 4)


# Add markers to the map
m <- m %>%
  addCircleMarkers(data = location_tech,
                   lng = ~lon, lat = ~lat,
                   radius = ~sqrt(num_fashionistas) * 2,
                   color = "deeppink", fillOpacity = 0.8,
                   clusterOptions = markerClusterOptions(),
                   popup = ~paste("State: ", state, "<br>",
                                  "City: ", city, "<br>",
                                  "County: ", county, "<br>",
                                  "Number of Tech-Eco-Conscious Fashionistas: ", num_fashionistas, "<br>"))

# Add a legend to the map
m <- m %>%
  addLegend("bottomright",
            colors = "deeppink",
            labels = "Number of Tech-Eco-Conscious Fashionistas",
            opacity = 1)

# Add a title to the map
m <- m %>%
  addControl(html = "<h4>Map of Technologically Savvy Eco-Conscious Fashionistas by Location</h4>",
             position = "topright")

# Display the map
m


#############################################
# MICRO-SEGMENTATION
#Micro-segment 2: Young Families With Pets
# Step 1: Data Manipulation and Analysis
# group the data by multiple columns using groupby 

library(dplyr)
merged_data$PetOwner <- as.integer((merged_data$CatOwner == 'Yes') | (merged_data$DogOwner == 'Yes') | (merged_data$OtherPetOwner == 'Yes'))
segments <- merged_data %>%
  group_by(tmpID, Age, Gender, county, city, lon,lat,state, storeVisitFrequency, EthnicDescription, HomeOwnerRenter, DoItYourselfMagazineInHome,FamilyMagazineInHome,ReligionsDescription, LikelyUnionMember, DonatestoLocalCommunity,DonatestoChildrensCauses, DonatestoHealthcare,MosaicZ4, PresenceOfChildrenCode) %>%
  summarise(Age = mean(Age),
            y_householdSpend = mean(y_householdSpend),
            PetOwner = mean(PetOwner),
            MedianEducationYears = mean(MedianEducationYears),
            HomePurchasePrice = mean(HomePurchasePrice),
            storeVisitFrequency = mean(storeVisitFrequency))

# Create personas for each segment
young_families_with_pets <- segments %>%
  filter(Age < 35 & PetOwner > 0 & storeVisitFrequency >= 5)

store_visit_freq_5 <- round(mean(young_families_with_pets$storeVisitFrequency), 2)
num_customers_young <- nrow(young_families_with_pets)
avg_household_spend_young <- round(mean(young_families_with_pets$y_householdSpend), 2)
age_avg_2 <- round(mean(young_families_with_pets$Age), 1)



#Step Two:  Obtain meaningful insights
# Printing the results
# Print the results
cat('Average store visit for young_families_with_pets:', store_visit_freq_5, '\n')
cat('Number of young_families_with_pets:', num_customers_young, '\n')
cat('Average household spend for young_families_with_pets:', avg_household_spend_young, '\n')
cat('Segment:', age_avg_2, '\n')

# Print the results
print(n = 10, x = young_families_with_pets)


# Step Three: Exploratory Data Analysis
# Summary  Statistics 
summary(young_families_with_pets)

# Visualizing Home Purchase Price and Store Visits
# Home Purchase Price for Young Families With Pets
library(plotly)

# Create a histogram of HomePurchasePrice for Young Families With Pets
fig <- plot_ly(young_families_with_pets, x = ~HomePurchasePrice, type = "histogram")

# Add labels and title
fig <- fig %>% layout(xaxis = list(title = "Home Purchase Price"), yaxis = list(title = "Frequency"), title = "Distribution of Home Purchase Price for Young Families With Pets")

# Show the plot
fig


# Store Visits for Young Families With Pets
#Average store visits for Young Families With Pets
store_visit_freq <- round(mean(young_families_with_pets$storeVisitFrequency),2)
# Create a horizontal bar chart
plot_ly(
  x = c(store_visit_freq), 
  y = c('Young Families With Pets'),
  type = 'bar',
  orientation = 'h'
) %>% 
  layout(
    xaxis = list(title = 'Average store visits'),
    title = 'Average store visits for Young Families With Pets'
  )




fig20 <- affluent_retirees_with_high_education %>%
  plot_ly(x = ~y_householdSpend, type = "histogram") %>%
  layout(xaxis = list(title = "Household Spend"), yaxis = list(title = "Frequency"), title = "Distribution of Household Spend for  Young Families With Pets")

fig21<- affluent_retirees_with_high_education %>%
  plot_ly(x = ~storeVisitFrequency, type = "histogram") %>%
  layout(xaxis = list(title = "Store Visit Frequency"), yaxis = list(title = "Frequency"), title = "Distribution of Store Visit Frequency for  Young Families With Pets")

# Create scatterplot of Age and Household Spend
fig22 <- young_families_with_pets %>%
  plot_ly(x = ~Age, y = ~y_householdSpend, type = "scatter", mode = "markers") %>%
  layout(xaxis = list(title = "Age"), yaxis = list(title = "Household Spend"), title = "Scatterplot of Age and Household Spend for  Young Families With Pets")

# Create boxplots of relevant variables
fig23 <- ayoung_families_with_pets  %>%
  plot_ly(x = ~segment, y = ~Age, type = "box") %>%
  layout(xaxis = list(title = "Segment"), yaxis = list(title = "Age"), title = "Boxplot of Age by Segment for  Young Families With Pets")

fig24 <- young_families_with_pets   %>%
  plot_ly(x = ~segment, y = ~y_householdSpend, type = "box") %>%
  layout(xaxis = list(title = "Segment"), yaxis = list(title = "Household Spend"), title = "Boxplot of Household Spend by Segment for  Young Families With Pets")

# Display the plots
fig20
fig21
fig22
fig23
fig24

# Create box plot of store visit frequency for entire dataset
ggplot(young_families_with_pets, aes(x = "", y = storeVisitFrequency)) +
  geom_boxplot() +
  labs(title = "Distribution of Store Visit Frequency", y = "Store Visit Frequency") +
  coord_flip()


install.packages("corrplot") 
library(corrplot)
# Correlation matrix of selected variables

selected_vars <- young_families_with_pets[c("Age", "y_householdSpend", "storeVisitFrequency", "segment")]
corr_mat <- cor(selected_vars, use = "complete.obs")
corrplot(corr_mat, type = "upper", tl.col = "black", tl.srt = 45,
         method = "color", col = colorRampPalette(c("darkblue", "white", "darkred"))(100),
         addCoef.col = "black")

library(ggplot2)
library(dplyr)







# VISUALIZING THE DATA
# Map of Young Families With Pets
# install and load the required packages
install.packages(c("leaflet", "dplyr"))
library(leaflet)
library(dplyr)

# Create personas for each segment
young_families_with_pets <- segments %>%
  filter(Age < 35 & PetOwner > 0 & storeVisitFrequency >= 5)

store_visit_freq_5 <- round(mean(young_families_with_pets$storeVisitFrequency), 2)
num_customers_young <- nrow(young_families_with_pets)
avg_household_spend_young <- round(mean(young_families_with_pets$y_householdSpend), 2)
age_avg_2 <- round(mean(young_families_with_pets$Age), 1)

# Group data by location and count the number of affluent retirees with high education
location_fam <- young_families_with_pets %>%
  group_by(state, city, county, lat, lon) %>%
  summarise(num_fam = n())

# Create a leaflet map
m4 <- leaflet(location_fam) %>%
  addTiles() %>%
  setView(lng = -98.5833, lat = 39.8333, zoom = 4)

# Add markers to the map
m4 <- m4 %>%
  addCircleMarkers(data = location_fam,
                   lng = ~lon, lat = ~lat,
                   radius = ~sqrt(num_fam) * 2,
                   color = "deeppink", fillOpacity = 0.8,
                   clusterOptions = markerClusterOptions(),
                   popup = ~paste("State: ", state, "<br>",
                                  "City: ", city, "<br>",
                                  "County: ", county, "<br>",
                                  "Number of Young Families With Pets: ", num_fam, "<br>"))
# Add a legend to the map
m4 <- m4 %>%
  addLegend("bottomright",
            colors = "blue",
            labels = "Number of Young Families With Pets",
            opacity = 1)





# Add a title to the map
m4 <- m4 %>%
  addControl(html = "<h4>Map of Young Families With Pets</h4>",
             position = "topright")

# Display the map
m4





# MICRO-SEGMENTATION
# Micro-segment 3: Personal Finance Enthusiasts
# Step 1: Data Manipulation and Analysis
# Remove '$', ',', and '+' symbols from the 'NetWorth' column
# Create a lookup table of value ranges and their midpoints
nw_lookup <- data.frame(
  nw_range = c("$1-4999", "$5000-9999", "$10000-24999", "$25000-49999", "$50000-99999", "$100000-249999", "$250000-499999", "$499999+"),
  nw_midpoint = c(2500, 7500, 17500, 37500, 75000, 175000, 375000, 500000)
)

# Merge the lookup table with the merged_data dataframe
merged_data <- merge(merged_data, nw_lookup, by.x = "NetWorth", by.y = "nw_range", all.x = TRUE)

# Remove the old NetWorth column and rename the new NetWorthMidpoint column
merged_data$NetWorthMidPoint <- merged_data$nw_midpoint
merged_data$nw_midpoint <- NULL
merged_data$NetWorth <- NULL

# Calculate the average store visit, number of customers, average household spend, and segment for Personal Finance Enthusiasts
# Filter the data to include only Personal Finance Enthusiasts
personal_finance_enthusiasts <- merged_data %>%
  filter(Investor == 'Yes',
         DonatesToCharityInHome == 'Yes',
         HomeOwnerRenter == 'Likely Homeowner',
         PropertyType == 'Residential',
         storeVisitFrequency >= 4,
         MedianEducationYears > 12,
         NetWorthMidPoint > 100000,
         FinancialMagazineInHome > 0,
         ComputerOwnerInHome == 'Yes',
         !is.na(state),
         !is.na(city),
         !is.na(county),
         !is.na(lat),
         !is.na(lon))

# Calculate the average store visit, number of customers, average household spend, and segment for Personal Finance Enthusiasts
store_visits_pfe = round(mean(personal_finance_enthusiasts$storeVisitFrequency), 0)
num_of_customers_pfe = nrow(personal_finance_enthusiasts)
avg_house_hold_spend_pfe = round(mean(personal_finance_enthusiasts$y_householdSpend), 0)
segment_pfe = round(mean(personal_finance_enthusiasts$segment), 0)
age_mean_pfe = round(mean(personal_finance_enthusiasts$Age), 0)
str(personal_finance_enthusiasts)




#Step Two:  Obtain meaningful insights
# Printing the results

# Print the results
cat('Number of Personal Finance Enthusiasts:', num_of_customers_pfe, '\n')
cat('Number of Personal Finance Enthusiasts:', num_of_customers_pfe)
cat('Average household spend for Personal Finance Enthusiasts:', avg_house_hold_spend_pfe)
cat('Segment:', segment_pfe)
cat('Age:', age_mean_pfe)


EDA
library(tidyverse)
library(plotly)

# Count the number of occurrences of each value in MosaicZ4
counts <- personal_finance_enthusiasts %>%
  count(MosaicZ4)

# Plot a bar chart
plot <- counts %>%
  ggplot(aes(x = MosaicZ4, y = n)) +
  geom_col() +
  ggtitle('MosaicZ4 Bar Chart') +
  xlab('MosaicZ4 Value') +
  ylab('Count')

# Convert the plot to a plotly object
ggplotly(plot)


library(plotly)

# Create a histogram of average household spend distribution
pfe_hist <- plot_ly(data = personal_finance_enthusiasts, x = ~y_householdSpend, type = "histogram",
                    marker = list(color = "#636EFA"))

# Add title and axis labels

pfe_hist <- pfe_hist %>% layout(title = "Average Household Spend Distribution of Personal Finance Enthusiasts",
                                xaxis = list(title = "Average Household Spend ($)"),
                                yaxis = list(title = "Frequency"))

# Display the histogram

pfe_hist

library(plotly)

# Create a histogram of average household spend distribution
fig9 <- plot_ly(personal_finance_enthusiasts, x = ~y_householdSpend, type = "histogram", nbinsx = 20,
                color = I("blue"), opacity = 0.7) %>%
  layout(title = "Average Household Spend Distribution of Personal Finance Enthusiasts",
         xaxis = list(title = "Average Household Spend ($)"),
         yaxis = list(title = "Frequency"))

fig9

# Create a histogram of age distribution
fig10 <- plot_ly(personal_finance_enthusiasts, x = ~Age, type = "histogram", nbinsx = 20,
                color = I("green"), opacity = 0.7) %>%
  layout(title = "Age Distribution of Personal Finance Enthusiasts",
         xaxis = list(title = "Age"),
         yaxis = list(title = "Frequency"))

fig10

# Create a histogram of gender distribution
fig11 <- plot_ly(personal_finance_enthusiasts, x = ~Gender, type = "histogram",
                color = I("purple"), opacity = 0.7) %>%
  layout(title = "Gender Distribution of Personal Finance Enthusiasts",
         xaxis = list(title = "Gender"),
         yaxis = list(title = "Frequency"))

fig11

# Histogram of storeVisitFrequency
library(plotly)

p1 <- plot_ly(data = personal_finance_enthusiasts, x = ~storeVisitFrequency, type = "histogram", nbinsx = 20)
p1 <- p1 %>% layout(title = "storeVisitFrequency Distribution of Personal Finance Enthusiasts",
                    xaxis = list(title = "storeVisitFrequency"), yaxis = list(title = "Frequency"))
p1
# Geographic distribution of personal_finance_enthusiasts
geo_df <- personal_finance_enthusiasts %>% 
  group_by(state, city) %>% 
  summarize(count = n())

p2 <- plot_ly(geo_df, type = "scattergeo", locationmode = "USA-states", locations = ~state,
              text = ~paste(city, "<br>Count: ", count), mode = "markers", marker = list(size = ~count))
p2 <- p2 %>% layout(title = "Geographic Distribution of Personal Finance Enthusiasts")
p2
#Occupation industry distribution of personal_finance_enthusiasts
occupation_counts <- personal_finance_enthusiasts %>% count(OccupationIndustry) %>% arrange(desc(n))
occupation_percentages <- (occupation_counts$n / sum(occupation_counts$n)) * 100

p3 <- plot_ly(occupation_counts, x = ~n, y = ~OccupationIndustry, type = "bar",
              orientation = "h", text = ~paste(round((n/sum(n))*100, 1), "%"), 
              hovertemplate = "<b>%{y}</b><br>%{x} people (%{text})")
p3 <- p3 %>% layout(title = "Occupation Industry Distribution of Personal Finance Enthusiasts",
                    xaxis = list(title = "Percentage"), yaxis = list(title = "Industry"))
p3


# Create a bar chart of Homeownership vs. Renting Distribution of Personal Finance Enthusiasts
library(plotly)

own_vs_rent <- table(personal_finance_enthusiasts$HomeOwnerRenter)

fig12 <- plot_ly(x = names(own_vs_rent), y = own_vs_rent, type = "bar",
                color = names(own_vs_rent),
                colors = c("#f1c40f", "#2ecc71"),
                text = own_vs_rent,
                textposition = "auto") %>%
  layout(title = "Homeownership vs. Renting Distribution of Personal Finance Enthusiasts",
         xaxis = list(title = "Homeownership Status"),
         yaxis = list(title = "Count"))

fig12

# Create a scatter plot of Net Worth vs Age of Personal Finance Enthusiasts
fig13 <- plot_ly(personal_finance_enthusiasts, x = ~Age, y = ~NetWorthMidPoint,
                color = ~OccupationIndustry,
                colors = 'Viridis',
                hover_data = list(state = ~state, city = ~city, household_spend = ~y_householdSpend)) %>%
  layout(title = "Net Worth vs Age of Personal Finance Enthusiasts",
         xaxis = list(title = "Age"),
         yaxis = list(title = "Net Worth Midpoint"))

fig13

# Create a bar chart of Education Level Distribution of Personal Finance Enthusiasts
edu_counts <- table(personal_finance_enthusiasts$Education)

fig14 <- plot_ly(x = names(edu_counts), y = edu_counts, type = "bar",
                color = names(edu_counts),
                colors = "Set2",
                text = edu_counts,
                textposition = "auto") %>%
  layout(title = "Education Level Distribution of Personal Finance Enthusiasts",
         xaxis = list(title = "Education Level"),
         yaxis = list(title = "Count"))

fig14


# VISUALIZING THE DATA
# Map of Personal Finance Enthusiasts[
# install and load the required packages
install.packages(c("leaflet", "dplyr"))
library(leaflet)
library(dplyr)


# Group data by location and count the number of personal_finance_enthusiasts
location_fin <- personal_finance_enthusiasts %>%
  group_by(state, city, county, lat, lon)) %>%
  #summarise(num_fins = n())

# Create a leaflet map
m2 <- leaflet(location_fin) %>%
  addTiles() %>%
  setView(lng = -98.5833, lat = 39.8333, zoom = 4)


# Add markers to the map
m2 <- m2 %>%
  addCircleMarkers(data = location_tech,
                   lng = ~lon, lat = ~lat,
                   radius = ~sqrt(num_fins) * 2,
                   color = "deeppink", fillOpacity = 0.8,
                   clusterOptions = markerClusterOptions(),
                   popup = ~paste("State: ", state, "<br>",
                                  "City: ", city, "<br>",
                                  "County: ", county, "<br>"))
# Print the number of Personal Finance Enthusiasts by location
cat(paste("Number of Personal Finance Enthusiasts by Location:<br>",
          as.character(kable(location_fin, "html")), "<br>"))
# Add a legend to the map
m2 <- m2 %>%
  addLegend("bottomright",
            colors = "deeppink",
            labels = "Number of Personal Finance Enthusiasts",
            opacity = 1)

# Add a title to the map
m2 <- m2 %>%
  addControl(html = "<h4>Map of Personal Finance Enthusiasts by Location</h4>",
             position = "topright")

# Display the map
m2
















# # MICRO-SEGMENTATION
#Micro-segment 4: Affluent Retirees With High Education
# Step 1: Data Manipulation and Analysis
# group the data by multiple columns using groupby 
merged_data$PetOwner <- as.integer((merged_data$CatOwner == 'Yes') | (merged_data$DogOwner == 'Yes') | (merged_data$OtherPetOwner == 'Yes'))
segments <- merged_data %>%
  group_by(tmpID, Age, Gender, county, state, lat, lon, city,storeVisitFrequency, EthnicDescription, HomeOwnerRenter, LikelyUnionMember, DonatestoLocalCommunity,DonatestoChildrensCauses, DonatestoHealthcare,MosaicZ4, PresenceOfChildrenCode) %>%
  summarise(Age = mean(Age),
            y_householdSpend = mean(y_householdSpend),
            MedianEducationYears = mean(MedianEducationYears),
            HomePurchasePrice = mean(HomePurchasePrice),
            storeVisitFrequency = mean(storeVisitFrequency))

# Create personas for each segment
affluent_retirees_with_high_education <- segments %>%
  filter(Age > 65  & MedianEducationYears > 16)

store_visit_freq_aff <- round(mean(affluent_retirees_with_high_education$storeVisitFrequency), 2)
num_customers_aff <- nrow(affluent_retirees_with_high_education)
avg_household_spend_aff <- round(mean(affluent_retirees_with_high_education$y_householdSpend), 2)
age_avg_4 <- round(mean(affluent_retirees_with_high_education$Age), 1)



#Step Two:  Obtain meaningful insights
# Printing the results
# Print the results
cat('Average store visit for affluent_retirees_with_high_education:', store_visit_freq_aff, '\n')
cat('Number of affluent_retirees_with_high_education:', num_customers_aff, '\n')
cat('Average household spend for affluent_retirees_with_high_education:', avg_household_spend_aff, '\n')
cat('Segment:', age_avg_4, '\n')

# Print the results
print(n = 10, x = affluent_retirees_with_high_education)

View(affluent_retirees_with_high_education)



# Step Three: Exploratory Data Analysis
# Summary  Statistics 
summary(affluent_retirees_with_high_education)
summary(merged_data[c("Age", "y_householdSpend", "storeVisitFrequency")])

# Visualizing Home Purchase Price and Store Visits
# Home Purchase Price for affluent_retirees_with_high_education
library(plotly)

# Create a histogram of HomePurchasePrice for Affluent Retirees With High Education
fig <- plot_ly(affluent_retirees_with_high_education, x = ~HomePurchasePrice, type = "histogram")

# Add labels and title
fig <- fig %>% layout(xaxis = list(title = "Home Purchase Price"), yaxis = list(title = "Frequency"), title = "Distribution of Home Purchase Price for Affluent Retirees With High Education")

# Show the plot
fig


# Store Visits for Affluent Retirees With High Education
#Average store visits for Affluent Retirees With High Education
store_visit_freq <- round(mean(affluent_retirees_with_high_education$storeVisitFrequency),2)
# Create a horizontal bar chart
plot_ly(
  x = c(store_visit_freq), 
  y = c('Affluent Retirees With High Education'),
  type = 'bar',
  orientation = 'h'
) %>% 
  layout(
    xaxis = list(title = 'Average store visits'),
    title = 'Average store visits for Affluent Retirees With High Education'
  )




fig19 <- affluent_retirees_with_high_education %>%
  plot_ly(x = ~y_householdSpend, type = "histogram") %>%
  layout(xaxis = list(title = "Household Spend"), yaxis = list(title = "Frequency"), title = "Distribution of Household Spend for Affluent Retirees With High Education")

fig15 <- affluent_retirees_with_high_education %>%
  plot_ly(x = ~storeVisitFrequency, type = "histogram") %>%
  layout(xaxis = list(title = "Store Visit Frequency"), yaxis = list(title = "Frequency"), title = "Distribution of Store Visit Frequency for Affluent Retirees With High Education")

# Create scatterplot of Age and Household Spend
fig16 <- affluent_retirees_with_high_education %>%
  plot_ly(x = ~Age, y = ~y_householdSpend, type = "scatter", mode = "markers") %>%
  layout(xaxis = list(title = "Age"), yaxis = list(title = "Household Spend"), title = "Scatterplot of Age and Household Spend for Affluent Retirees With High Education")

# Create boxplots of relevant variables
fig17 <- affluent_retirees_with_high_education %>%
  plot_ly(x = ~segment, y = ~Age, type = "box") %>%
  layout(xaxis = list(title = "Segment"), yaxis = list(title = "Age"), title = "Boxplot of Age by Segment for Affluent Retirees With High Education")

fig18 <- affluent_retirees_with_high_education  %>%
  plot_ly(x = ~segment, y = ~y_householdSpend, type = "box") %>%
  layout(xaxis = list(title = "Segment"), yaxis = list(title = "Household Spend"), title = "Boxplot of Household Spend by Segment for Affluent Retirees With High Education")

# Display the plots
fig14
fig15
fig16
fig17
fig18
fig19

# Create box plot of store visit frequency for entire dataset
ggplot(affluent_retirees_with_high_education, aes(x = "", y = storeVisitFrequency)) +
  geom_boxplot() +
  labs(title = "Distribution of Store Visit Frequency", y = "Store Visit Frequency") +
  coord_flip()


install.packages("corrplot") 
library(corrplot)
# Correlation matrix of selected variables

selected_vars <- affluent_retirees_with_high_education[c("Age", "y_householdSpend", "storeVisitFrequency", "segment")]
corr_mat <- cor(selected_vars, use = "complete.obs")
corrplot(corr_mat, type = "upper", tl.col = "black", tl.srt = 45,
         method = "color", col = colorRampPalette(c("darkblue", "white", "darkred"))(100),
         addCoef.col = "black")

library(ggplot2)
library(dplyr)




# Count the number of customers who own a computer and subscribe to each magazine

num_gardening <- nrow(affluent_retirees_with_high_education[(affluent_retirees_with_high_education$ComputerOwnerInHome == 'Yes') & (affluent_retirees_with_high_education$GardeningMagazineInHome > 0),])
num_culinary <- nrow(affluent_retirees_with_high_education[(affluent_retirees_with_high_education$ComputerOwnerInHome == 'Yes') & (affluent_retirees_with_high_education$CulinaryInterestMagazineInHome > 0),])
num_health_fitness <- nrow(affluent_retirees_with_high_education[(affluent_retirees_with_high_education$ComputerOwnerInHome == 'Yes') & (affluent_retirees_with_high_education$HealthFitnessMagazineInHome > 0),])

# Calculate the proportion of customers who own a computer and subscribe to each magazine

prop_gardening <- num_gardening / nrow(affluent_retirees_with_high_education[affluent_retirees_with_high_education$ComputerOwnerInHome == 'Yes',])
prop_culinary <- num_culinary / nrow(tech_eco_conscious_fashionistas[affluent_retirees_with_high_education$ComputerOwnerInHome == 'Yes',])
prop_health_fitness <- num_health_fitness / nrow(affluent_retirees_with_high_education[affluent_retirees_with_high_education$ComputerOwnerInHome == 'Yes',])

# Create a bar chart of the proportion of customers who own a computer and subscribe to each magazine

labels <- c('Gardening', 'Culinary', 'Health/Fitness')
proportions <- c(prop_gardening, prop_culinary, prop_health_fitness)

plot_ly(x = labels, y = proportions, type = "bar",
        text = paste(round(proportions*100, 1), "%"), textposition = "auto",
        marker = list(color = c('#7fc97f','#beaed4','#fdc086'))) %>%
  layout(title = "Proportion of Technologically Savvy Eco-Conscious Fashionistas who own a computer and subscribe to each magazine",
         xaxis = list(title = "Magazine Subscription"),
         yaxis = list(title = "Proportion"))






# VISUALIZING THE DATA
# Map of Affluent Retirees With High Education
# install and load the required packages
install.packages(c("leaflet", "dplyr"))
library(leaflet)
library(dplyr)

# Create personas for each segment
affluent_retirees_with_high_education <- segments %>%
  filter(Age > 65 & MedianEducationYears > 16)

store_visit_freq_aff <- round(mean(affluent_retirees_with_high_education$storeVisitFrequency), 2)
num_customers_aff <- nrow(affluent_retirees_with_high_education)
avg_household_spend_aff <- round(mean(affluent_retirees_with_high_education$y_householdSpend), 2)
age_avg_4 <- round(mean(affluent_retirees_with_high_education$Age), 1)

# Group data by location and count the number of affluent retirees with high education
location_aff <- affluent_retirees_with_high_education %>%
  group_by(state, city, county, lat, lon) %>%
  summarise(num_aff = n())

# Create a leaflet map
m3 <- leaflet(location_aff) %>%
  addTiles() %>%
  setView(lng = -98.5833, lat = 39.8333, zoom = 4)

# Add markers to the map
m3 <- m3 %>%
  addCircleMarkers(data = location_aff,
                   lng = ~lon, lat = ~lat,
                   radius = ~sqrt(num_aff) * 2,
                   color = "deeppink", fillOpacity = 0.8,
                   clusterOptions = markerClusterOptions(),
                   popup = ~paste("State: ", state, "<br>",
                                  "City: ", city, "<br>",
                                  "County: ", county, "<br>",
                                 "Number of Affluent Retirees With High Education: ", num_aff, "<br>"))
# Add a legend to the map
m3 <- m3 %>%
  addLegend("bottomright",
            colors = "blue",
            labels = "Number of Affluent Retirees With High Education",
            opacity = 1)





# Add a title to the map
m3 <- m3 %>%
  addControl(html = "<h4>Map of Affluent Retirees With High Education</h4>",
             position = "topright")

# Display the map
m3


