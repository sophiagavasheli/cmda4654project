##cleaning the crime dataset


#read in the dataset
crime <- read.csv("CIUS_Table_8_Offenses_Known_to_Law_Enforcement_by_State_by_City_2025.csv", skip = 3)

#check
head(crime)
dim(crime)

#removes footnotes and empty city rows
crime <- crime[!is.na(crime$City) & crime$City != "", ]

#removes extra column
crime$X <- NULL


#renames columns for simplicity
colnames(crime) <- c(
  "state", "city", "population", "violent_crime",
  "murder", "rape", "robbery", "aggravated_assault",
  "property_crime", "burglary", "larceny_theft",
  "motor_vehicle_theft", "arson"
)

#checks which variables were imported as strings
sapply(crime, class)


#converts variables to numeric
crime[, 3:13] <- lapply(crime[, 3:13], function(x) {
  as.numeric(gsub(",", "", x))
})


#checks for missing values in each column
colSums(is.na(crime))

#checks for duplicate observations
sum(duplicated(crime))

#checks for missing or empty state names
sum(is.na(crime$state) | crime$state == "")

#checks for invalid population values
sum(crime$population <= 0, na.rm = TRUE)


#removes observations with missing arson values
crime <- crime[!is.na(crime$arson), ]

#removes aggregate crime totals (violent_crime and property_crime) to avoid redundancy
crime <- subset(crime, select = -c(violent_crime, property_crime))

#removes observations with invalid population values
crime <- subset(crime, population > 0)


#excludes cities with fewer than 10,000 residents because a small number
#of crimes can cause disproportionately high crime rates.
crime <- subset(crime, population >= 10000)


##Crime Rate Calculation

#stores the crime category names in a vector to calculate rates for each category
crime_vars <- c("murder", "rape", "robbery",
                "aggravated_assault", "burglary",
                "larceny_theft", "motor_vehicle_theft",
                "arson")

#creates new columns containing crime rates per 100,000 residents
#to account for differences in population sizes across cities
for (v in crime_vars) {
  crime[[paste0(v, "_rate")]] <- 
    (crime[[v]] / crime$population) * 100000
}

#check
head(crime)
dim(crime)


##Standardization

#stores the names of the crime rate columns
rate_vars <- paste0(crime_vars, "_rate")

#standardizes crime rates so that all variables are on the same scale
crime_scaled <- scale(crime[, rate_vars])
