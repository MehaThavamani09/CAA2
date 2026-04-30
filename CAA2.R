# CA2 Data Analysis - State Crime Dataset
# Step 1: Data Preparation
crime <- read.csv("state_crime.csv")


# Check it loaded correctly
head(crime)
dim(crime)


#Rename columns
colnames(crime) <- c("State", "Year", "Population",
                     "Property.Rate", "Burglary.Rate", "Larceny.Rate", "Motor.Rate",
                     "Violent.Rate", "Assault.Rate", "Murder.Rate", "Rape.Rate", "Robbery.Rate",
                     "Property.Total", "Burglary.Total", "Larceny.Total", "Motor.Total",
                     "Violent.Total", "Assault.Total", "Murder.Total", "Rape.Total", "Robbery.Total")


#Check for missing values
sum(is.na(crime))


#Create Decade variable (for RQ3)
crime$Decade <- cut(crime$Year,
                    breaks = c(1959,1969,1979,1989,1999,2009,2019),
                    labels = c("1960s","1970s","1980s","1990s","2000s","2010s"))

# Create Era variable (for RQ2)
crime$Era <- ifelse(crime$Year <= 1989, "1960-1989", "1990-2019")

#Descriptive statistics
summary(crime[, c("Population", "Violent.Rate", "Murder.Rate",
                  "Property.Rate", "Robbery.Rate", "Assault.Rate", "Motor.Rate")])

#Basic plots

# Plot 1: Violent crime rate over time
plot(crime$Year, crime$Violent.Rate,
     main = "Violent Crime Rate Over Time",
     xlab = "Year", ylab = "Violent Crime Rate per 100,000",
     col = "steelblue", pch = 16, cex = 0.4)

# Plot 2: Murder rate by Era
boxplot(Murder.Rate ~ Era, data = crime,
        main = "Murder Rate by Era",
        xlab = "Era", ylab = "Murder Rate per 100,000",
        col = c("lightblue", "salmon"))

# Plot 3: Property crime rate by Decade
boxplot(Property.Rate ~ Decade, data = crime,
        main = "Property Crime Rate by Decade",
        xlab = "Decade", ylab = "Property Crime Rate per 100,000",
        col = "lightgreen")



# HYPOTHESIS TESTING - All 5 Research Questions

#RQ1: Correlation - Population vs Violent Crime Rate
cor.test(crime$Population, crime$Violent.Rate, method = "pearson")

#RQ2: t-test - Murder Rate 1960-1989 vs 1990-2019
early <- crime$Murder.Rate[crime$Era == "1960-1989"]
late  <- crime$Murder.Rate[crime$Era == "1990-2019"]
t.test(early, late)

#RQ3: ANOVA - Property Crime Rate by Decade
anova_result <- aov(Property.Rate ~ Decade, data = crime)
summary(anova_result)

#RQ4: Multiple Linear Regression - Robbery ~ Assault and  Murder
reg_result <- lm(Robbery.Rate ~ Assault.Rate + Murder.Rate, data = crime)
summary(reg_result)

#RQ5: Correlation - Motor Vehicle Theft vs Property Crime Rate
cor.test(crime$Motor.Rate, crime$Property.Rate, method = "pearson")
