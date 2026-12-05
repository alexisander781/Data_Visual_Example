#Problem 1 : A researcher is investigating the effect of three different exercise regimens on weight loss
# She randomly assigns 30 participants to each of the three groups and records their weight loss after a 6-week 
#program. The data is stored in a CSV file named weight_loss_data.csv with columns "ParticipantID", "Group", and "Weightloss"

#Step 1: Set your directory and call on the needed libraries for this project.

setwd("C:/Users/ellio/OneDrive/Documents/STATS MOD CLASS")
library(readr)
library(pwr)
library(tidyverse)
library(ggplot2)

# Import the dataset for analysis
data <- read.csv("weight_loss_data.csv")

# Convert the groups into factors for the ANOVA model to run properly
data$Group <- factor(data$Group)

# Find the Average weight loss for each group
aggregate(regimen~weight_loss,data,mean)

# Create a boxplot to display the differences between the different regime groups and weight loss
ggplot(data = data)+
  geom_boxplot(aes(WeightLoss,Group))

# Run a preliminary test
oneway.test(WeightLoss~Group,
            data=data,
            var.equal = TRUE
)

# Run the ANOVA Model 
anova_model<- aov(WeightLoss~Group,data=data)

# Display ANOVA Results
anova_summary<- summary(anova_model)
anova_summary

# Interpret the p-value
ss_between<- anova_summary[[1]]["Group","Sum Sq"]
ss_within<- anova_summary[[1]]["Residuals","Sum Sq"]

# Calculate the Effect Size (eta-squared)
eta_sq <- ss_between/(ss_between+ss_within)

# Calculate Cohen's f
cohen_f<- sqrt(eta_sq)/(1-eta_sq)
cohen_f

# Calculate Statistical Power
pwr.anova.test(k=3,
               n=30,
               f=cohen_f,
               sig.level = 0.05)

