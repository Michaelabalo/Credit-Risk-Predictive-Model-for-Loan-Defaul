
library(earth)
library(faraway)
library(lattice)
library(Rprofet)
library(gains)
library(ROCR)
library(tidyverse)
library(earth)
library(gains)
library(ggthemes)

prosper <- read.csv("C:/Users/micha/OneDrive/Desktop/Predictive/Final/finally/prosper.csv")
names(prosper)

dim(prosper)

table(prosper$Bad)

ggplot(prosper , aes(x = factor(Bad), fill = factor(Bad))) +
  geom_bar(position = "dodge", color = "black") +
  ggtitle("Bar Plot of Bad") +
  xlab("bad") +
  ylab("Number of Customers") +
  scale_fill_manual(values = c("green", "red"), 
                    labels = c("NO", "YES")) +
  labs(fill = "Bad") +
  theme_light() 

library(gridExtra)
library(ggplot2)
library(patchwork)

# Create and arrange the plots similarly
plot3 <- ggplot(prosper, aes(x = AmountBorrowed)) +
  geom_histogram(color = 'black', fill = 'lightcoral', bins = 20) +
  labs(x = "AmountBorrowed", y = "Frequency", title = "Histogram of AmountBorrowed")

plot4 <- ggplot(prosper, aes(x = AmountDelinquent)) +
  geom_histogram(color = 'black', fill = 'purple', bins = 20) +
  labs(x = "AmountDelinquent", y = "Frequency", title = "Histogram of AmountDelinquent")

plot5 <- ggplot(prosper, aes(x = factor(Bad), y = PrincipalBalance)) +
  geom_boxplot(fill = "navy", color = "black", alpha = 0.7,
               outlier.colour = "lightcoral", outlier.shape = 4) +
  ylab("Principal Balance") +
  xlab("Bad") +  # Adding an x-axis label
  ggtitle("Box plot for Principal Balance") +
  theme_bw() +
  theme(axis.line = element_blank())  # Removed modifications for x-axis text and title to allow labels


plot6 <- ggplot(prosper, aes(x = factor(Bad), y = BankcardUtilization)) +
  geom_boxplot(fill = "navy", color = "black", alpha = 0.7,
               outlier.colour = "lightcoral", outlier.shape = 4) +
  ylab("Bankcard Utilization") +
  xlab("Bad") +  # Adding an x-axis label
  ggtitle("Box plot for Bankcard Utilization") +
  theme_bw() +
  theme(axis.line = element_blank())  # Removed modifications for x-axis text and title to allow labels



# Use the patchwork syntax to arrange
(plot3 | plot4) / (plot5 | plot6)


unique(prosper$AmountRemaining)
unique(prosper$DelinquenciesLast7Years)
unique(prosper$Income)

data <- subset(prosper, select = -c(AmountRemaining, BorrowerCity, BorrowerState, IsBorrowerHomeowner,ListingKey, ListingNumber, LoanKey,PublicRecordsLast12Months ,FirstRecordedCreditLine, LpStatus, LpStatus_binary, DPD,FirstRecordedCreditLine_Date, EmploymentStatus,Income, BorrowerOccupation, PrincipalBalance))

# Print column names to verify the excluded columns
print(names(data))

str(data)

data_types <- sapply(data, class)

# Print the datatypes
print(data_types)

data$FirstRecordedCreditLine_Year <- as.integer(data$FirstRecordedCreditLine_Year)

data_types <- sapply(data, class)

# Print the datatypes
print(data_types)

dim(data)

cols_missing <- colSums(is.na(data))
cols_missing 

# Simple imputation with median for numeric variables
numeric_columns <- sapply(data, is.numeric)
data[numeric_columns] <- lapply(data[numeric_columns], function(x) {
  ifelse(is.na(x), median(x, na.rm = TRUE), x)
})


cols_missing <- colSums(is.na(data))
cols_missing 

set.seed(123)
n = dim(data)[1]
split = sample(1:n,size = n*0.6, replace = F)

# Train set
train_set = data[split,] 
train_set_subset = subset(train_set, select = -c(MemberKey))

# Test set
test_set = data[-split,] 
test_set_subset <- subset(test_set, select = -c(MemberKey))

#Logistic Model
library(MASS)
model.logit1 = glm(Bad ~ ., data = train_set_subset, family = binomial )

stepAIC(model.logit1, direction = "backward")


library(MASS)
model.logit <- glm(formula = Bad ~ DebtToIncomeRatio + AmountBorrowed + CurrentDelinquencies + 
                     DelinquenciesLast7Years + PublicRecordsLast10Years + FirstRecordedCreditLine_Year + 
                     TotalCreditLines + InquiriesLast6Months + CurrentCreditLines + 
                     BankcardUtilization + EmploymentStatus_Binary + Income_binary, family = binomial, data = train_set_subset)
summary(model.logit)

##Prediction
test_set_subset$logitpred = predict(model.logit, type = "response", newdata = test_set_subset)


##Gains table
logitgains = gains(test_set_subset$Bad, test_set_subset$logitpred)
logitgains

plot(logitgains, main="Gains Table Plot For Logistic Model")

# Create prediction object
logit_pred = prediction(predictions = test_set_subset$logitpred, labels = test_set_subset$Bad)

# Calculate ROC performance metrics
logit_perf = performance(logit_pred, measure = "tpr", x.measure = "fpr")

# Extract TPR and FPR from the ROC performance object
roc_df <- data.frame(
  fpr = logit_perf@x.values[[1]], 
  tpr = logit_perf@y.values[[1]]
)

# Calculate AUC using the ROCR package
auc_value <- performance(logit_pred, measure = "auc")@y.values[[1]]

# Plot the ROC curve using ggplot2
ggplot(data = roc_df, aes(x = fpr, y = tpr)) +
  geom_line(colour = "black", size = 1) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red") +
  xlab("False Positive Rate") +
  ylab("True Positive Rate") +
  ggtitle(paste0("ROC Curve for Logistic Regression Model (AUC = ", round(auc_value, 2), ")")) +
  theme_minimal()


##Prediction
test_set_subset$logitpred = predict(model.logit, type = "response", newdata = test_set_subset)

## Create prediction object
logit_pred = prediction(predictions = test_set_subset$logitpred, labels = test_set_subset$Bad)

## Calculate ROC performance metrics
logit_perf = performance(logit_pred, measure = "tpr", x.measure = "fpr")

## Extract TPR and FPR from the ROC performance object
roc_df <- data.frame(
  fpr = logit_perf@x.values[[1]], 
  tpr = logit_perf@y.values[[1]]
)


#ks plots
## Calculate counts for plotting based on the number of observations
cutcount = length(test_set_subset$Bad) * roc_df$fpr + length(test_set_subset$Bad) * (1 - roc_df$tpr)

## Calculate percentile for the x-axis
percentile = seq(0, 1, length.out = length(cutcount))

## Calculate the difference between FPR and TPR for the KS statistic
ksdif = roc_df$fpr - roc_df$tpr
ks = max(abs(ksdif))

## Plot FPR and TPR against the percentile
plot(percentile, roc_df$fpr, type = 'l', xlab = 'Depth of File',
     ylab = 'Cumulative Proportion', col = 'purple',
     main = 'Kolmogorov-Smirnov Plot for Logistic Regression Model',
     xlim = c(0, 1), ylim = c(0, 1))
lines(percentile, roc_df$tpr, col = 'forestgreen', lwd = 1.5)

## Adding a line at slope = 1 for reference
abline(0, 1, lty = 2, col = 'grey')

## Annotate KS statistic on the plot
text(0.2, 0.9, paste('Kolmogorov-Smirnov statistic =', round(ks, 3)), cex = 0.8)

## Add legend
legend("bottomright",
       legend = c("False Positive Rate", "True Positive Rate"),
       col = c("purple", "forestgreen"),
       lty = 1, lwd = 2, bty = "n")

## Highlight the KS statistic on the plot
fprks = roc_df$fpr[which(abs(ksdif) == ks)]
tprks = roc_df$tpr[which(abs(ksdif) == ks)]
x = percentile[which(abs(ksdif) == ks)]
segments(x0 = x, y0 = fprks, x1 = x, y1 = tprks, col = 'red', lwd = 2, lty = 2)


#LDA MODEL
library(Rprofet)
library(caTools)
library(MASS)
library(gains)
library(ROCR)
library(readxl)
library(earth)
library(MASS)

set.seed(12)
n = dim(data)[1]
split = sample(1:n,size = n*0.6, replace = F)

# Train set
train_set = data[split,] 
data_train1 = subset(train_set, select = -c(MemberKey))

# Test set
test_set = data[-split,] 
data_test1 <- subset(test_set, select = -c(MemberKey))


lda.fit <- lda(Bad ~ DebtToIncomeRatio + AmountBorrowed + CurrentDelinquencies + 
                 DelinquenciesLast7Years + PublicRecordsLast10Years + FirstRecordedCreditLine_Year + 
                 TotalCreditLines + InquiriesLast6Months + CurrentCreditLines + 
                 BankcardUtilization + EmploymentStatus_Binary + Income_binary, data = data_train1)

# Summarize the model
lda.fit

ldapred <-  predict(lda.fit, data_test1)
lda.class <-  ldapred$class


table(lda.class, data_test1$Bad)

data_test1$ldapred = ldapred$posterior[,2]
lda.gains = gains(data_test1$Bad, data_test1$ldapred)
lda.gains

plot(lda.gains, main="Gains Table Plot For LDA Model")


library(ROCR)
library(ggplot2)

#the actual results and predictions
ldaresults <- as.data.frame(cbind(data_test1$Bad, data_test1$ldapred))
names(ldaresults)[1] <- 'Bad'
names(ldaresults)[2] <- 'ldapred'

# Create prediction object
new_pred3 = prediction(ldaresults$ldapred, ldaresults$Bad)

# Calculate ROC performance metrics
roc3_perf = performance(new_pred3, measure = "tpr", x.measure = "fpr")

# Extract TPR and FPR from the ROC performance object
roc3_df <- data.frame(
  fpr = roc3_perf@x.values[[1]], 
  tpr = roc3_perf@y.values[[1]]
)

# Calculate AUC using the ROCR package
auc_value <- performance(new_pred3, measure = "auc")@y.values[[1]]

# Plot the ROC curve using ggplot2
ggplot(data = roc3_df, aes(x = fpr, y = tpr)) +
  geom_line(colour = "black", size = 1) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red") +
  xlab("False Positive Rate") +
  ylab("True Positive Rate") +
  ggtitle(paste0("ROC Curve for LDA Model (AUC = ", round(auc_value, 2), ")")) +
  theme_minimal()


library(ROCR)

# Assuming you have ldaresults dataframe with actual results and predictions
ldaresults <- as.data.frame(cbind(data_test1$Bad, data_test1$ldapred))
names(ldaresults) <- c('Bad', 'ldapred')

# Create prediction object
new_pred3 <- prediction(predictions = ldaresults$ldapred, labels = ldaresults$Bad)

# Calculate ROC performance metrics
roc3_perf <- performance(new_pred3, "tpr", "fpr")

# Extract TPR and FPR from the ROC performance object
roc3_df <- data.frame(
  fpr = roc3_perf@x.values[[1]], 
  tpr = roc3_perf@y.values[[1]]
)

# Calculate counts for plotting based on the number of observations
cutcount3 = length(ldaresults$Bad) * roc3_df$fpr + length(ldaresults$Bad) * (1 - roc3_df$tpr)

# Calculate percentile for the x-axis
percentile3 = seq(0, 1, length.out = length(cutcount3))

# Calculate the difference between FPR and TPR for the KS statistic
ksdif3 = roc3_df$fpr - roc3_df$tpr
ks3 = max(abs(ksdif3))

# Plot FPR and TPR against the percentile
plot(percentile3, roc3_df$fpr, type = 'l', xlab = 'Depth of File',
     ylab = 'Cumulative Proportion', col = 'purple',
     main = 'Kolmogorov-Smirnov Plot for LDA Model',
     xlim = c(0, 1), ylim = c(0, 1))
lines(percentile3, roc3_df$tpr, col = 'forestgreen', lwd = 1.5)

# Adding a line at slope = 1 for reference
abline(0, 1, lty = 2, col = 'grey')

# KS statistic on the plot
text(0.2, 0.9, paste('Kolmogorov-Smirnov statistic =', round(ks3, 3)), cex = 0.8)


legend("bottomright",
       legend = c("False Positive Rate", "True Positive Rate"),
       col = c("purple", "forestgreen"),
       lty = 1, lwd = 2, bty = "n")

# Highlight the KS statistic on the plot
fprks3 = roc3_df$fpr[which(abs(ksdif3) == ks3)]
tprks3 = roc3_df$tpr[which(abs(ksdif3) == ks3)]
x3 = percentile3[which(abs(ksdif3) == ks3)]
segments(x0 = x3, y0 = fprks3, x1 = x3, y1 = tprks3, col = 'red', lwd = 2, lty = 2)







#Binning

library(Rprofet)
library(caTools)
library(MASS)
library(gains)
library(ROCR)
library(readxl)
library(earth)



prosper_data <- read.csv("C:/Users/micha/OneDrive/Desktop/Predictive/Final/finally/prosper.csv")
names(prosper)



input_vars <- prosper_data[, c("AmountRemaining", "BorrowerCity", "BorrowerState", "DebtToIncomeRatio", "IsBorrowerHomeowner", "ListingKey", "ListingNumber", "MemberKey", "LoanKey", "CurrentDelinquencies", "DelinquenciesLast7Years", "PublicRecordsLast10Years", "FirstRecordedCreditLine", "TotalCreditLines", "InquiriesLast6Months", "AmountDelinquent", "PublicRecordsLast12Months", "CurrentCreditLines", "OpenCreditLines", "RevolvingCreditBalance", "BankcardUtilization", "EmploymentStatus", "LengthStatusMonths", "Income", "BorrowerOccupation", "Bad")]
# Create ID
input_vars$ID <- c(1:nrow(input_vars))
sapply(input_vars, function(x) sum(is.na(x)))

# 3.FirstRecordedCreditLine (format)
format_date <- function(date_column) {
  return(substr(date_column, 1, 4))
}
input_vars$FirstRecordedCreditLine <- format_date(input_vars$FirstRecordedCreditLine)

# 4.Change IsBorrowerHomeowner from "TRUE/FALSE" to "0/1"
input_vars$IsBorrowerHomeowner <- ifelse(
  input_vars$IsBorrowerHomeowner == TRUE, 1, 0)

# write.csv(input_vars, file = "C:\\Users\\logan\\OneDrive - South Dakota State University - SDSU\\Predictive Analytics I\\Final Project\\input_Vars.csv")

# 5.BorrowerOccupation
input_vars$BorrowerOccupation <- ifelse(input_vars$BorrowerOccupation %in% c("Profession that is not part of t", "Professional"), "Other", input_vars$BorrowerOccupation)

# Categorization based on occupation
input_vars <- input_vars %>%
  mutate(BorrowerOccupation = case_when(
    BorrowerOccupation %in% c("Nurse's Aide", "Nurse - Licensed Practical Nurse", 
                              "Nurse - Registered Nurse (RN)", "Medical Technician",
                              "Dentist", "Doctor", "Pharmacist") ~ "Medical and Healthcare",
    BorrowerOccupation %in% c("Engineer - Chemical", "Engineer - Electrical", 
                              "Engineer - Mechanical") ~ "Engineering",
    BorrowerOccupation %in% c("Teacher", "Professor", "Teacher's Aide",
                              startsWith(BorrowerOccupation, "Student")) ~ "Education",
    BorrowerOccupation %in% c("Accountant/CPA", "Investor", "Executive") ~ "Business and Finance",
    BorrowerOccupation %in% c("Civil Service", "Military Enlisted", "Military Officer",
                              "Police Officer/Correction Office", "Fireman", "Postal Service") ~ "Public Service",
    BorrowerOccupation %in% c("Computer Programmer", "Scientist", "Chemist", "Biologist") ~ "Science and Technology",
    BorrowerOccupation %in% c("Attorney", "Secretary/Administrative Assista", "Clerical") ~ "Legal and Administrative",
    BorrowerOccupation %in% c("Tradesman - Carpenter", "Tradesman - Electrician", 
                              "Tradesman - Mechanic", "Tradesman - Plumber", "Construction") ~ "Trades and Skilled Labor",
    BorrowerOccupation %in% c("Food Service", "Food Service Management", 
                              "Retail Management", "Sales - Commission", "Sales - Retail",
                              "Waiter/Waitress") ~ "Service Industry",
    TRUE ~ "Other"
  ))


library(ggplot2)
library(dplyr)
library(pracma)
library(corrplot)
library(MASS)
library(tidyverse)
library(caret)
library(tidyr)
library(stats)
library(Rprofet)
library(earth)
library(faraway)
library(lattice)
library(gains)
library(maps)
#Split into training and testing datasets
set.seed(123)

# Split the dataset into training (60%) and testing (40%) sets
split_index <- createDataPartition(input_vars$Bad, p = 0.60, list = FALSE)
# Create training set
train_data <- input_vars[split_index, ]
# Create testing set
test_data <- input_vars[-split_index, ]
#Sizes of each data subset
dim(train_data)
dim(test_data)


binData = BinProfet(data = input_vars, id = "ID", target = "Bad", num.bins = 12)

names(binData)
summary(binData)
str(binData)

#Plot binned data
for (i in 3:27) {
  WOEplotter(binData, "Bad", names(binData)[i])
}

#How to manually change bin cuts
#data$UtilityBins=cut(data$Utility,breaks=c(-Inf,0,.01,.25,.5,.90,Inf),right = F)


WOEdata = WOEProfet(data = binData, id = "ID", target = "Bad")
names(WOEdata)

#Get information values for each variable
head(WOEdata$IV[order(-WOEdata$IV$IV),],20)

view(WOEdata$WOE)














