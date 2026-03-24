library(dplyr)
library(VIM)
library(ggplot2)
library(VIM)
library(caret)
library(caTools)
library(randomForest)


#data import
attacksData = read.csv("D:\\Analyze-Network-Data-with-R-Programming\\UNSW-NB15_uncleaned.csv")


####################Data Cleaning#####################

######Dependent variables(attack_cat,label)#######
str(attacksData)

#Change data type of label
attacksData$label = as.integer(gsub("[^01]", "",attacksData$label))
summary(attacksData$label)

# ===== Identify the mismatch =====
# Check how many attacks vs labels
View(attacksData)

attacksData <- attacksData %>%
  mutate(
    # fix labels based on attack_cat
    label = case_when(
      is.na(label) & !is.na(attack_cat) & attack_cat != "Normal" ~ 1,
      is.na(label) & !is.na(attack_cat) & attack_cat == "Normal" ~ 0,
      TRUE ~ label
    ),
    # fix attack_cat based on label
    attack_cat = case_when(
      label == 0 & is.na(attack_cat) ~ "Normal",
      TRUE ~ attack_cat
    )
  )

#Replace the rest of NA values with hotdeck
attacksData = hotdeck(attacksData, variable="label", domain_var = "attack_cat", imp_var = F)
attacksData = hotdeck(attacksData, variable="attack_cat", domain_var = "label", imp_var = F)

#Verify the fix
summary(attacksData$label)
unique(attacksData$attack_cat)

#######Independent Variables(spkts, dpkts)######

#change data types to integer
attacksData$spkts = as.integer(gsub("[^0-9]", "",attacksData$spkts))
attacksData$dpkts = as.integer(gsub("[^0-9]", "",attacksData$dpkts))


unique(attacksData$spkts)
summary(attacksData$spkts)
unique(attacksData$dpkts)
summary(attacksData$dpkts)

#replace NA Values in spkts, dpkts
attacksData$spkts = replace(attacksData$spkts, is.na(attacksData$spkts), median(attacksData$spkts, na.rm = T))

set.seed(123)  # seed for result consistency
attacksData = hotdeck(attacksData, variable="dpkts", domain_var = "spkts", imp_var = FALSE)
attacksData = hotdeck(attacksData, variable="dpkts", ord_var = "spkts",imp_var = FALSE)

summary(attacksData$spkts)
summary(attacksData$dpkts)


##########EDA#########
ggplot(attacksData, aes(spkts)) +
  geom_histogram(col="#1b98e0") +
  scale_x_continuous(limits=c(0,500))

ggplot(attacksData, aes(dpkts)) +
  geom_histogram(col="#1b98e0") +
  scale_y_log10()

#relationship
ggplot(inNormal, aes(spkts,dpkts)) + 
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Correlation between spkts and dpkts in Normal Condition")

ggplot(inAttack, aes(spkts,dpkts)) + 
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Correlation between spkts and dpkts in Attack Condition")

#######Data Analysis#######
#1st analysis question 
#Is the volume of source and destination packets significantly higher in attacks compared to normal traffic? 

attack_label = factor(attacksData$label,
                      levels = c(0,1),
                      labels = c("Normal","Attack"))

spkts_res = wilcox.test(spkts ~label, data=attacksData)
dpkts_res = wilcox.test(dpkts ~label, data=attacksData)

spkts_res
dpkts_res

#For each label(Normal and Attack), find median
attacksData %>%
  group_by(label) %>%
  summarise(
    Median_Spkts = median(spkts)
  )

attacksData %>%
  group_by(label) %>%
  summarise(
    Median_dpkts = median(dpkts)
  )
  



#2nd analysis question 
#Does the normal 'conversation' between sender and receiver break down during an attack? 

inNormal = attacksData %>%
  filter(label == 0)

inAttack = attacksData %>%
  filter(label == 1)

#spearman result
spearman_result_inAttack = cor.test(inAttack$spkts, inAttack$dpkts, method = "spearman")
spearman_result_inNormal = cor.test(inNormal$spkts, inNormal$dpkts, method = "spearman")

#display result
print(spearman_result_inAttack)
print(spearman_result_inNormal)





#3rd analysis question
#To what extent can source and destination packet counts be utilized to accurately detect an attack? 

###random forest

#Train test split
set.seed(123)
split <- sample.split(attacksData$label, SplitRatio = 0.8)
training_set <- subset(attacksData, split == TRUE)
test_set <- subset(attacksData, split == FALSE)

#Ensure label is a factor
training_set$label <- as.factor(training_set$label)
test_set$label <- factor(test_set$label, levels = levels(training_set$label))


#Random Forest model
rf <- randomForest(label ~ spkts+dpkts,
                   data = training_set,
                   ntree = 500, mtry=2)

#Make predictions
predictions <- predict(rf, newdata = test_set)

#Ensure predictions have same levels as test set
predictions <- factor(predictions, levels = levels(test_set$label))

#Confusion matrix
confusionMatrix(predictions, test_set$label)

#Hyperparameter tuning
randomForest(label ~ spkts+dpkts, data = training_set)
randomForest(label ~ spkts+dpkts, data = training_set, ntree = 500, mtry=2)
randomForest(label ~ spkts+dpkts, data = training_set, ntree = 1500, mtry=2)





