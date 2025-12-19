install.packages("leaps")
install.packages("corrplot")
install.packages("caret", dependencies = c("Depends", "Suggests"))
install.packages("randomForest")
install.packages("pROC")
install.packages("keras")
library(dplyr)
library(ggplot2)
library(corrplot)
library(caret)
library(e1071)
library(randomForest)
library(pROC)
library(keras)

bank <- read.csv("bank (edited).csv", header = TRUE)
str(bank)
bank$job <- as.factor(bank$job)
bank$marital <- as.factor(bank$marital)
bank$education <- factor(bank$education,
                         levels = c("primary", "secondary", "tertiary"))
bank$default <- as.factor(bank$default)
bank$housing <- as.factor(bank$housing)
bank$loan <- as.factor(bank$loan)
bank$contact <- as.factor(bank$contact)
month_order <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep",
                 "oct", "nov", "dec")
bank <- bank %>% mutate(month = factor(month, levels = month_order))
bank$poutcome <- as.factor(bank$poutcome,
                           levels = c("failure", "success", "other", "unknown"))
bank$y <- as.factor(bank$y)

ggplot(data = bank, mapping = aes(x = y, y = age, fill = y)) + geom_boxplot() + 
  labs(title = "Age against Outcome", x = "Outcome", y = "Age")
ggplot(data = bank, mapping = aes(x = y, y = balance, fill = y)) + 
  geom_boxplot() + labs(title = "Yearly balance vs Outcome", x = "Outcome",
                        y = "Balance")
ggplot(data = bank, mapping = aes(x = y, y = day, fill = y)) + geom_boxplot() +
  labs(title = "Last contact day vs Outcome", x = "Outcome", y = "Day")
ggplot(data = bank, mapping = aes(x = y, y = duration, fill = y)) + 
  geom_boxplot() + labs(title = "Call Duration vs Outcome", x = "Outcome",
                        y = "Duration")
ggplot(data = bank, mapping = aes(x = y, y = campaign, fill = y)) + 
  geom_boxplot() + labs(title = "Number of Contacts During Campaign vs Outcome",
                        x = "Outcome", y = "No. of contacts")
ggplot(data = bank, mapping = aes(x = y, y = pdays, fill = y)) + 
  geom_boxplot() + labs(title = "Days after last contact vs Outcome", x = 
                          "Outcome", y = "No. of days")
ggplot(data = bank, mapping = aes(x = y, y = previous, fill = y)) + 
  geom_boxplot() + labs(title = "Previous Campaign Contacts vs Outcome",
                        x = "Outcome", y = "No. of previous contacts")

ggplot(data = bank, mapping = aes(x = job, fill = y)) + geom_bar() + 
  labs(title = "Job vs Outcome", x = "Job", y = "Outcome") + 
  theme(axis.text = element_text(angle = 45, hjust = 1, size = 8))
ggplot(data = bank, mapping = aes(x = marital, fill = y)) + geom_bar() +
  labs(title = "Martial Status vs Outcome", x = "Marital Status", y = "Outcome")
 + theme(axis.text = element_text(angle = 45, hjust = 1, size = 8))
ggplot(data = bank, mapping = aes(x = education, fill = y)) + geom_bar() + 
  labs(title = "Education Level vs Outcome", x = "Education level",
       y = "Outcome") + theme(axis.text = element_text(angle = 45, hjust = 1,                                                        
                                                       size = 8))
ggplot(data = bank, mapping = aes(x = default, fill = y)) + geom_bar() +
  labs(title = "Client credit in default vs Outcome", x = "Credit in Default", 
       y = "Outcome")
ggplot(data = bank, mapping = aes(x = housing, fill = y)) + geom_bar() + 
  labs(title = "Client has a Housing Loan vs 
       Outcome", 
       x = "Housing Loan")
ggplot(data = bank, mapping = aes(x = loan, fill = y)) + geom_bar() + labs(
  title = "Clinet has a Personal Loan vs
  Outcome", x = "Personal Loan")
ggplot(data = bank, mapping = aes(x = contact, fill = y)) + geom_bar() + labs(
  title = "Contact Method vs Outcome", x = "Contact Method")
ggplot(data = bank, mapping = aes(x = month, fill = y)) + geom_bar() + labs(
  title = "Month of Contact vs Outcome", x = "Month of Contact") + 
  theme(axis.text = element_text(angle = 45, hjust = 1, size = 8))
ggplot (data = bank, mapping = aes(x = poutcome, fill = y)) + geom_bar() + labs(
  title = "Previous Campaign Outcome vs 
  Current Campaign Outcome", x = "Previous Outcome") + 
  theme(axis.text = element_text(angle = 45, hjust = 1, size = 8))

#Multicolinearity check on numeric vs numeric, to avoid confusing the glm
ggplot(data = bank, mapping = aes(x = age, y = balance)) + geom_point()
ggplot(data = bank, mapping = aes(x = age, y = day)) + geom_point()
ggplot(data = bank, mapping = aes(x = age, y = duration)) + geom_point()
ggplot(data = bank, mapping = aes(x = age, y = campaign)) + geom_point()
ggplot(data = bank, mapping = aes(x = age, y = pdays)) + geom_point()
ggplot(data = bank, mapping = aes(x = age, y = previous)) + geom_point()

ggplot(data = bank, mapping = aes(x = balance, y = day)) + geom_point()
ggplot(data = bank, mapping = aes(x = balance, y = duration)) + geom_point()
ggplot(data = bank, mapping = aes(x = balance, y = campaign)) + geom_point()
ggplot(data = bank, mapping = aes(x = balance, y = pdays)) + geom_point()
ggplot(data = bank, mapping = aes(x = balance, y = previous)) + geom_point()

ggplot(data = bank, mapping = aes(x = day, y = duration)) + geom_point()
ggplot(data = bank, mapping = aes(x = day, y = campaign)) + geom_point()
ggplot(data = bank, mapping = aes(x = day, y = pdays)) + geom_point()
ggplot(data = bank, mapping = aes(x = day, y = previous)) + geom_point()

ggplot(data = bank, mapping = aes(x = duration, y = campaign)) + geom_point()
ggplot(data = bank, mapping = aes(x = duration, y = pdays)) + geom_point()
ggplot(data = bank, mapping = aes(x = duration, y = previous)) + geom_point()

ggplot(data = bank, mapping = aes(x = campaign, y = pdays)) + geom_point()
ggplot(data = bank, mapping = aes(x = campaign, y = previous)) + geom_point()

ggplot(data = bank, mapping = aes(x = pdays, y = previous)) + geom_point()

#M
table(bank$job, bank$marital, bank$education, bank$default, bank$housing,
      bank$loan, bank$contact, bank$month, bank$poutcome)
#Data partitioning- preparing training and testing data in order to test the
#models
library(caret)
set.seed(123)
banktrain <- createDataPartition(y = bank$y, p = 0.8, list = FALSE)
str(banktrain)
bank_train_data <- bank[banktrain, ]
bank_test_data <- bank[-banktrain, ]
nrow(bank_train_data)
nrow(bank_test_data)

#GLM method
bank_glm <- glm(y ~., data = bank_train_data, family = "binomial")
summary(bank_glm)
bank_glm_probability <- predict(bank_glm, newdata = bank_test_data, 
                            type = "response")
bank_glm_predict <- factor(ifelse(bank_glm_probability > 0.5, "yes", "no"),
                           levels = c("no", "yes"))
confusionMatrix(bank_glm_predict, bank_test_data$y)
glm_roc <- roc(bank_test_data$y, bank_glm_probability)
plot(glm_roc, col = "pink", main = "ROC Curve for GLM")
auc(glm_roc)

#SVM method
library(caret)
library(kernlab)
ctrl <- trainControl(method = "cv", number = 5, classProbs = TRUE, 
                     summaryFunction = twoClassSummary)
set.seed(123)
bank_svm <- train(y ~., data = bank_train_data_clean, 
                  method = "svmRadial", trControl = ctrl, metric = "ROC")
bank_svm_prob <- predict(bank_svm, newdata = bank_test_data_clean, 
                         type = "prob")
library(pROC)
svm_roc <- roc(bank_test_data_clean$y, bank_svm_prob$yes)
plot(svm_roc, col ="purple", main = "ROC Curve for SVM")
auc(svm_roc)


#Random Forest method
library(caret)
set.seed(123)
bank_train_data_clean <- na.omit(bank_train_data)
bank_rf <- randomForest(y ~., data = bank_train_data_clean, mtry = 5, 
                        ntree = 500, importance = TRUE)
bank_rf_predicts <- predict(bank_rf, newdata = bank_test_data_clean, type = 
                              "class")
confusionMatrix(bank_rf_predicts, bank_test_data_clean$y)

#Deep learning method (caret)
library(caret)
set.seed(123)
bank_neural_network <-train(y ~., data = bank_train_data_clean, method = "nnet",
                             trace = FALSE, tuneGrid = expand.grid(size = 5, 
                            decay = 0.1), trControl = trainControl(method 
                                 = "cv", classProbs = TRUE))
bank_neural_network_predict <- predict(bank_neural_network, newdata = 
                                        bank_test_data_clean)
bank_neural_network_prob <- predict(bank_neural_network, newdata = 
                                      bank_test_data_clean, type = "prob")$yes
library(pROC)
nn_roc <- roc(bank_test_data_clean$y, bank_neural_network_prob)
plot(nn_roc, col = "yellow", main = "ROC Curve for Neural Network")
auc(nn_roc)