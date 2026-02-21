#importing libraries and attaching the Weekly data set for convenience
library(ISLR2)
library(class)
attach(Weekly)
View(Weekly)

# A
summary(Weekly)

x<-cor(Weekly[, c("Lag1","Lag2","Lag3","Lag4","Lag5","Today")]) #calculating correlation matrix
x
max(x[x != 1]) # excluding 1 Correlations from variables with themselves and getting max correlatiion
min(x)
pairs(Weekly[, c("Lag1","Lag2","Lag3","Lag4","Lag5","Today")], main="Weekly Returns")#scatterplotmatrix

# the correlations are very small, ranging from -0,07 to 0,06 indicating limited to nonexistant predictive power.

# B
logical_regression <- glm( Direction ~ Lag1 + Lag2 + Lag3 + Lag4 + Lag5 + Volume, family = binomial ) # ANOVA for regression of Direction
summary(logical_regression)

# the intercept and Lag2 are significant.

# C
contrasts(Direction) #verifying dummy variable
predicted_outcomes <- predict(logical_regression, type = "response") > 0.5 #filtering responses 
table(ifelse(predicted_outcomes, "Up_m", "Down_m"), Direction) #comparing TP as well as FP and TN and FN
(54+557)/(54+48+430+557)
# sensitivity is 0.5611. This indicates that the logistic regression correctly predicts the majority of up scenarios, but also produces a larg number of false positives -> incorrectly predicting up  movements where the test data showes a downturn.

# D
training_data <- (Year < 2009) #excluding data from after 2009
against_train <- glm(Direction ~ Lag2, data = Weekly[training_data, ], family = binomial) #setting up regression
pred_against_train <- predict(against_train, Weekly[!training_data, ], type = "response") > 0.5 #predicting the movement of the stock based on t-2 values
table(ifelse(pred_against_train, "Up_m", "Down_m"), Weekly[!training_data, ]$Direction) #getting summary
(9+56)/(9+5+34+56)
# the fraction of correct predictions is 0.626

# G
X_train <- Weekly[training_data,   "Lag2", drop = FALSE]
X_test  <- Weekly[!training_data,  "Lag2", drop = FALSE]
y_train <- Weekly[training_data,   "Direction"]
y_test  <- Weekly[!training_data,  "Direction"]

set.seed(1)
knn_pred <- knn(X_train, X_test, y_train, k = 1) # Setting up prediction based on K nearest neighbour

confidence_matrix <- table(Predicted = knn_pred, Actual = y_test)
accuracy <- mean(knn_pred == y_test)

summary(confidence_matrix)
summary(accuracy)
# the accuracy of the prediction is 0.5 which indicates limited prediction value 
