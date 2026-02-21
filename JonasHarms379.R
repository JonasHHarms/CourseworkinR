Auto <- read.table("~/Documents/Auto.data", header = T, na.strings = "?", stringsAsFactors = T)
View(Auto)

# a)
pairs(Auto, cex=0.2)

# b)
Autoquant <- subset(Auto, select= -name)
cor(Autoquant)

# c)
MLR <- lm(formula=mpg ~. , data=Autoquant)
summary(MLR)
#   i) Yes, the relationship is significant as indicated by the adj. coefficient of determination of 0.8182. However, not all dependent variables are different from zero with stat. significance.
#   ii) These are indicated by their absolute t values are < 1.96. Insignificant predictors include cylinders, horsepower, accelleration. Leaving only the intercept displacement weight year and origin.
#   iii) the mpg dependent variable increases by 0.7508 for a one unit increase in year 

# d)
par(mfrow = c(2,2))
plot(MLR, cex=0.2)
#   i) 
#   ii) one large outlier for the Leverages risiduals

# e)
summary(lm(mpg ~. + weight:horsepower, data=Autoquant))
summary(lm(mpg~. + acceleration:horsepower, data=Autoquant))
summary(lm(mpg~. + cylinders:weight, data=Autoquant))
#   i)

# f)
par(mfrow = c(2,2))
plot(Auto$horsepower, Auto$mpg, cex= 0.2)
plot(sqrt(Auto$horsepower), Auto$mpg, cex= 0.2)
plot(log(Auto$horsepower), Auto$mpg, cex= 0.2)
plot(Auto$horsepower^2, Auto$mpg, cex11= 0.2)
### Question 13

> This question should be answered using the `Weekly` data set, which is part
> of the `ISLR2` package. This data is similar in nature to the `Smarket` data
> from this chapter's lab, except that it contains 1,089 weekly returns for 21
> years, from the beginning of 1990 to the end of 2010.
>
> a. Produce some numerical and graphical summaries of the `Weekly` data. Do
>    there appear to be any patterns?

```{r, message = FALSE, warning = FALSE}
library(MASS)
library(class)
library(tidyverse)
library(corrplot)
library(ISLR2)
library(e1071)
```

```{r}
summary(Weekly)
corrplot(cor(Weekly[, -9]), type = "lower", diag = FALSE, method = "ellipse")
```

Volume is strongly positively correlated with Year. Other correlations are
week, but Lag1 is negatively correlated with Lag2 but positively correlated
with Lag3.

> b. Use the full data set to perform a logistic regression with `Direction` as
>    the response and the five lag variables plus `Volume` as predictors. Use
>    the summary function to print the results. Do any of the predictors appear
>    to be statistically significant? If so, which ones?

```{r}
fit <- glm(
  Direction ~ Lag1 + Lag2 + Lag3 + Lag4 + Lag5 + Volume,
  data = Weekly,
  family = binomial
)
summary(fit)
```

Lag2 is significant.

> c. Compute the confusion matrix and overall fraction of correct predictions.
>    Explain what the confusion matrix is telling you about the types of
>    mistakes made by logistic regression.

```{r}
contrasts(Weekly$Direction)
pred <- predict(fit, type = "response") > 0.5
(t <- table(ifelse(pred, "Up (pred)", "Down (pred)"), Weekly$Direction))
sum(diag(t)) / sum(t)
```

The overall fraction of correct predictions is 0.56. Although logistic
regression correctly predicts upwards movements well, it incorrectly predicts
most downwards movements as up.

> d. Now fit the logistic regression model using a training data period from
>    1990 to 2008, with `Lag2` as the only predictor. Compute the confusion
>    matrix and the overall fraction of correct predictions for the held out
>    data (that is, the data from 2009 and 2010).

```{r}
train <- Weekly$Year < 2009

fit <- glm(Direction ~ Lag2, data = Weekly[train, ], family = binomial)
pred <- predict(fit, Weekly[!train, ], type = "response") > 0.5
(t <- table(ifelse(pred, "Up (pred)", "Down (pred)"), Weekly[!train, ]$Direction))
sum(diag(t)) / sum(t)
```

> e. Repeat (d) using LDA.

```{r}
fit <- lda(Direction ~ Lag2, data = Weekly[train, ])
pred <- predict(fit, Weekly[!train, ], type = "response")$class
(t <- table(pred, Weekly[!train, ]$Direction))
sum(diag(t)) / sum(t)
```

> f. Repeat (d) using QDA.

```{r}
fit <- qda(Direction ~ Lag2, data = Weekly[train, ])
pred <- predict(fit, Weekly[!train, ], type = "response")$class
(t <- table(pred, Weekly[!train, ]$Direction))
sum(diag(t)) / sum(t)
```

> g. Repeat (d) using KNN with $K = 1$.

```{r}
fit <- knn(
  Weekly[train, "Lag2", drop = FALSE],
  Weekly[!train, "Lag2", drop = FALSE],
  Weekly$Direction[train]
)
(t <- table(fit, Weekly[!train, ]$Direction))
sum(diag(t)) / sum(t)
```


