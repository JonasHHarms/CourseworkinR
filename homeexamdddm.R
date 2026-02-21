library(boot)
library(DescTools)
library(dplyr)
library(corrplot)
library(stats)
library(caret)
library(glmnet)
library(glue)
library(class)
library(performance)
library(pROC)

set.seed(1337)
fulldata <- read.csv("~/Downloads/DDDM 2025 - Home Assignment.csv")
# summary(fulldata)
#First got to clean Data up 
fulldata[duplicated(fulldata[, c("patent", "appln_id")]) | duplicated(fulldata[, c("patent", "appln_id")], fromLast = TRUE),]
fulldata$patent <- as.character(fulldata$patent)
fulldata$appln_id <- as.character(fulldata$appln_id)
na_count <- fulldata %>%
    filter(!complete.cases(.)) %>%
    nrow()
na_count / nrow(fulldata) # 14% of rows have at least one row with missing data
na_per_column <- fulldata %>%
    summarise(across(everything(), ~sum(is.na(.))))
na_per_column   


# hist(fulldata$collateral) #f patent has been pledged as collateral== if there was a loan granted based on the patent
coll_by_year <- table(fulldata$filing, fulldata$collateral)
prop_coll_by_year <- prop.table(coll_by_year,1)
prop_coll_by_year
barplot(t(prop_coll_by_year),
        beside= FALSE,
        legend.text= colnames(prop_coll_by_year),
        args.legend= list(x = "bottom", title = "Collateral"), # industry might also rrefer to the higher cathegory, include that
        main= "Proportion of Collateral Usage By Year",
        xlab= "Year",
        ylab= "Proportion",
        las = 2,
        cex.names= 0.8) # right away we observe little collateral after 2013, regime change? -- affects year and patent age 

# hist(fulldata$filing) #filing year
fulldata$patent_age <- (max(fulldata$filing)-fulldata$filing)
# hist(fulldata$patent_age)
fulldata$filing <- scale(fulldata$filing)

# hist(fulldata$tech_field) # technology field

fulldata$tech_field <- as.factor(fulldata$tech_field)
#Electrical engineering #1. Electrical machinery, apparatus, energy #2. Audio-visual technology #3. Telecommunications #4. Digital communication #5. Basic communication processes #6. Computer technology #7. IT methods for management #8. Semiconductors
fulldata$over_field[fulldata$tech_field %in% c(1,2,3,4,5,6,7,8)] <- 1
#Instruments #9. Optics #10. Measurement #11. Analysis of biological materials #12. Control #13. Medical technology
fulldata$over_field[fulldata$tech_field %in% c(9,10,11,12,13)] <- 2 
#Chemistry #14. Organic fine chemistry #15. Biotechnology #16. Pharmaceuticals #17. Macromolecular chemistry, polymers #18. Food chemistry #19. Basic materials chemistry ##20. Materials, metallurgy #21. Surface technology, coating #22. Micro-structural and nano-technology #23. Chemical engineering #24. Environmental technology
fulldata$over_field[fulldata$tech_field %in% c(14,15,16,17,18,19,20,21,22,23,24)] <- 3
#Mechanical engineering #25. Handling #26. Machine tools #27. Engines, pumps, turbines #28. Textile and paper machines ##29. Other special machines #30. Thermal processes and apparatus #31. Mechanical elements #32. Transport
fulldata$over_field[fulldata$tech_field %in% c(25,26,27,28,29,30,31,32)] <- 4
#Other fields #33. Furniture, games #34. Other consumer #35 Civil engeneering 
fulldata$over_field[fulldata$tech_field %in% c(33,34,35)] <- 5
fulldata$over_field <- as.factor(fulldata$over_field)
# hist(fulldata$many_field) # if the patent is allocated to other fields -> this alerts me of multicolinearity in the techfields, check if i can adjust for that, correlates with scope
coll_by_manyfield <- table(fulldata$many_field, fulldata$collateral)
prop_coll_by_manyfield <- prop.table(coll_by_manyfield,1)
prop_coll_by_manyfield
barplot(t(prop_coll_by_manyfield),
        beside= FALSE,
        legend.text= colnames(prop_coll_by_manyfield),
        args.legend= list(x = "bottom", title = "Collateral"), # industry might also rrefer to the higher cathegory, include that
        main= "Proportion of Collateral Usage By manyfield",
        xlab= "manyfield",
        ylab= "Proportion",
        las = 2,
        cex.names= 0.8)
fulldata$many_field <- as.factor(fulldata$many_field) # Does not seem to show any trend

# hist(fulldata$patent_scope)#number of distinct 4-digit subclasses of the International Patent Classification the invention is allocated to
fulldata$patent_scope <- Winsorize(fulldata$patent_scope,val=quantile(fulldata$patent_scope,probs=c(0.0,0.95),na.rm = TRUE))
fulldata$patent_scope <- as.factor(fulldata$patent_scope) # winsorisation makes sense as this is the count of 4-digit sub classes and 0% in the oecd paper have more than 4 of em 

# hist(fulldata$family_size) #the number of patent offices at which a given invention has been protected
fulldata$family_size <- Winsorize(fulldata$family_size,val=quantile(fulldata$family_size,probs=c(0.0,0.95),na.rm = TRUE))

# hist(fulldata$grant_lag) #time elapsed betw een the filing and grant dates, in number of days
fulldata$grant_lag <- (fulldata$grant_lag/365) #converting to years
fulldata$grant_lag <- Winsorize(fulldata$grant_lag,val=quantile(fulldata$grant_lag,probs=c(0.0,0.99),na.rm = TRUE))

# hist(fulldata$bwd_cits) #number of backw ard patent citations, how much i relied on other research -- should have negative correl withz radicalness or generality etc
fulldata$bwd_cits <- Winsorize(fulldata$bwd_cits,val=quantile(fulldata$bwd_cits,probs=c(0.0,0.995),na.rm = TRUE))

# hist(fulldata$npl_cits) #number of non-patent literature citations
fulldata$npl_cits <- Winsorize(fulldata$npl_cits,val=quantile(fulldata$npl_cits,probs=c(0.0,0.95),na.rm = TRUE))
fulldata$npl_present[fulldata$npl_cits > 0] <- 1 
fulldata$npl_present[fulldata$npl_cits == 0] <- 0 
fulldata$npl_present <- as.factor(fulldata$npl_present)
fulldata$bwd2nplRatio[fulldata$npl_cits > 0] <- (fulldata$bwd_cits[fulldata$npl_cits > 0] / fulldata$npl_cits[fulldata$npl_cits > 0]) 
fulldata$bwd2nplRatio[fulldata$npl_cits == 0] <- 0

# hist(fulldata$claims) #number of claims made in the patent
fulldata$claims <- Winsorize(fulldata$claims,val=quantile(fulldata$claims,probs=c(0.0,0.95),na.rm = TRUE))

# hist(fulldata$claims_bwd) #number of claims over number of backward patent citations == ratio of claims / bwd_cits taken ideas from
# View(filter(fulldata, is.na(fulldata$claims_bwd))) # when there are no bwd_cites this gets NA
fulldata$claims_bwd[is.na(fulldata$claims_bwd)] <- fulldata$claims[is.na(fulldata$claims_bwd)] # replacing NAs with the claims made
fulldata$claims_bwd <- Winsorize(fulldata$claims_bwd,val=quantile(fulldata$claims_bwd,probs=c(0.0,0.99),na.rm = TRUE))

# hist(fulldata$fwd_cits5) #number of patent citations received up to 5 years after publication
# View(filter(fulldata, (fulldata$fwd_cits5>fulldata$fwd_cits7))) # check for data where 7 year is smaller than 5 which would not make sense
fulldata$fwd_cits5 <- Winsorize(fulldata$fwd_cits5,val=quantile(fulldata$fwd_cits5,probs=c(0.0,0.95),na.rm = TRUE))

# hist(fulldata$fwd_cits7) #number of patent citations received up to 7 years after publication
fulldata$fwd_cits7 <- Winsorize(fulldata$fwd_cits7,val=quantile(fulldata$fwd_cits7,probs=c(0.0,0.95),na.rm = TRUE))
fulldata$nobody_cared[fulldata$fwd_cits7 == 0] <- 1 
fulldata$nobody_cared[fulldata$fwd_cits7 > 0] <- 0 
fulldata$nobody_cared <- as.factor(fulldata$nobody_cared)
fulldata$latecits <- (fulldata$fwd_cits7-fulldata$fwd_cits5)

# hist(fulldata$breakthrough) #1 if the patent belongs to the top 1% highly cited patents up to 5 years after publication
fulldata <- fulldata %>%
    group_by(tech_field) %>%
    mutate(
        field_threshold = quantile(fwd_cits5, 0.99, na.rm = TRUE),
        breakthrough = ifelse(fwd_cits5 >= field_threshold, 1, breakthrough)
    ) %>%
    ungroup()
#Data didnt reflect criteria 
break_dance <- table(fulldata$tech_field, fulldata$breakthrough)
barplot(t(break_dance),
        beside= FALSE,
        legend.text= colnames(break_dance),
        args.legend= list(x = "right", title = "breakthrough"), 
        main= "breakthroughts by Tech Field",
        xlab= "Technology Field",
        ylab= "number",
        las = 2,
        cex.names= 0.8)
fulldata$breakthrough <- as.factor(fulldata$breakthrough)


# hist(fulldata$generality) #generality index, dispersion of citings  patents over tech classes
# View(filter(fulldata, is.na(fulldata$generality)))
# View(filter(fulldata, fulldata$fwd_cits5==0)) # if fwd_cites is 0, generallity is missing
fulldata$generality[fulldata$fwd_cits5==0] <- 0 # if they are never cited it cant be generally appliceable
fulldata <- na.omit(fulldata[!is.na(fulldata$generality), ])

# hist(fulldata$originality)#originality index, only refers to other patents = 1-% of citations made per class
# View(filter(fulldata, is.na(fulldata$originality)))
# View(filter(fulldata, fulldata$bwd_cits==0)) # if bwd_cites is 0, originality is missing
fulldata$originality[fulldata$bwd_cits==0] <- 1 # if it doesnt rely on any other parttern, it has to be original
fulldata <- na.omit(fulldata[!is.na(fulldata$originality), ])

# hist(fulldata$radicalness) #radicalness index, does it tend to cite more from fields other than its own = more radical "as it builds upon paradigms that differ from the one to which it is applied."
# View(filter(fulldata, is.na(fulldata$radicalness)))
# View(filter(fulldata, fulldata$bwd_cits==0)) # if bwd_cites is 0, radicalness is missing
fulldata$radicalness[fulldata$bwd_cits==0] <- 0 # if it doesnt rely on any other parttern, it cant be citing different fields

# hist(fulldata$renewal) #life duration of the granted patent, in number of years
fulldata$renewal <- Winsorize(fulldata$renewal,val=quantile(fulldata$renewal,probs=c(0.0,0.95),na.rm = TRUE))

# hist(fulldata$quality_index_6) #composite index of patent quality, based on 6 components but scaled 0-1 

# hist(fulldata$loan_year) #year in which the patent has been pledged as collateral
spending_year <- table(fulldata$loan_year[fulldata$collateral ==1], fulldata$collateral[fulldata$collateral ==1])
barplot(t(spending_year),
        beside= FALSE,
        legend.text= colnames(spending_year),
        args.legend= list(x = "left", title = "collsTS"), # industry might also rrefer to the higher cathegory, include that
        main= "annual collTS",
        xlab= "year",
        ylab= "number",
        las = 2,
        cex.names= 0.8)
#View(filter(fulldata, fulldata$filing > fulldata$loan_year, fulldata$collateral == 1))
fulldata <- fulldata %>%
    filter(!(filing > loan_year & collateral == 1)) # 52 patents recived loans before existing
# hist(fulldata$amount) #loan amount
fulldata <- fulldata %>%
    filter(!( amount = 0 & collateral == 1)) # 74 patents recived a loan of 0


fulldata$collateral <- as.factor(fulldata$collateral)
# 1A
smoldata <- fulldata %>% select(tech_field, family_size, bwd_cits, claims, fwd_cits7, collateral)
summary(smoldata)

smoldata_apprropriate <- smoldata %>% select(family_size, bwd_cits, claims, fwd_cits7)
appropriate_mean_stdev <- sapply(smoldata_apprropriate, function(x) c(mean=mean(x), sd=sd(x)))
appropriate_mean_stdev
fulldata$collateral <- as.factor(fulldata$collateral)
cor(smoldata_apprropriate)

share_collat <- mean(smoldata$collateral == "1")
share_collat

# 1B 
coll_usage <- table(smoldata$tech_field, smoldata$collateral)
prop_coll_usage <- prop.table(coll_usage,1)
prop_coll_usage
barplot(t(prop_coll_usage),
        beside= FALSE,
        legend.text= colnames(prop_coll_usage),
        args.legend= list(x = "right", title = "Collateral"),
        main= "Proportion of Collateral Usage by Tech Field",
        xlab= "Technology Field",
        ylab= "Proportion",
        las = 2,
        cex.names= 0.8)

smoldata$overfield <- fulldata$over_field

coll_usage_ov <- table(smoldata$overfield, smoldata$collateral)
prop_coll_usage_ov <- prop.table(coll_usage_ov,1)
prop_coll_usage_ov
barplot(t(prop_coll_usage_ov),
        beside= FALSE,
        legend.text= colnames(prop_coll_usage_ov),
        args.legend= list(x = "right", title = "Collateral"), 
        main= "Proportion of Collateral Usage by Tech Field",
        xlab= "Technology Field",
        ylab= "Proportion",
        las = 2,
        cex.names= 0.8)

smoldata$amount <- fulldata$amount

coll_amt <- smoldata %>% 
    filter(collateral == 1) %>%
    group_by(tech_field) %>%
    summarise(mean_amount = mean(amount))

summary(coll_amt)
coll_amt
barplot(t(coll_amt),
        beside= FALSE,
        legend.text= colnames(coll_amt),
        args.legend= list(x = "top", title = "amount by tech field"), 
        main= "amount by Tech Field",
        xlab= "Technology Field",
        ylab= "Proportion",
        las = 2,
        cex.names= 0.8)

# 1C D


parisfashionweek <- function(indis, samplesize = (nrow(fulldata)*0.8), cutoff_override = 0) { # because modeling
    trainingset <- sample(nrow(fulldata), samplesize)
    train <- fulldata[trainingset, ]
    test  <- fulldata[-trainingset, ]
    
    if (nrow(test) == 0) {
        test <- train
    }
    
    model_heart <- as.formula(paste("collateral ~", paste(indis, collapse = " + ")))
    
    model_train <- glm(model_heart, data = train, family = binomial)
    pred_test_prob <- predict(model_train, newdata = test, type = "response")
    
    roc_obj <- roc(test$collateral, pred_test_prob)
    plot(roc_obj, col = "blue", main = "ROC Curve", print.auc = TRUE) 
    coords <- coords(roc_obj, "best", ret = "threshold", best.method = "youden")
    cutoff <- as.numeric(coords)
    
    if (cutoff_override != 0) {
        cutoff = cutoff_override
    }
    
    pred_test_class <- ifelse(pred_test_prob > cutoff, 1, 0)
    val_error = mean(pred_test_class != test$collateral)
    
    conf_mat <- table(Data = test$collateral, Model = pred_test_class)
    TP <- conf_mat[2, 2]
    TN <- conf_mat[1, 1]
    FP <- conf_mat[1, 2]
    FN <- conf_mat[2, 1]
    
    accuracy <- ((TP + TN) / (TP + TN + FP + FN))
    recall <- (TP / (TP + FN))
    precision <- (TP / (TP + FP))
    f1_score <- (2 * (precision * recall) / (precision + recall))
    specificity <- (TN / (TN + FP))
    type1_error <- (FP / (FP + TN))
    type2_error <- (FN / (FN + TP))
    aic <- AIC(model_train)
    bic <- BIC(model_train)
    psr2 <- r2_tjur(model_train)
    anova <- summary(model_train)
    
    return(list(
        model = model_train,  
        coef = coef(model_train),
        cutoff = round(cutoff,4),
        conf_mat = round(conf_mat,4),
        val_error = round(val_error,4),
        accuracy = round(accuracy,4),
        recall = round(recall,4),
        precision = round(precision,4),
        f1_score = round(f1_score,4),
        specificity = round(specificity,4),
        type1_error = round(type1_error,4),
        type2_error = round(type2_error,4),
        aic = round(aic,4),
        bic = round(bic,4),
        psr2 = round(psr2,4),
        anova = anova
    ))
}

fivevarmodel <- c("tech_field", "family_size", "bwd_cits", "claims", "fwd_cits7")
parisfashionweek(fivevarmodel, nrow(fulldata))

# 1 E
parisfashionweek(fivevarmodel, cutoff_override = 0.06890729)

# 1F
loopanddesc <- function(model,n=5) {
    replicatedmodel <- replicate(n, parisfashionweek(model), simplify = FALSE)
    conf_mat <- lapply(replicatedmodel, `[[`, "conf_mat")
    models <- lapply(replicatedmodel, `[[`, "model")
    val_error <- sapply(replicatedmodel, `[[`, "val_error")
    accuracy<- sapply(replicatedmodel, `[[`, "accuracy")
    recall <- sapply(replicatedmodel, `[[`, "recall")
    precision<- sapply(replicatedmodel, `[[`, "precision")
    f1_score <- sapply(replicatedmodel, `[[`, "f1_score")
    specificity <- sapply(replicatedmodel, `[[`, "specificity") 
    type1_error <- sapply(replicatedmodel, `[[`, "type1_error")
    type2_error <- sapply(replicatedmodel, `[[`, "type2_error")
    aic <- sapply(replicatedmodel, `[[`, "aic")
    bic <- sapply(replicatedmodel, `[[`, "bic")
    psr2 <- sapply(replicatedmodel, `[[`, "psr2")
    coef_table <- sapply(models, coef) 
    coef_means <- rowMeans(coef_table)
    coef_sds   <- apply(coef_table, 1, sd)
    coef_ci_lower <- coef_means - 1.96 * coef_sds
    coef_ci_upper <- coef_means + 1.96 * coef_sds
    coefs_summary <- data.frame(
        Estimate = coef_means,
        SD = coef_sds,
        CI_Lower = coef_ci_lower,
        CI_Upper = coef_ci_upper
    )
    print(coefs_summary)
    print(glue('
    Validation Error: {mean(val_error)} +/- z * {sd(val_error)} -> 95%: {mean(val_error)-1.96*sd(val_error)} <-> {mean(val_error)+1.96*sd(val_error)}  
    Accuracy: {mean(accuracy)} +/- z * {sd(accuracy)} -> 95%: {mean(accuracy)-1.96*sd(accuracy)} <-> {mean(accuracy)+1.96*sd(accuracy)}  
    Recall: {mean(recall)} +/- z *  {sd(recall)} -> 95%: {mean(recall)-1.96*sd(recall)} <-> {mean(recall)+1.96*sd(recall)}  
    Precision: {mean(precision)} +/- z *  {sd(precision)} -> 95%: {mean(precision)-1.96*sd(precision)} <-> {mean(precision)+1.96*sd(precision)}  
    F1: {mean(f1_score)} +/- z *  {sd(f1_score)} -> 95%: {mean(f1_score)-1.96*sd(f1_score)} <-> {mean(f1_score)+1.96*sd(f1_score)}  
    Secificity: {mean(specificity)} +/- z *  {sd(specificity)} -> 95%: {mean(specificity)-1.96*sd(specificity)} <-> {mean(specificity)+1.96*sd(specificity)}  
    T1 Error: {mean(type1_error)} +/- z *  {sd(type1_error)} -> 95%: {mean(type1_error)-1.96*sd(type1_error)} <-> {mean(type1_error)+1.96*sd(type1_error)}  
    T2 Error: {mean(type2_error)} +/- z *  {sd(type2_error)} -> 95%: {mean(type2_error)-1.96*sd(type2_error)} <-> {mean(type2_error)+1.96*sd(type2_error)}  
    AIC: {mean(aic)} +/- z *  {sd(aic)} -> 95%: {mean(aic)-1.96*sd(aic)} <-> {mean(aic)+1.96*sd(aic)}  
    BIC: {mean(bic)} +/- z *  {sd(bic)} -> 95%: {mean(bic)-1.96*sd(bic)} <-> {mean(bic)+1.96*sd(bic)}  
    Pseudo R²: {mean(psr2)} +/- z *  {sd(psr2)} -> 95%: {mean(psr2)-1.96*sd(psr2)} <-> {mean(psr2)+1.96*sd(psr2)}  
          '))
}

loopanddesc(fivevarmodel)

# 1G

fourvarmodel <- c("tech_field", "family_size", "bwd_cits", "claims")
loopanddesc(fourvarmodel)

loocv_errors <- numeric(nrow(fulldata))

for(i in 1:nrow(fulldata)) {
    train_data <- fulldata[-i, ]
    test_data  <- fulldata[i, , drop = FALSE]
    
    model <- glm(collateral ~ tech_field + family_size + bwd_cits + claims,
                 data = train_data,
                 family = binomial)
    
    pred_prob <- predict(model, newdata = test_data, type = "response")
    pred_class <- ifelse(pred_prob > 0.06890729, 1, 0)
    
    loocv_errors[i] <- pred_class != test_data$collateral
}

mean(loocv_errors)

#Question 2:
allvarmodel <- c("tech_field","family_size","bwd_cits","claims","filing",
                 "many_field","patent_scope","grant_lag",
                 "npl_cits","claims_bwd", "fwd_cits5","fwd_cits7",
                 "breakthrough","generality",
                 "originality","radicalness", "renewal","quality_index_6", 
                 "loan_year","amount","over_field","npl_present",
                 "bwd2nplRatio", "latecits" )

#A) 

corrable <- sapply(fulldata,is.numeric)
corrmat <- cor(fulldata[,corrable])
corrmat[abs(corrmat) < 0.5] <- NA
corrplot(corrmat)
corrmat
to_remove <- c("fwd_cits5", "fwd_cits7",
               "loan_year", 
               "amount", 
               "loan_delay" 
) 
eyeballedmodel <- setdiff(allvarmodel, to_remove)

subset_sel<- step(glm(collateral ~ ., 
                      data = fulldata[, c("collateral", eyeballedmodel)], 
                      family = binomial), 
                  direction = "both", 
                  trace = TRUE)

model_performance(subset_sel)


eyeballeddata <- fulldata %>% select(all_of(eyeballedmodel))
X <- as.matrix(eyeballeddata)
y <- fulldata$collateral

cv_ridge <- cv.glmnet(
    x = X,
    y = y,
    family = "binomial",
    alpha = 0,  
    type.measure = "deviance",
    nfolds = 10
)
plot(cv_ridge)
ridge_fit <- glmnet(
    x = X, 
    y = y,
    family = "binomial",
    alpha = 0,
    lambda = cv_ridge$lambda.min
)
summary(ridge_fit)
ridge_fit
lasso_vali <- cv.glmnet(
    x = X, 
    y = y,
    family = "binomial",  
    alpha = 1, 
    type.measure = "deviance",  
    nfolds = 10  
)
plot(lasso_vali)
lasso_model <- glmnet(
    x = X, 
    y = y,
    family = "binomial",
    alpha = 1,
    lambda = lasso_vali$lambda.min
)
lasso_model
summary(lasso_model)

coef(ridge_fit)
coef(lasso_model)

# 2B
 
final_vars =  c("family_size","claims","filing",
            "patent_scope",
                "breakthrough","generality",
            "radicalness", "renewal","quality_index_6", 
                "latecits" )

loopanddesc(final_vars)
parisfashionweek(final_vars)

features <- fulldata %>% select(-collateral)
knn_trainingset <- sample(nrow(features), nrow(features)*0.8)
knn_train_features <- features[knn_trainingset, ] %>% as.matrix()
knn_train_labels <- fulldata$collateral[knn_trainingset]
knn_test_features <- features[-knn_trainingset, ] %>% as.matrix()
knn_test_labels <- fulldata$collateral[-knn_trainingset]

knn_predictions <- knn(
    train = knn_train_features,
    test = knn_test_features,
    cl = knn_train_labels,
    k = 3
)

conf_mat <- table(Predicted = knn_predictions, Actual = knn_test_labels)
accuracy <- sum(diag(conf_mat)) / sum(conf_mat)

#Question 3:

smallsample <- sample(nrow(fulldata), nrow(fulldata) * 0.1)
smalldata <- fulldata[smallsample, ]

#A) 

interactmodel <- c("claims_bwd", "bwd_cits", "claims")
loopanddesc(interactmodel)

#B)  

boot_se <- function(data, indices) {
    d <- data[indices, ]
    model <- glm(collateral ~ claims_bwd + bwd_cits + claims, 
                 data = d, family = binomial)
    return(coef(model)["claims_bwd"])
}

boot_results <- boot(
    data = smalldata, 
    statistic = boot_se, 
    R = 1000
)
boot_results

