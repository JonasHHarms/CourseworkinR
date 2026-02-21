set.seed(1337) 
library(boot)
library(DescTools)
library(dplyr)
library(corrplot)
library(stats)
library(glmnet)
library(class)
library(caret)
library(performance)
library(readxl)  
library(zoo)
library(glue)
library(mice)
library(pROC)
exel_path <- "~/Documents/Risk/THE2.xlsx" 
comp_data <- read_excel(exel_path, sheet = "THE2")
# preparing data

comp_data[duplicated(comp_data$firm_id),]
comp_data$default_flag <- as.factor(comp_data$default_flag)
comp_data$has_bank_covenants <- as.factor(ifelse(comp_data$has_bank_covenants == "Y", 1, 0))
comp_data$ceo_duality <- as.factor(ifelse(comp_data$ceo_duality == "Y", 1, 0))
comp_data$auditor_big4 <- as.factor(ifelse(comp_data$auditor_type == "big4", 1, 0))
comp_data$high_yield <-as.factor(ifelse(comp_data$rating_bucket == "high_yield", 1, 0))
comp_data$investment_grade <-as.factor(ifelse(comp_data$rating_bucket == "investment_grade", 1, 0))
comp_data$Asia <-as.factor(ifelse(comp_data$region == "Asia", 1, 0))
comp_data$EU_Core <-as.factor(ifelse(comp_data$region == "EU_core", 1, 0))
comp_data$EU_peripheral <-as.factor(ifelse(comp_data$region == "EU_periphery", 1, 0))
comp_data$US <-as.factor(ifelse(comp_data$region == "US", 1, 0))
comp_data$family_owned <-as.factor(ifelse(comp_data$ownership_type == "family_owned", 1, 0))
comp_data$private_eq_owned <-as.factor(ifelse(comp_data$ownership_type == "pe_owned", 1, 0))
comp_data$private <-as.factor(ifelse(comp_data$ownership_type == "private", 1, 0))
comp_data$industry_construction <-as.factor(ifelse(comp_data$industry == "construction", 1, 0))
comp_data$industry_energy <-as.factor(ifelse(comp_data$industry == "energy", 1, 0))
comp_data$industry_healthcare <-as.factor(ifelse(comp_data$industry == "healthcare", 1, 0))
comp_data$industry_manufacturing <-as.factor(ifelse(comp_data$industry == "manufacturing", 1, 0))
comp_data$industry_retail <-as.factor(ifelse(comp_data$industry == "retail", 1, 0))
comp_data$industry_tech <-as.factor(ifelse(comp_data$industry == "tech", 1, 0))
comp_data$industry_transport <-as.factor(ifelse(comp_data$industry == "transport", 1, 0))
comp_data$total_assets <- Winsorize(comp_data$total_assets,val=quantile(comp_data$total_assets,probs=c(0.01,0.99),na.rm = TRUE)) / 1000000
comp_data$total_debt <- Winsorize(comp_data$total_debt,val=quantile(comp_data$total_debt,probs=c(0.01,0.99),na.rm = TRUE)) / 1000000
comp_data$equity <- Winsorize(comp_data$equity,val=quantile(comp_data$equity,probs=c(0.01,0.99),na.rm = TRUE)) / 1000000
comp_data$sales <- Winsorize(comp_data$sales,val=quantile(comp_data$sales,probs=c(0.01,0.99),na.rm = TRUE)) / 1000000
comp_data$ebitda_margin <- Winsorize(comp_data$ebitda_margin,val=quantile(comp_data$ebitda_margin,probs=c(0.01,0.99),na.rm = TRUE))
comp_data$roa <- Winsorize(comp_data$roa,val=quantile(comp_data$roa,probs=c(0.01,0.99),na.rm = TRUE))
comp_data$leverage <- Winsorize(comp_data$leverage,val=quantile(comp_data$leverage,probs=c(0.01,0.99),na.rm = TRUE))
comp_data$liquidity_ratio <- Winsorize(comp_data$liquidity_ratio,val=quantile(comp_data$liquidity_ratio,probs=c(0.01,0.99),na.rm = TRUE))

predictors <- c( "roa", "liquidity_ratio", "firm_age_years")
intcov <- mice(comp_data[, c("interest_coverage", predictors)], method = "pmm", m = 5)
esgimp <- mice(comp_data[, c("esg_score", predictors)], method = "pmm", m = 5)
#comp_data$interest_coverage[is.na(comp_data$interest_coverage)] <- complete(intcov, 1)$interest_coverage 
#comp_data$esg_score[is.na(comp_data$esg_score)] <- complete(esgimp, 1)$esg_score 

na_interest_idx <- which(is.na(comp_data$interest_coverage))
na_esg_idx <- which(is.na(comp_data$esg_score))
comp_data$interest_coverage[na_interest_idx] <- complete(intcov, 1)$interest_coverage[na_interest_idx]
comp_data$esg_score[na_esg_idx] <- complete(esgimp, 1)$esg_score[na_esg_idx]

comp_data$interest_coverage <- Winsorize(comp_data$interest_coverage,val=quantile(comp_data$interest_coverage,probs=c(0.01,0.99),na.rm = TRUE))
comp_data$esg_score <- Winsorize(comp_data$esg_score,val=quantile(comp_data$esg_score,probs=c(0.01,0.99),na.rm = TRUE))
comp_data$firm_age_years <- Winsorize(comp_data$firm_age_years,val=quantile(comp_data$firm_age_years,probs=c(0.01,0.99),na.rm = TRUE))
comp_data$board_size <- Winsorize(comp_data$board_size,val=quantile(comp_data$board_size,probs=c(0.01,0.99),na.rm = TRUE))
comp_data$asset_turnover <- (comp_data$sales / comp_data$total_assets)
comp_data$ebitda <- (comp_data$ebitda_margin * comp_data$sales) / 1000000
summary(comp_data)

share_defaulted <- mean(comp_data$default_flag == 1)
defaults_per_industry <- table(comp_data$industry, comp_data$default_flag)
prop_defaults_per_ind <- prop.table(defaults_per_industry,1)
barplot(t(prop_defaults_per_ind),
        beside= FALSE,
        legend.text= colnames(prop_defaults_per_ind),
        args.legend= list(x = "bottom", title = "Defaulted"),
        main= "Proportion of Defaults by Industry",
        xlab= "Industry",
        ylab= "Proportion",
        las = 2,
        cex.names= 0.8)


default_model <- function(indis) { 
    trainingset <- createDataPartition(y=comp_data$default_flag, p=0.8, list= FALSE)
    #trainingset <- sample(nrow(comp_data), size=floor(nrow(comp_data)*0.8))
    train <- comp_data[trainingset, ]
    test  <- comp_data[-trainingset, ]
    
    if (nrow(test) == 0) {
        test <- train
    }

    model_heart <- as.formula(paste("default_flag ~", paste(indis, collapse = " + ")))
    model_train <- glm(model_heart, data = train, family = binomial)
    pred_test_prob <- predict(model_train, newdata = test, type = "response")
    
    roc_obj <- roc(test$default_flag, pred_test_prob)
    plot(roc_obj, col = "blue", main = "ROC Curve", print.auc = TRUE) 
    coords <- coords(roc_obj, "best", ret = "threshold", best.method = "youden")
    cutoff <- as.numeric(coords)
    pred_test_class <- ifelse(pred_test_prob > cutoff, 1, 0)
    
    val_error = mean(pred_test_class != test$default_flag)
    conf_mat <- table(Data = test$default_flag, Model = pred_test_class)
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
    tjurpsr2 <- r2_tjur(model_train)
    faddenpsr2 <- r2_mcfadden(model_train, verbose = FALSE)$R2
    anova <- summary(model_train)
    vif <- VIF(model_train)
    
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
        faddenpsr2 =round(faddenpsr2,4), 
        tjurpsr2 = round(tjurpsr2,4),
        anova = anova,
        vif = vif
    ))
}

loopanddesc <- function(model,n=5) {
    replicatedmodel <- replicate(n, default_model(model), simplify = FALSE)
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
    tjurpsr2 <- sapply(replicatedmodel, `[[`, "tjurpsr2")
    faddenpsr2 <- sapply(replicatedmodel, `[[`, "faddenpsr2")
    coef_table <- sapply(models, coef) 
    coef_means <- rowMeans(coef_table)
    coef_sds   <- apply(coef_table, 1, sd)
    coef_ci_lower <- coef_means - 1.96 * coef_sds
    coef_ci_upper <- coef_means + 1.96 * coef_sds
    coefs_summary <- data.frame(
        Estimate = round(coef_means,4),
        SD = round(coef_sds,4),
        CI_Lower = round(coef_ci_lower,4),
        CI_Upper = round(coef_ci_upper,4)
    )
    print(coefs_summary)
    print(glue('
    Validation Error&   {round(mean(val_error),4)}   & {round(sd(val_error),4)}   &{round(mean(val_error)-1.96*sd(val_error),4)}     & {round(mean(val_error)+1.96*sd(val_error),4)}  
    Accuracy&           {round(mean(accuracy),4)}    & {round(sd(accuracy),4)}    &{round(mean(accuracy)-1.96*sd(accuracy),4)}       & {round(mean(accuracy)+1.96*sd(accuracy),4)}  
    Recall&             {round(mean(recall),4)}      & {round(sd(recall),4)}      &{round(mean(recall)-1.96*sd(recall),4)}           & {round(mean(recall)+1.96*sd(recall),4)}  
    Precision&          {round(mean(precision),4)}   & {round(sd(precision),4)}   &{round(mean(precision)-1.96*sd(precision),4)}     & {round(mean(precision)+1.96*sd(precision),4)} 
    F1&                 {round(mean(f1_score),4)}    & {round(sd(f1_score),4)}    &{round(mean(f1_score)-1.96*sd(f1_score),4)}       & {round(mean(f1_score)+1.96*sd(f1_score),4)}  
    Secificity&         {round(mean(specificity),4)} & {round(sd(specificity),4)} &{round(mean(specificity)-1.96*sd(specificity),4)} & {round(mean(specificity)+1.96*sd(specificity),4)}  
    T1 Error&           {round(mean(type1_error),4)} & {round(sd(type1_error),4)} &{round(mean(type1_error)-1.96*sd(type1_error),4)} & {round(mean(type1_error)+1.96*sd(type1_error),4)}  
    T2 Error&           {round(mean(type2_error),4)} & {round(sd(type2_error),4)} &{round(mean(type2_error)-1.96*sd(type2_error),4)} & {round(mean(type2_error)+1.96*sd(type2_error),4)}  
    AIC&                {round(mean(aic),4)}         & {round(sd(aic),4)}         &{round(mean(aic)-1.96*sd(aic),4)}                 & {round(mean(aic)+1.96*sd(aic),4)}  
    BIC&                {round(mean(bic),4)}         & {round(sd(bic),4)}         &{round(mean(bic)-1.96*sd(bic),4)}                 & {round(mean(bic)+1.96*sd(bic),4)}  
    Tjurs Pseudo R²&    {round(mean(tjurpsr2),4)}    & {round(sd(tjurpsr2),4)}    &{round(mean(tjurpsr2)-1.96*sd(tjurpsr2),4)}       & {round(mean(tjurpsr2)+1.96*sd(tjurpsr2),4)}  
    McFadden Pseudo R²& {round(mean(faddenpsr2),4)}  & {round(sd(faddenpsr2),4)}  &{round(mean(faddenpsr2)-1.96*sd(faddenpsr2),4)}   & {round(mean(faddenpsr2)+1.96*sd(faddenpsr2),4)}
          '))
}

allvars <- c("total_assets",
                "total_debt", "equity",
                  "sales", 
                  "ebitda_margin",
                  "roa",
                  "leverage",
                  "liquidity_ratio",
                  "interest_coverage",
                  "firm_age_years",
                  "industry_construction",
                  "industry_energy",
                  "industry_healthcare",
                  "industry_manufacturing",
                  "industry_retail",
                  "industry_tech",
                  "industry_transport",
                  "has_bank_covenants",
             "board_size",
            "esg_score",
            "auditor_big4",
            "high_yield",
            "investment_grade", 
            "Asia",
            "EU_Core",
            "EU_peripheral", 
            "US",
            "family_owned",
            "private_eq_owned", 
            "private", 
            "asset_turnover",
            "ebitda"
             )

loopanddesc(allvars)


corrable <- sapply(comp_data,is.numeric)
corrmat <- cor(comp_data[,corrable])
corrplot(corrmat, method= "shade", diag = 1, tl.col = "black")


stepwise_selection <- step(glm(default_flag ~ ., 
                      data = comp_data[, c("default_flag", allvars)], 
                      family = binomial), 
                  direction = "both", 
                  trace = TRUE)

to_remove <- c("total_debt", #bc correlation w debt
               "equity", #bc correlation w debt
               "asset_turnover",
               "EU_Core", # stepwise selection 
               "Asia", # stepwise selection 
               "US", # stepwise selection 
               "investment_grade", # stepwise selection 
               "industry_tech", # stepwise selection 
               "industry_transport", # stepwise selection 
               "roa",
               "EU_peripheral", # stepwise selection 
               "board_size", # stepwise selection 
               "ebitda", # stepwise selection 
               "esg_score", # stepwise selection 
               "has_bank_covenants", # stepwise selection 
               "family_owned", # stepwise selection 
               "firm_age_years", # stepwise selection 
               "industry_healthcare" # stepwise selection 
               ) 
final_vars  <- setdiff(allvars, to_remove)

X <- as.matrix(comp_data[, final_vars])

cv_ridge <- cv.glmnet(
    x = X,
    y = comp_data$default_flag,
    family = "binomial",
    alpha = 0,  
    type.measure = "deviance",
    nfolds = 10
)
ridge_fit <- glmnet(
    x = X, 
    y = comp_data$default_flag,
    family = "binomial",
    alpha = 0,
    lambda = cv_ridge$lambda.min
)

lasso_vali <- cv.glmnet(
    x = X, 
    y = comp_data$default_flag,
    family = "binomial",  
    alpha = 1, 
    type.measure = "deviance",  
    nfolds = 10  
)
lasso_model <- glmnet(
    x = X, 
    y = comp_data$default_flag,
    family = "binomial",
    alpha = 1,
    lambda = lasso_vali$lambda.min
)

plot(cv_ridge)
plot(lasso_vali)
coef(ridge_fit)
coef(lasso_model)


print("final Model")
default_model(final_vars)
loopanddesc(final_vars)

boot_se <- function(data, indices) {
    d <- data[indices, ]
    model <- glm(default_flag ~ ., 
                      data = d[, c("default_flag", final_vars)], 
                      family = binomial)
    return(coef(model))
}

boot_results <- boot(
    data = comp_data, # Takes forever
    statistic = boot_se, 
    R = 1000, parallel = "multicore"
)
print("Bootstrap")
print(boot_results)
