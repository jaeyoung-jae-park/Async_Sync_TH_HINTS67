### variable selection ###
# requirement: public2 and hints72
# public2 from DataCleaning_Cycle6.R
# hints72 from DataCleaning_Cycle7.R

library(mice); library(doParallel)

hints67 <- rbind(public2, hints72)
hints67_phone_video <- hints67$ReceiveTelehealthCare
hints67$ReceiveTelehealthCare <- NULL

data.frame(missing.rate = apply(hints67, 2, function(x) mean(is.na(x))*100))

library(mice)
mice_hints67 <- mice(hints67, m = 5,   seed = 22112)
hints67_missing_handled <- complete(mice_hints67)
apply(hints67_missing_handled, 2, function(x) sum(is.na(x)))


hints67_missing_handled$AccessOnlineRecord4 <- as.integer(hints67_missing_handled$AccessOnlineRecord4) -1
hints67_missing_handled$OwnAbilityTakeCareHealth2 <- as.integer(hints67_missing_handled$OwnAbilityTakeCareHealth2)
hints67_missing_handled$FreqGoProvider2 <- as.integer(hints67_missing_handled$FreqGoProvider2)
hints67_missing_handled$SocMed_Interacted2 <- as.integer(hints67_missing_handled$SocMed_Interacted2)


### Regression model - AsynTH ####
# using categorical
hints67_asynTH <- hints67_missing_handled


summary(lm(AccessOnlineRecord4 ~ . , hints67_asynTH))

hints67_asynTH_mat <- model.matrix( ~ . + AgeGrpB2:ReceiveTelehealthCare2 + AgeGrpB2:TotalHousehold2 + AgeGrpB2:EducA+ AgeGrpB2:RaceEthn6 + AgeGrpB2:BirthGender2  + 
                                      AgeGrpB2:SocMed_Interacted2 + AgeGrpB2:UseInternet2 + AgeGrpB2:FORMTYPE2 + AgeGrpB2:OwnAbilityTakeCareHealth2 + 
                                      AgeGrpB2:FreqGoProvider2 + AgeGrpB2:MedConditions_Depression + AgeGrpB2:MedConditions_Diabetes + AgeGrpB2:MedConditions_HighBP +
                                      AgeGrpB2:MedConditions_HeartCondition + AgeGrpB2:MedConditions_LungDisease + AgeGrpB2:Neighborhood, hints67_asynTH)[,-1]
set.seed(1983)
glmnet_asynTH <- cv.glmnet(y = hints67_asynTH_mat[,c("AccessOnlineRecord4")], x = hints67_asynTH_mat[,-which(colnames(hints67_asynTH_mat) =="AccessOnlineRecord4" )])
coef(glmnet_asynTH, s = 'lambda.min')
deviance(glmnet_asynTH, s = 'lambda.min')


# bootstrap

library(doParallel)
n_cores <- detectCores(all.tests = FALSE, logical = TRUE)
cl <- makeCluster(n_cores)
registerDoParallel(cl)
glmnet_boot_asynTH <- foreach(i = 1:500, .packages = c("glmnet"),.combine=cbind, .errorhandling = "remove") %dopar%{
  
  set.seed(i)
  idx <- sample.int(nrow(hints67_asynTH_mat), nrow(hints67_asynTH_mat), replace = TRUE)
  sampled <- hints67_asynTH_mat[idx, ]
  
  glmnet_sampled <- cv.glmnet(y = sampled[,c("AccessOnlineRecord4")], x = sampled[,-which(colnames(sampled) =="AccessOnlineRecord4" )])
  coef(glmnet_sampled, s = 'lambda.min')
}
stopCluster(cl)
apply(glmnet_boot_asynTH, 1, sd)
apply(glmnet_boot_asynTH, 1, function(x) sum(x!=0))


glmnet_boot_asynTH_mean <- apply(glmnet_boot_asynTH, 1, mean)
glmnet_boot_asynTH_sd <- apply(glmnet_boot_asynTH, 1, sd)
glmnet_boot_asynTH_upper <- apply(glmnet_boot_asynTH, 1, function(x) mean(x) + qt(0.975, 499)*sd(x))
glmnet_boot_asynTH_lower <- apply(glmnet_boot_asynTH, 1, function(x) mean(x) + qt(0.025, 499)*sd(x))

glmnet_boot_asynTH_p <- (1-pt(abs((glmnet_boot_asynTH_mean/glmnet_boot_asynTH_sd)), df = 499))*2.
glmnet_asynTH_res <-cbind(glmnet_boot_asynTH_mean, glmnet_boot_asynTH_lower, glmnet_boot_asynTH_upper, glmnet_boot_asynTH_p, glmnet_boot_asynTH_p < .05, no_selected = apply(glmnet_boot_asynTH, 1, function(x) sum(x!=0)))
glmnet_asynTH_res <- glmnet_asynTH_res[glmnet_asynTH_res[,"glmnet_boot_asynTH_p"] < 0.05, ]





### Regression model - SynTH #### 
hints67_synTH <- hints67_missing_handled


hints67_synTH_mat <- model.matrix( ~ . + AgeGrpB2:AccessOnlineRecord4 + AgeGrpB2:TotalHousehold2 + AgeGrpB2:EducA+ AgeGrpB2:RaceEthn6 + AgeGrpB2:BirthGender2  + 
                                     AgeGrpB2:SocMed_Interacted2 + AgeGrpB2:UseInternet2 + AgeGrpB2:FORMTYPE2 + AgeGrpB2:OwnAbilityTakeCareHealth2 + 
                                     AgeGrpB2:FreqGoProvider2 + AgeGrpB2:MedConditions_Depression + AgeGrpB2:MedConditions_Diabetes + AgeGrpB2:MedConditions_HighBP +
                                     AgeGrpB2:MedConditions_HeartCondition + AgeGrpB2:MedConditions_LungDisease + AgeGrpB2:Neighborhood, hints67_synTH)[,-1]
set.seed(1983)
glmnet3_synTH <- cv.glmnet(y = hints67_synTH_mat[,c("ReceiveTelehealthCare21")], x = hints67_synTH_mat[,-which(colnames(hints67_synTH_mat) =="ReceiveTelehealthCare21" )], family = "binomial")
coef(glmnet3_synTH, s = 'lambda.min')

# bootstrap
library(doParallel)
n_cores <- detectCores(all.tests = FALSE, logical = TRUE)
cl <- makeCluster(n_cores)
registerDoParallel(cl)
glmnet_boot_synTH <- foreach(i = 1:500, .packages = c("glmnet"),.combine=cbind, .errorhandling = "remove") %dopar%{
  
  set.seed(i)
  idx <- sample.int(nrow(hints67_synTH_mat), nrow(hints67_synTH_mat), replace = TRUE)
  sampled <- hints67_synTH_mat[idx, ]
  
  glmnet_sampled <- cv.glmnet(y = sampled[,c("ReceiveTelehealthCare21")], x = sampled[,-which(colnames(sampled) =="ReceiveTelehealthCare21" )], family = "binomial")
  coef(glmnet_sampled, s = 'lambda.min')
}
stopCluster(cl)
apply(glmnet_boot_synTH, 1, sd)
apply(glmnet_boot_synTH, 1, function(x) sum(x!=0))

glmnet_boot_synTH_mean <- apply(glmnet_boot_synTH, 1, mean)
glmnet_boot_synTH_sd <- apply(glmnet_boot_synTH, 1, sd)
glmnet_boot_synTH_upper <- apply(glmnet_boot_synTH, 1, function(x) mean(x) + qt(0.975, 499)*sd(x))
glmnet_boot_synTH_lower <- apply(glmnet_boot_synTH, 1, function(x) mean(x) + qt(0.025, 499)*sd(x))

glmnet_boot_synTH_p <- (1-pt(abs((glmnet_boot_synTH_mean/glmnet_boot_synTH_sd)), df = 499))*2
p.adjust(glmnet_boot_synTH_p, n = length(glmnet_boot_synTH_p))

glmnet_synTH_res <- cbind(glmnet_boot_synTH_mean, glmnet_boot_synTH_lower, glmnet_boot_synTH_upper, glmnet_boot_synTH_p, glmnet_boot_synTH_p < .05, no_selected = apply(glmnet_boot_synTH, 1, function(x) sum(x!=0)))
glmnet_synTH_res <- glmnet_synTH_res[glmnet_synTH_res[,"glmnet_boot_synTH_p"] < 0.05, ]




#### No use #######

# creating the outcome
hints67_no_use <- hints67_missing_handled # [, -which(colnames(hints72_missing_handled) %in% c("WearableDevTrackHealth2","FreqWearDevTrackHealth2","UsedHealthWellnessApps3"))]
hints67_no_use$no_use <- 0
hints67_no_use$no_use <- ((hints67_no_use$AccessOnlineRecord4 == 0) & (hints67_no_use$ReceiveTelehealthCare2 == 0)) *1
hints67_no_use$AccessOnlineRecord4 <- NULL; hints67_no_use$ReceiveTelehealthCare2 <- NULL; 


hints67_no_use_mat <- model.matrix( ~ . + AgeGrpB2:TotalHousehold2 + AgeGrpB2:EducA+ AgeGrpB2:RaceEthn6 + AgeGrpB2:BirthGender2  + 
                                      AgeGrpB2:SocMed_Interacted2 + AgeGrpB2:UseInternet2 + AgeGrpB2:FORMTYPE2 + AgeGrpB2:OwnAbilityTakeCareHealth2 + 
                                      AgeGrpB2:FreqGoProvider2 + AgeGrpB2:MedConditions_Depression + AgeGrpB2:MedConditions_Diabetes + AgeGrpB2:MedConditions_HighBP +
                                      AgeGrpB2:MedConditions_HeartCondition + AgeGrpB2:MedConditions_LungDisease + AgeGrpB2:Neighborhood, hints67_no_use)[,-1]
set.seed(1983)
glmnet3_no_use <- cv.glmnet(y = hints67_no_use_mat[,c("no_use")], x = hints67_no_use_mat[,-which(colnames(hints67_no_use_mat) =="no_use" )], family = "binomial")
coef(glmnet3_no_use, s = 'lambda.min')


# bootstrap
library(doParallel)
n_cores <- detectCores(all.tests = FALSE, logical = TRUE)
cl <- makeCluster(n_cores)
registerDoParallel(cl)
glmnet_boot_no_use <- foreach(i = 1:500, .packages = c("glmnet"),.combine=cbind, .errorhandling = "remove") %dopar%{
  
  set.seed(i)
  idx <- sample.int(nrow(hints67_no_use_mat), nrow(hints67_no_use_mat), replace = TRUE)
  sampled <- hints67_no_use_mat[idx, ]
  
  glmnet_sampled <- cv.glmnet(y = sampled[,c("no_use")], x = sampled[,-which(colnames(sampled) =="no_use" )], family = "binomial")
  coef(glmnet_sampled, s = 'lambda.min')
}
stopCluster(cl)
apply(glmnet_boot_no_use, 1, sd)
apply(glmnet_boot_no_use, 1,function(x) sum(x!=0))

glmnet_boot_no_use_mean <- apply(glmnet_boot_no_use, 1, mean)
glmnet_boot_no_use_sd <- apply(glmnet_boot_no_use, 1, sd)
glmnet_boot_no_use_upper <- apply(glmnet_boot_no_use, 1, function(x) mean(x) + qt(0.975, 499)*sd(x))
glmnet_boot_no_use_lower <- apply(glmnet_boot_no_use, 1, function(x) mean(x) + qt(0.025, 499)*sd(x))

glmnet_boot_no_use_p <- (1-pt(abs((glmnet_boot_no_use_mean/glmnet_boot_no_use_sd)), df = 499))*2.

glmnet_both_res <- cbind(glmnet_boot_no_use_mean, glmnet_boot_no_use_lower, glmnet_boot_no_use_upper, glmnet_boot_no_use_p, glmnet_boot_no_use_p < .05, no_selected = apply(glmnet_boot_no_use, 1,function(x) sum(x!=0)))
glmnet_both_res <- glmnet_both_res[glmnet_both_res[,"glmnet_boot_no_use_p"] < 0.05, ]
