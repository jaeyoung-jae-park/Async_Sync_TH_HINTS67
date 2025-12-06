## modeling building ####
# requirements: glmnet_asynTH_res, glmnet_synTH_res, glmnet_both_res, hints67_wt
# glmnet_asynTH_res, glmnet_synTH_res, glmnet_both_res from VariableSelection.R
# hints67_wt from DataCleaning_Combine67.R

library(survey)

### Regression model - Asynchronous TH ####

hints67_wt_mat <- model.matrix(~.+ AgeGrpB2:ReceiveTelehealthCare2 + AgeGrpB2:TotalHousehold2 + AgeGrpB2:EducA+ AgeGrpB2:RaceEthn6 + AgeGrpB2:BirthGender2  +
                                 AgeGrpB2:SocMed_Interacted2 + AgeGrpB2:UseInternet2 + AgeGrpB2:FORMTYPE2 + AgeGrpB2:OwnAbilityTakeCareHealth2 +
                                 AgeGrpB2:FreqGoProvider2 + AgeGrpB2:MedConditions_Depression + AgeGrpB2:MedConditions_Diabetes + AgeGrpB2:MedConditions_HighBP +
                                 AgeGrpB2:MedConditions_HeartCondition + AgeGrpB2:MedConditions_LungDisease + AgeGrpB2:Neighborhood, hints67_wt)[,-1]

selected_asynTH <- colnames(hints67_wt_mat[,colnames(hints67_wt_mat) %in% rownames(glmnet_asynTH_res)])
selected_asynTH <- c("AccessOnlineRecord4", selected_asynTH, "FINWT", paste0("PERSON_FINWT", 1:100))

hints67_wt_mat <- data.frame(hints67_wt_mat[,selected_asynTH])

hints_combined_design1 <- svrepdesign(
  weights = ~FINWT,
  repweights = "PERSON_FINWT[0-9]+",,
  type = "JK1",
  rscales = rep(1, 100),
  mse = TRUE,
  data = hints67_wt_mat
)

svyglm_formula <- as.formula(paste("AccessOnlineRecord4 ~", paste(colnames(hints_combined_design1)[2:22], collapse = "+")))

res_asyTH_wt <- svyglm(svyglm_formula, 
                       design = hints_combined_design1,
                       family = 'gaussian')
summary(res_asyTH_wt)





### Logistic regression model - SynTH #### 

hints67_wt_synTH_mat <- model.matrix(~.+ AgeGrpB2:AccessOnlineRecord4 + AgeGrpB2:TotalHousehold2 + AgeGrpB2:EducA+ AgeGrpB2:RaceEthn6 + AgeGrpB2:BirthGender2  +
                                       AgeGrpB2:SocMed_Interacted2 + AgeGrpB2:UseInternet2 + AgeGrpB2:FORMTYPE2 + AgeGrpB2:OwnAbilityTakeCareHealth2 +
                                       AgeGrpB2:FreqGoProvider2 + AgeGrpB2:MedConditions_Depression + AgeGrpB2:MedConditions_Diabetes + AgeGrpB2:MedConditions_HighBP +
                                       AgeGrpB2:MedConditions_HeartCondition + AgeGrpB2:MedConditions_LungDisease + AgeGrpB2:Neighborhood, hints67_wt)[,-1]
rownames(glmnet_asynTH_res)
selected_synTH <- colnames(hints67_wt_synTH_mat[,colnames(hints67_wt_synTH_mat) %in% rownames(glmnet_synTH_res)])
selected_synTH <- c("ReceiveTelehealthCare21", selected_synTH, "FINWT", paste0("PERSON_FINWT", 1:100))
length(selected_synTH)
dim(hints67_wt_synTH_mat[,selected_synTH])
hints67_wt_synTH_mat <- data.frame(hints67_wt_synTH_mat[,selected_synTH])
library(survey)

hints_combined_design_synTH <- svrepdesign(
  weights = ~FINWT,
  repweights = "PERSON_FINWT[0-9]+",, # This is the list of 100 columns
  type = "JK1",
  rscales = rep(1, 100),
  mse = TRUE,
  data = hints67_wt_synTH_mat
)

svyglm_formula <- as.formula(paste("ReceiveTelehealthCare21 ~", paste(colnames(hints_combined_design_synTH)[2:14], collapse = "+")))

res_synTH_wt <- svyglm(svyglm_formula, 
                       design = hints_combined_design_synTH,
                       family = quasibinomial())
summary(res_synTH_wt)

plot(res_synTH_wt)


#### No use #######

hints67_wt_nouse <- hints67_wt
hints67_wt_nouse$no_use_both <- ((hints67_wt_nouse$AccessOnlineRecord4 == 0) & (hints67_wt_nouse$ReceiveTelehealthCare2 == 0)) *1
hints67_wt_nouse <- hints67_wt_nouse %>% select(-c(AccessOnlineRecord4,ReceiveTelehealthCare2) )

hints67_wt_nouse_mat <- model.matrix(~.+ AgeGrpB2:TotalHousehold2 + AgeGrpB2:EducA+ AgeGrpB2:RaceEthn6 + AgeGrpB2:BirthGender2  +
                                       AgeGrpB2:SocMed_Interacted2 + AgeGrpB2:UseInternet2 + AgeGrpB2:FORMTYPE2 + AgeGrpB2:OwnAbilityTakeCareHealth2 +
                                       AgeGrpB2:FreqGoProvider2 + AgeGrpB2:MedConditions_Depression + AgeGrpB2:MedConditions_Diabetes + AgeGrpB2:MedConditions_HighBP +
                                       AgeGrpB2:MedConditions_HeartCondition + AgeGrpB2:MedConditions_LungDisease + AgeGrpB2:Neighborhood, hints67_wt_nouse)[,-1]


selected_nouse <- colnames(hints67_wt_nouse_mat[,colnames(hints67_wt_nouse_mat) %in% rownames(glmnet_both_res)])
selected_nouse <- c("no_use_both", selected_nouse, "FINWT", paste0("PERSON_FINWT", 1:100))
length(selected_nouse)
dim(hints67_wt_nouse_mat[,selected_nouse])

hints67_wt_nouse_mat <- data.frame(hints67_wt_nouse_mat[,selected_nouse])
library(survey)

hints_combined_design_nouse <- svrepdesign(
  weights = ~FINWT,
  repweights = "PERSON_FINWT[0-9]+",, # This is the list of 100 columns
  type = "JK1",
  rscales = rep(1, 100),
  mse = TRUE,
  data = hints67_wt_nouse_mat
)

svyglm_formula <- as.formula(paste("no_use_both ~", paste(colnames(hints_combined_design_nouse)[2:21], collapse = "+")))

# summary(hints_combined_design_nouse$variables)

res_nouse_wt <- svyglm(svyglm_formula, 
                       design = hints_combined_design_nouse,
                       family = quasibinomial())
summary(res_nouse_wt)
summary(res_asyTH_wt)
summary(res_synTH_wt)

cbind(coef(res_asyTH_wt), confint(res_asyTH_wt))
cbind(exp(coef(res_synTH_wt)), exp(confint(res_synTH_wt)))
cbind(exp(coef(res_nouse_wt)), exp(confint(res_nouse_wt)))

