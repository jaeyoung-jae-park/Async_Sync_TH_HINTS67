#### HINTS cycle 6 cleaning  ####

# load package
library(tidyverse)
library(mice)
library(doParallel)

load("/Users/ja355318/Library/CloudStorage/OneDrive-UniversityofCentralFlorida/Hint/Data/HINTS6_R_20240524_su-i/hints6_public.rda")

# Telehealth use

# Asynchronous
public$AccessOnlineRecord3 <- (public$AccessOnlineRecord2 %in% c("1 to 2 times", "3 to 5 times", "6 to 9 times", "10 or more times"))*1 +
  (public$AccessOnlineRecord2 %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)"))*(-1)
public$AccessOnlineRecord4 <- public$AccessOnlineRecord2
public$AccessOnlineRecord4[public$AccessOnlineRecord4 %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA
public$AccessOnlineRecord4[public$AccessOnlineRecord4 == "I do not have an online medical record or patient portal tha"] <- "0"
public$AccessOnlineRecord4 <- factor(as.character(public$AccessOnlineRecord4), levels = c("0", "1 to 2 times", "3 to 5 times", "6 to 9 times", "10 or more times"))

# Synchronous
public$ReceiveTelehealthCare2 <- (public$ReceiveTelehealthCare %in% c("Missing data (Not Ascertained)","Missing data (Web partial - Question Never Seen)"))*(-1) + 
  (public$ReceiveTelehealthCare %in% c("Yes, by video", "Yes, by phone call (voice only with no video)", "Yes, some by video and some by phone call")) * 1
public$ReceiveTelehealthCare2[public$ReceiveTelehealthCare2 == -1] <- NA

# patients with family
public$TotalHousehold2 <- as.character(public$TotalHousehold)
# age
public$AgeGrpB2 <- as.character(public$AgeGrpB)
# Education
public$EducA <- as.character(public$EducA)


### NEW DATA ####
public2_wt <- public[,c("AccessOnlineRecord4", "ReceiveTelehealthCare2", "ReceiveTelehealthCare",
                        "AgeGrpB2", "RaceEthn5","BirthGender","TotalHousehold2", "EducA",
                        "SocMed_Interacted", "UseInternet", "FORMTYPE",  # internet familarity
                        "OwnAbilityTakeCareHealth", 
                        "FreqGoProvider", "NCHSURCODE2013",
                        "MedConditions_Depression","MedConditions_Diabetes",
                        "MedConditions_HighBP", "MedConditions_HeartCondition", "MedConditions_LungDisease",
                        paste0("PERSON_FINWT", 0:50))]

public2_wt <- public2_wt[!is.na(public2_wt$AccessOnlineRecord4) & !is.na(public2_wt$ReceiveTelehealthCare2), ]
public2 <- public2_wt %>% select(-paste0("PERSON_FINWT",0:50))

# household
public2$TotalHousehold2[public2$TotalHousehold2 %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)") ] <- NA
public2$TotalHousehold2[public2$TotalHousehold2 %in% c("10", "2", "3", "4", "5", "6", "7", "8", "9") ] <- "2+"

# education
public$EducA[public$EducA %in% c("Missing Data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA

# race and ethnicity
public2$RaceEthn6 <- as.character(public2$RaceEthn5)
public2$RaceEthn6[public2$RaceEthn6 %in% c("Missing Data--Not Ascertained","Missing data (Web partial - Question Never Seen)")] <- NA
table(public2$RaceEthn6)
public2$RaceEthn5 <- NULL

# gender
public2$BirthGender2 <- as.character(public2$BirthGender)
public2$BirthGender2[public2$BirthGender2 %in% c("Missing data (Not Ascertained)","Missing data (Web partial - Question Never Seen)", "Multiple responses selected in error")] <- NA
public2$BirthGender <- NULL

# social media
public2$SocMed_Interacted2 <- as.character(public2$SocMed_Interacted)
public2$SocMed_Interacted2[public2$SocMed_Interacted2 %in% c("Missing data (Not Ascertained)","Missing data (Web partial - Question Never Seen)")] <- NA
public2$SocMed_Interacted2[public2$SocMed_Interacted2 == "Never"] <- 0
public2$SocMed_Interacted2[public2$SocMed_Interacted2 == "Less than once a month"] <- 1
public2$SocMed_Interacted2[public2$SocMed_Interacted2 == "A few times a month"] <- 2
public2$SocMed_Interacted2[public2$SocMed_Interacted2 %in% c("At least once a week", "Almost every day")] <- 3
public2$SocMed_Interacted <- NULL

# internet use
public2$UseInternet2 <- as.character(public2$UseInternet)
public2$UseInternet2[public2$UseInternet2 == "Missing data (Not Ascertained)"] <- NA
public2$UseInternet <- NULL

# form type
public2$FORMTYPE2 <-as.character(public2$FORMTYPE)
public2$FORMTYPE2[public2$FORMTYPE2 == "HINTS6, standard version - paper"] <- "paper"
public2$FORMTYPE2[public2$FORMTYPE2 == "HINTS6, standard version - web"] <- "web"
public2$FORMTYPE <- NULL

# Own ability to take care of health
public2$OwnAbilityTakeCareHealth2 <- as.character(public2$OwnAbilityTakeCareHealth)
public2$OwnAbilityTakeCareHealth2[public2$OwnAbilityTakeCareHealth2 %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)", "Multiple responses selected in error")] <- NA
public2$OwnAbilityTakeCareHealth2[public2$OwnAbilityTakeCareHealth2 %in% c("Not confident at all", "A little confident") ] <- 0
public2$OwnAbilityTakeCareHealth2[public2$OwnAbilityTakeCareHealth2 == "Somewhat confident" ] <- 1
public2$OwnAbilityTakeCareHealth2[public2$OwnAbilityTakeCareHealth2 == "Completely confident" ] <- 2
public2$OwnAbilityTakeCareHealth2[public2$OwnAbilityTakeCareHealth2 == "Very confident" ] <- 3
public2$OwnAbilityTakeCareHealth <- NULL

# frequency of care
public2$FreqGoProvider2 <- as.character(public2$FreqGoProvider)
public2$FreqGoProvider2[public2$FreqGoProvider2%in% c("Missing data (Not Ascertained)","Missing data (Web partial - Question Never Seen)", "Multiple responses selected in error")] <- NA
public2$FreqGoProvider <- NULL

# age
public2$AgeGrpB2[public2$AgeGrpB2%in%c("Missing Data (Not Ascertained)","Unreadable or Nonconforming Numeric Response")] <- NA
public2$AgeGrpB2[public2$AgeGrpB2 %in% c("65-74", "75+")] <- "65+"
public2$AgeGrpB2 <- as.character(public2$AgeGrpB2)
public2$AgeGrpB2[public2$AgeGrpB2 %in% c("18-34", "35-49")] <- "18-49"
public2$AgeGrpB2 <- as.factor(public2$AgeGrpB2)
table(public2$AgeGrpB2)

# medical conditions
public2$MedConditions_Depression <- as.character(public2$MedConditions_Depression)
public2$MedConditions_Depression[public2$MedConditions_Depression %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA

public2$MedConditions_Diabetes <- as.character(public2$MedConditions_Diabetes)
public2$MedConditions_Diabetes[public2$MedConditions_Diabetes %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA

public2$MedConditions_HighBP <- as.character(public2$MedConditions_HighBP)
public2$MedConditions_HighBP[public2$MedConditions_HighBP %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA

public2$MedConditions_HeartCondition <- as.character(public2$MedConditions_HeartCondition)
public2$MedConditions_HeartCondition[public2$MedConditions_HeartCondition %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA

public2$MedConditions_LungDisease <- as.character(public2$MedConditions_LungDisease)
public2$MedConditions_LungDisease[public2$MedConditions_LungDisease %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA


# make variables factor
for(i in colnames(public2)){
  public2[,i] <- as.factor(public2[,i])
}

public2$RaceEthn6 <- factor(public2$RaceEthn6, levels = c("Non-Hispanic White", "Non-Hispanic Black or African American", "Hispanic", "Non-Hispanic Asian", "Non-Hispanic Other"))
public2$FreqGoProvider2 <- factor(public2$FreqGoProvider2, levels = c("None", "1 time", "2 times", "3 times", "4 times", "5-9 times", "10 or more times"))

# neighborhood 
public2$Neighborhood <- as.character(public2$NCHSURCODE2013)
public2$Neighborhood[public2$Neighborhood %in% c("Metropolitan: large metro")] <- "LargeMetro"
public2$Neighborhood[public2$Neighborhood %in% c("Metropolitan: large fringe metro")] <- "LargeFringeMetro"
public2$Neighborhood[public2$Neighborhood %in% c("Metropolitan: medium metro","Metropolitan: small metro")] <- "MediumSmallMetro"
public2$Neighborhood[public2$Neighborhood %in% c("Non-metropolitan: micropolitan","Non-metropolitan: noncore")] <- "NonMetro"
public2$Neighborhood <- factor(public2$Neighborhood, levels = c("LargeMetro", "LargeFringeMetro", "MediumSmallMetro", "NonMetro") )
public2$NCHSURCODE2013 <- NULL


## missing imuptation ####
colnames(public2); nrow(public2)
apply(public2, 2, function(x) sum(is.na(x)))
library(mice)

mice_public2 <- mice(public2, m = 5,   seed = 22112)
public2_missing_handled <- complete(mice_public2)
apply(public2_missing_handled, 2, function(x) sum(is.na(x)))


