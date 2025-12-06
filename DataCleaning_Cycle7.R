#### HINTS cycle 7 cleaning  ####

# load package
library(tidyverse)
library(mice)
library(doParallel)


ne <- new.env()  # Create a new environment
load(file = "/Users/ja355318/Library/CloudStorage/OneDrive-UniversityofCentralFlorida/Hint/Data/HINTS7_R_20250505/hints7_public.rda", env = ne) # Load the data into the new environment
ls(env = ne) # List objects in the new environment
hints7 <- ne$public # Access and copy the specific object
rm(ne) # Remove the temporary environment (optional)


dim(hints7)

# Telehealth use

colnames(hints7)
table(hints7$AccessOnlineRecord3)
table(hints7$ReceiveTelehealthCare)

# Asynchronous
hints7$AccessOnlineRecord2 <- hints7$AccessOnlineRecord3
hints7$AccessOnlineRecord3 <- (hints7$AccessOnlineRecord2 %in% c("1 to 2 times", "3 to 5 times", "6 to 9 times", "10 or more times"))*1 +
  (hints7$AccessOnlineRecord2 %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)"))*(-1)

hints7$AccessOnlineRecord4 <- hints7$AccessOnlineRecord2
hints7$AccessOnlineRecord4[hints7$AccessOnlineRecord4 %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA
hints7$AccessOnlineRecord4[hints7$AccessOnlineRecord4 == "I do not have an online medical record or patient portal tha"] <- "0"
hints7$AccessOnlineRecord4 <- factor(as.character(hints7$AccessOnlineRecord4), levels = c("0", "1 to 2 times", "3 to 5 times", "6 to 9 times", "10 or more times"))

# Synchronous
hints7$ReceiveTelehealthCare2 <- (hints7$ReceiveTelehealthCare %in% c("Missing data (Not Ascertained)","Missing data (Web partial - Question Never Seen)"))*(-1) + 
  (hints7$ReceiveTelehealthCare %in% c("Yes, by video", "Yes, by phone call (voice only with no video)", "Yes, some by video and some by phone call")) * 1
hints7$ReceiveTelehealthCare2[hints7$ReceiveTelehealthCare2 == -1] <- NA


# age 
hints7$AgeGrpB2 <- as.character(hints7$AgeGrpB)

# gender
hints7$BirthGender <- hints7$BirthSex

# use internet
hints7$UseInternet <- hints7$FreqUseInternet

# form type
hints7$FORMTYPE <- hints7$FormType

# patients with family
hints7$TotalHousehold2 <- hints7$TotalHousehold

# select variables

hints72_wt <- hints7[,c("AccessOnlineRecord4", "ReceiveTelehealthCare2", "ReceiveTelehealthCare", 
                        "AgeGrpB2", "RaceEthn5","BirthGender","TotalHousehold2", "EducA",
                        "SocMed_Interacted", "UseInternet", "FORMTYPE",  
                        "OwnAbilityTakeCareHealth",
                        "FreqGoProvider", "NCHSURCODE2013",
                        "MedConditions_Depression","MedConditions_Diabetes",
                        "MedConditions_HighBP", "MedConditions_HeartCondition", "MedConditions_LungDisease",
                        paste0("PERSON_FINWT", 0:50)
)]


hints72_wt <- hints72_wt[!is.na(hints72_wt$AccessOnlineRecord4) & !is.na(hints72_wt$ReceiveTelehealthCare2), ]
hints72 <- hints72_wt %>% select(-paste0("PERSON_FINWT", 0:50))

# household
hints7$TotalHousehold2[hints7$TotalHousehold2 %in% c(-9,-7,-4) ] <- NA
hints7$TotalHousehold2[hints7$TotalHousehold2 >1 ] <- "2+"


# Education
hints7$EducA <- as.character(hints7$EducA)
hints7$EducA[hints7$EducA %in% c("Missing Data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA


# Race and Ethnicity
hints72$RaceEthn6 <- as.character(hints72$RaceEthn5)
hints72$RaceEthn6[hints72$RaceEthn6 %in% c("Missing Data--Not Ascertained","Missing data (Web partial - Question Never Seen)")] <- NA
table(hints72$RaceEthn6)
hints72$RaceEthn5 <- NULL

# Gender
hints72$BirthGender2 <- as.character(hints72$BirthGender)
hints72$BirthGender2[hints72$BirthGender2 %in% c("Missing data (Not Ascertained)","Missing data (Web partial - Question Never Seen)", "Multiple responses selected in error", "Dont know")] <- NA
hints72$BirthGender <- NULL

# Social media
hints72$SocMed_Interacted2 <- as.character(hints72$SocMed_Interacted)
hints72$SocMed_Interacted2[hints72$SocMed_Interacted2 %in% c("Missing data (Not Ascertained)","Missing data (Web partial - Question Never Seen)", "Multiple responses selected in error")] <- NA
hints72$SocMed_Interacted2[hints72$SocMed_Interacted2 == "Never"] <- 0
hints72$SocMed_Interacted2[hints72$SocMed_Interacted2 == "Less than once a month"] <- 1
hints72$SocMed_Interacted2[hints72$SocMed_Interacted2 == "A few times a month"] <- 2
hints72$SocMed_Interacted2[hints72$SocMed_Interacted2 %in% c("At least once a week", "Almost every day")] <- 3
hints72$SocMed_Interacted <- NULL
table(hints72$SocMed_Interacted2)

# Internet Use
hints72$UseInternet2 <- as.character(hints72$UseInternet)
hints72$UseInternet2[hints72$UseInternet2 == "Never"]  <- "No"
hints72$UseInternet2[hints72$UseInternet2 %in% c("A few times a week","About once per day","Less than once per week","More than once per day","Rarely")]  <- "Yes"
hints72$UseInternet2[hints72$UseInternet2 == "Missing data (Not Ascertained)"] <- NA
table(hints72$UseInternet2)
hints72$UseInternet <- NULL

# Form type
hints72$FORMTYPE2 <-as.character(hints72$FORMTYPE)
hints72$FORMTYPE2[hints72$FORMTYPE2 == "HINTS7, standard version - paper"] <- "paper"
hints72$FORMTYPE2[hints72$FORMTYPE2 == "HINTS7, standard version - web"] <- "web"
hints72$FORMTYPE <- NULL

# Own ability to take care of health
hints72$OwnAbilityTakeCareHealth2 <- as.character(hints72$OwnAbilityTakeCareHealth)
hints72$OwnAbilityTakeCareHealth2[hints72$OwnAbilityTakeCareHealth2 %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)", "Multiple responses selected in error")] <- NA
hints72$OwnAbilityTakeCareHealth2[hints72$OwnAbilityTakeCareHealth2 %in% c("Not confident at all", "A little confident") ] <- 0
hints72$OwnAbilityTakeCareHealth2[hints72$OwnAbilityTakeCareHealth2 == "Somewhat confident" ] <- 1
hints72$OwnAbilityTakeCareHealth2[hints72$OwnAbilityTakeCareHealth2 == "Completely confident" ] <- 2
hints72$OwnAbilityTakeCareHealth2[hints72$OwnAbilityTakeCareHealth2 == "Very confident" ] <- 3
hints72$OwnAbilityTakeCareHealth <- NULL

# frequency of care
hints72$FreqGoProvider2 <- as.character(hints72$FreqGoProvider)
hints72$FreqGoProvider2[hints72$FreqGoProvider2%in% c("Missing data (Not Ascertained)","Missing data (Web partial - Question Never Seen)", "Multiple responses selected in error")] <- NA
table(hints72$FreqGoProvider2)
hints72$FreqGoProvider <- NULL

# age
hints72$AgeGrpB2[hints72$AgeGrpB2%in%c("Missing Data (Not Ascertained)","Unreadable or Nonconforming Numeric Response", "Missing data (Web partial - Question Never Seen)")] <- NA
hints72$AgeGrpB2[hints72$AgeGrpB2 %in% c("65-74", "75+")] <- "65+"
hints72$AgeGrpB2 <- as.character(hints72$AgeGrpB2)
hints72$AgeGrpB2[hints72$AgeGrpB2 %in% c("18-34", "35-49")] <- "18-49"
hints72$AgeGrpB2 <- as.factor(hints72$AgeGrpB2)
table(hints72$AgeGrpB2)

# medical conditions

hints72$MedConditions_Depression <- as.character(hints72$MedConditions_Depression)
hints72$MedConditions_Depression[hints72$MedConditions_Depression %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA

hints72$MedConditions_Diabetes <- as.character(hints72$MedConditions_Diabetes)
hints72$MedConditions_Diabetes[hints72$MedConditions_Diabetes %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA

hints72$MedConditions_HighBP <- as.character(hints72$MedConditions_HighBP)
hints72$MedConditions_HighBP[hints72$MedConditions_HighBP %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA

hints72$MedConditions_HeartCondition <- as.character(hints72$MedConditions_HeartCondition)
hints72$MedConditions_HeartCondition[hints72$MedConditions_HeartCondition %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA

hints72$MedConditions_LungDisease <- as.character(hints72$MedConditions_LungDisease)
hints72$MedConditions_LungDisease[hints72$MedConditions_LungDisease %in% c("Missing data (Not Ascertained)", "Missing data (Web partial - Question Never Seen)")] <- NA


# make variables factor 
for(i in colnames(hints72)){
  hints72[,i] <- as.factor(hints72[,i])
}

table(hints72$RaceEthn6)
hints72$RaceEthn6 <- factor(hints72$RaceEthn6, levels = c("Non-Hispanic White", "Non-Hispanic Black or African American", "Hispanic", "Non-Hispanic Asian", "Non-Hispanic Other"))
hints72$FreqGoProvider2 <- factor(hints72$FreqGoProvider2, levels = c("None", "1 time", "2 times", "3 times", "4 times", "5-9 times", "10 or more times"))

# neighborhood 
hints72$Neighborhood <- as.character(hints72$NCHSURCODE2013)
hints72$Neighborhood[hints72$Neighborhood %in% c("Metropolitan: large metro")] <- "LargeMetro"
hints72$Neighborhood[hints72$Neighborhood %in% c("Metropolitan: large fringe metro")] <- "LargeFringeMetro"
hints72$Neighborhood[hints72$Neighborhood %in% c("Metropolitan: medium metro","Metropolitan: small metro")] <- "MediumSmallMetro"
hints72$Neighborhood[hints72$Neighborhood %in% c("Non-metropolitan: micropolitan","Non-metropolitan: noncore")] <- "NonMetro"
hints72$Neighborhood <- factor(hints72$Neighborhood, levels = c("LargeMetro", "LargeFringeMetro", "MediumSmallMetro", "NonMetro") )
hints72$NCHSURCODE2013 <- NULL

## missing imuptation #### 
colnames(hints72); nrow(hints72)
apply(hints72, 2, function(x) sum(is.na(x)))

mice_hints72 <- mice(hints72, m = 5,   seed = 22112)
hints72_missing_handled <- complete(mice_hints72)
apply(hints72_missing_handled, 2, function(x) sum(is.na(x)))

