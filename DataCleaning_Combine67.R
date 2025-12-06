### combine the two datasets ####
# requirements: public2_wt, public2, hints72_wt, hints72
# public2_wt and public2 from DataCleaning_Cycle6.R
# hints72_wt and public2 from DataCleaning_Cycle7.R

public2_wt <- public2_wt %>% rename(FINWT = PERSON_FINWT0)
hints72_wt <- hints72_wt %>% rename(FINWT = PERSON_FINWT0)

### harmonize weights ####
public2_wt_df <- matrix(0, nrow = nrow(public2_wt), ncol =101)
public2_wt_df <- data.frame(public2_wt_df)
colnames(public2_wt_df) <- c("FINWT", paste0("PERSON_FINWT", 1:100 ))
public2_wt_df$FINWT <- public2_wt$FINWT / 2
public2_wt_df[,paste0("PERSON_FINWT", 1:50)] <- public2_wt[,paste0("PERSON_FINWT", 1:50)]/2
for (i in 51:100){
  public2_wt_df[,paste0("PERSON_FINWT", i)] <- public2_wt$FINWT / 2
}

hints72_wt_df <- matrix(0, nrow = nrow(hints72_wt), ncol =101)# hints72_wt[,paste0("PERSON_FINWT", 0:50)]
hints72_wt_df <- data.frame(hints72_wt_df)
colnames(hints72_wt_df) <- c("FINWT", paste0("PERSON_FINWT", 1:100 ))
hints72_wt_df$FINWT <- hints72_wt$FINWT / 2
hints72_wt_df[,paste0("PERSON_FINWT", 51:100)] <- hints72_wt[,paste0("PERSON_FINWT", 1:50)]/2
for (i in 1:50){
  hints72_wt_df[,paste0("PERSON_FINWT", i)] <- hints72_wt$FINWT / 2
}


public2_wt_final <- cbind(hints67_missing_handled[1:nrow(public2),], 
                          public2_wt_df)
hints72_wt_final <- cbind(hints67_missing_handled[(nrow(public2)+1):nrow(hints67_missing_handled),], 
                          hints72_wt_df)

hints67_wt <- rbind(public2_wt_final, hints72_wt_final) # combine

# variable type modifications
hints67_wt$AccessOnlineRecord4 <- as.integer(hints67_wt$AccessOnlineRecord4) -1
hints67_wt$OwnAbilityTakeCareHealth2 <- as.integer(hints67_wt$OwnAbilityTakeCareHealth2)
hints67_wt$FreqGoProvider2 <- as.integer(hints67_wt$FreqGoProvider2)
hints67_wt$SocMed_Interacted2 <- as.integer(hints67_wt$SocMed_Interacted2)