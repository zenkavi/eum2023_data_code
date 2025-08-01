###########################################################################################################################
###########################################################################################################################
## Make choices.csv (combine all subjects' choices)
###########################################################################################################################
###########################################################################################################################

# Get a list of all subject numbers
subs <- list.dirs(path=datadir, full.names=F, recursive=F)

# There are four sessions per subject.
sessions <- c(1:4)

# Placeholder
choices <- data.frame()

# Loop through subject data. We will append subject's data and sessions to the placeholder df.
for (sub in 1:length(subs)) {
  for (sesh in sessions) {
    
    append_me <- read.csv( paste0(datadir,subs[sub],"/choices_s",toString(sessions[sesh]),"_",subs[sub],".csv") )
    append_me["session"] <- sesh
    trialsPerBlock <- length(append_me$parcode)
    append_me$trial <- append_me$trial + trialsPerBlock*(sesh-1)
    choices <- rbind(choices, append_me)
    
  }
}

################################
## CLEANING and TRANSFORMATIONS:

# Fix choice variable. When choice left =1 and choice right =0 (instead of =2).
choices$choice[choices$choice==2] <- 0

# Value of left item - value of right item
choices$lr_diff <- choices$avgWTP_left - choices$avgWTP_right

# Difficulty
choices$difficulty <- abs(choices$avgWTP_left - choices$avgWTP_right)

# Better item location
choices$best_item_loc <- 1
choices$best_item_loc[choices$lr_diff < 0] <- 0

# Corrected probability of choosing left
choices <- choices %>%
  group_by(parcode, lr_diff) %>%
  mutate(meanP = mean(choice)) %>%
  ungroup()
choices$corrChoice <- choices$choice - choices$meanP

# Hidden indicator
choices$hidden <- 0
choices$hidden[choices$type=="Hidden"] <- 1
choices$hidden <- factor(choices$hidden)

# Drop all trials that are missing any data
choices <- na.omit(choices)                  # 2021.5.10: BATCH 1 had 0 obs dropped at this stage !!!

# Odd trials only for estimation
oddTrials <- which(choices$trial %% 2 == 1)
choices_odd <- choices[oddTrials,]

# even trials only for simulations
evenSubjTrials <- which(choices$trial %% 2 == 0)
choices_even <- choices[evenSubjTrials,]

##
################################

# Output this dataset to output
save(choices,        file=file.path(tempdir, "choices.R"))
save(choices_odd,    file=file.path(tempdir, "choices_odd.R"))
save(choices_even,   file=file.path(tempdir, "choices_even.R"))


###########################################################################################################################
###########################################################################################################################
## Make fixationsR.csv (combine all subjects' fixations)
###########################################################################################################################
###########################################################################################################################

# Placeholder
fixationsR <- data.frame()

# Loop through subject data. We will append subject's data and sessions to the placeholder df.
for (sub in 1:length(subs)) {
    
  append_me <- read.csv( paste0(datadir,subs[sub],"/fixationsR_",subs[sub],".csv") )
  fixationsR <- rbind(fixationsR, append_me)
    
}

# Rename 'subject' column to 'parcode'
colnames(fixationsR)[colnames(fixationsR) == 'subject'] <- 'parcode'

################################
## CLEANING and TRANSFORMATIONS:

# Fix location variable. When location left =1 and location right =0 (instead of =2).
fixationsR$location[fixationsR$location==2] <- 0

# Number of fixations per trial
fixationsR <- fixationsR %>%
  group_by(parcode, trial) %>%
  mutate(max_fix_num = max(fix_num)) %>%
  ungroup()

# Net fixation (L-R)
fixationsR$temp_fix_dur <- fixationsR$fix_dur * (fixationsR$location*2-1) # Makes L positive and R negative
fixationsR <- fixationsR %>%
  group_by(parcode, trial) %>%
  mutate(lr_netFix = sum(temp_fix_dur)) %>%
  ungroup()

# First fixation indicator
fixationsR <- fixationsR %>%
  group_by(parcode, trial) %>%
  mutate(firstFix = (fix_num==min(fix_num))) %>%
  ungroup()

# Middle fixation indicator
fixationsR <- fixationsR %>%
  group_by(parcode, trial) %>%
  mutate( middleFix = ((fix_num!=min(fix_num)) & (fix_num !=max(fix_num))) ) %>%
  ungroup()

# Last fixation indicator
fixationsR <- fixationsR %>%
  group_by(parcode, trial) %>%
  mutate(lastFix = (fix_num==max(fix_num))) %>%
  ungroup()

# Last fixation duration
fixationsR <- fixationsR %>%
  group_by(parcode, trial) %>%
  mutate(lastFixDur = fix_dur[lastFix==1]) %>%
  ungroup()

# Last fixated item total duration
fixationsR$lastFixLoc <- 0
fixationsR$lastFixLoc[fixationsR$lastFix==T] <- fixationsR$location[fixationsR$lastFix==T]
fixationsR <- fixationsR %>%
  group_by(parcode, trial) %>%
  mutate(lastFixLoc = sum(lastFixLoc)) %>%
  ungroup() # last fix loc is one value per group. sum of 0's =0 is R, 0's +1=1 is L.
fixationsR$matchLastFix <- (fixationsR$location == fixationsR$lastFixLoc)
fixationsR$lastFix_totDur <- 0
fixationsR$lastFix_totDur[fixationsR$matchLastFix==1] <- fixationsR$fix_dur[fixationsR$matchLastFix==1]
fixationsR <- fixationsR %>%
  group_by(parcode, trial) %>%
  mutate(lastFix_totDur = sum(lastFix_totDur)) %>%
  ungroup()

# Time advantage to other item (Other item total fix dur - last item total fix dur + last fixation duration)
#fixationsR$temp_fix_dur <- fixationsR$fix_dur * -(fixationsR$matchLastFix*2-1) # Makes other positive and last fix negative
fixationsR <- fixationsR %>%
  group_by(parcode, trial) %>%
  mutate(time_adv_nFix = -1*(sum(fix_dur)-2*lastFix_totDur+lastFixDur)) %>%
  ungroup()

# relative fixation time (L/R)
# 2021.5.13: I'm going to depreciate this and use net fixation (L-R) in the summary statistics table instead. This is because
# relative fixation time is Inf when R is 0. This drags the mean and max to Inf. In order to get around this, I can ignore the
# Inf, but this is not ideal either, since I'm dropping all 1 fixation trials from the summary statistics.
fixationsR$temp_fix_dur_L_pre <- fixationsR$fix_dur * (fixationsR$location) 
fixationsR$temp_fix_dur_R_pre <- fixationsR$fix_dur * abs(fixationsR$location-1) 
fixationsR <- fixationsR %>%
  group_by(parcode, trial) %>%
  mutate(temp_fix_dur_L = sum(temp_fix_dur_L_pre),
         temp_fix_dur_R = sum(temp_fix_dur_R_pre)) %>%
  ungroup() 
fixationsR$relativeFixTime <- fixationsR$temp_fix_dur_L / fixationsR$temp_fix_dur_R
fixationsR$relativeFixTime[is.infinite(fixationsR$relativeFixTime)] <- NA

# Drop all trials that are missing any data
fixationsR <- na.omit(fixationsR)                  # 2021.5.10: BATCH 1 had 0 obs dropped at this stage (!!!)

# Odd trials only for estimation
oddTrials <- which(fixationsR$trial %% 2 == 1)
fixationsR_odd <- fixationsR[oddTrials,]

##
################################

# Output this dataset to output
save(fixationsR,     file=file.path(tempdir, "fixationsR.R"))
save(fixationsR_odd, file=file.path(tempdir, "fixationsR_odd.R"))



###########################################################################################################################
###########################################################################################################################
## Make choices_fixationsR.csv 
###########################################################################################################################
###########################################################################################################################

# Outer merge
cfr <- merge(choices, fixationsR, by=c('parcode','trial'), all=T)

################################
## CLEANING and TRANSFORMATIONS:

# Drop all trials that are missing any data. We can use na.omit() because any trial that is missing ANY fixation data is 
# entirely missing ALL fixation data. This makes it convenient to drop using na.omit().
list_of_dropped_trials <- cfr[is.na(cfr$fix_dur),][,c('parcode','trial')]
drop_these <- list_of_dropped_trials %>%
  mutate(drop_me = 1)
cfr <- merge(cfr, drop_these, by=c('parcode','trial'), all=T)
cfr <- cfr[is.na(cfr$drop_me),] # drop_me is either 1 or NA. Keep obs when it's NA.

# Value of fixated item
cfr$v_fix <- cfr$avgWTP_left
cfr$v_fix[cfr$location==0] <- cfr$avgWTP_right[cfr$location==0]

# Value of non-fixated item
cfr$v_nfix <- cfr$avgWTP_left
cfr$v_nfix[cfr$location==1] <- cfr$avgWTP_right[cfr$location==1]

# First fixation to best item
cfr <- cfr %>%
  group_by(parcode, trial) %>%
  mutate(firstFixBest = (first(best_item_loc)==first(location))) %>%
  ungroup()

# Corrected First seen chosen
cfr <- cfr %>%
  group_by(parcode, trial) %>%
  mutate(firstFixChosen = (first(location)==first(choice))) %>%
  ungroup()
cfr <- cfr %>%
  group_by(parcode, lr_diff) %>%
  mutate(corr_firstFixChosen = firstFixChosen - mean(firstFixChosen)) %>%
  ungroup()

# Corrected Last fixation chosen
cfr <- cfr %>%
  group_by(parcode, trial) %>%
  mutate(lastFixChosen = (last(location)==last(choice))) %>%
  ungroup()
cfr <- cfr %>%
  group_by(parcode, lr_diff) %>%
  mutate(corr_lastFixChosen = lastFixChosen - mean(lastFixChosen)) %>%
  ungroup()

# Value of last fixated item - other item
cfr <- cfr %>%
  group_by(parcode, trial) %>%
  mutate(fix_diff = last(v_fix)-last(v_nfix)) %>%
  ungroup()

# percent time fixating at item
cfr <- cfr %>%
  group_by(parcode, trial) %>%
  mutate(tot_fix_dur = sum(fix_dur)) %>%
  ungroup()
cfr$percent_time_fix <- cfr$tot_fix_dur / cfr$rt

# Add a variable that will be used to help convert to Binomial data
cfr <- cfr %>%
  mutate(n = 1)

# Odd trials only for estimation
oddTrials <- which(cfr$trial %% 2 == 1)
cfr_odd <- cfr[oddTrials,]

##
################################

# Output this dataset to output
save(cfr,            file=file.path(tempdir, "cfr.R"))
save(cfr_odd,        file=file.path(tempdir, "cfr_odd.R"))
save(list_of_dropped_trials, file=file.path(tempdir, "list_of_dropped_trials.R"))


###########################################################################################################################
###########################################################################################################################
## Make fixations dataframe
###########################################################################################################################
###########################################################################################################################

################################
## CLEANING and TRANSFORMATIONS:

# Placeholder
fixations <- data.frame()

# Loop through subject data. We will append subject's data and sessions to the placeholder df.
for (sub in 1:length(subs)) {
  
  append_me <- read.csv( paste0(datadir,subs[sub],"/fixations_",subs[sub],".csv") )
  fixations <- rbind(fixations, append_me)
  
}
##
################################

# Output this dataset to output
save(fixations,      file=file.path(tempdir, "fixations.R"))

###########################################################################################################################
###########################################################################################################################
## Make choices_fixations.csv 
###########################################################################################################################
###########################################################################################################################

# Outer merge
cf <- merge(choices, fixations, by=c('parcode','trial'), all=T)

################################
## CLEANING and TRANSFORMATIONS:

# Fixations data does not have any NA since it still keeps the trials where subject did not follow instructions.
# Must manually drop the trials that were dropped when we looked at cfr.
# ex of droppped trial: Subject does not stare at fixation cross, or subject makes choice before fixating on any items.
cf <- merge(cf, drop_these, by=c('parcode','trial'), all=T)
cf <- cf[is.na(cf$drop_me),] # drop_me is either 1 or NA. Keep obs when it's NA.

# Value of fixated item
cf$v_fix <- cf$avgWTP_left
cf$v_fix[cf$location==2] <- cf$avgWTP_right[cf$location==2]

# Value of non-fixated item
cf$v_nfix <- cf$avgWTP_left
cf$v_nfix[cf$location==1] <- cf$avgWTP_right[cf$location==1]

# Value difference of fixated - non-fixated item
cf$fix_diff <- cf$v_fix-cf$v_nfix

# Latency duration
cf$latency <- 0
cf$latency[cf$location==4] <- cf$duration[cf$location==4]
cf <- cf %>%
  group_by(parcode, trial) %>%
  mutate(latency = sum(latency)) %>%
  ungroup()

# Value of first fixated - value other
cf <- cf %>%
  group_by(parcode, trial) %>%
  mutate(v_firstFix_other = v_fix[3]-v_nfix[3]) %>%
  ungroup()

# First fixation indicator
cf <- cf %>%
  group_by(parcode, trial) %>%
  mutate(firstFix = (row_number()==1)) %>%
  ungroup()

# Odd trials only for estimation
oddTrials <- which(cf$trial %% 2 == 1)
cf_odd <- cf[oddTrials,]

##
################################

# Output this dataset to output
save(cf,             file=file.path(tempdir, "cf.R"))
save(cf_odd,         file=file.path(tempdir, "cf_odd.R"))
