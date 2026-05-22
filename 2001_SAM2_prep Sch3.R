rm(list = ls())
########################### 
#    SOCITS survey        #
#     SAM2 model prep     #
########################### 

#######################################################################################
#checked for all the code files for school 2 and all of them are spilt in the project

########################################################################################


###Choose raw data or imputed data
#input <- "raw"
input <- 1
# input <- 2
# input <- 3
###Choose school
# sch_num <- 2
sch_num <- 3


#############
#  Purpose  #
#############


# Data preparation script for the SAM2 analysis 
# Adapted from 
# 2022 SAM2 Sustainable Behaviour (Constantin von Stackelberg's L4 maxi)
# Written by L. Barsalou, Feb 2022 (adapted from previous scripts written by LB and Leo Dutriaux)


#########################################################################

##INPUT FILES REQUIRED

##In order for us to make it easy to input the measures and the situations, these should be placed into the csv files "situation_names.csv" and "situation_measures_names.csv"

##DATAFRAMES: what they are and what they do

#df: this is the dataframe with all of the data from the survey

#df_imputed: this is the imputed data set.  When we have real data, this should be replaced with df.

# situations.df: all items related to stress in each of the situations
# df_idm_2: individual differences, which are used to decide which participants to exclude

#df: this is the dataframe with all of the SAM2 responses for those individuals 

#df_SAM2_means: mean values across SAM2 items for each participant

##STRUCTURE OF THE CODE

##The following code does a few things.  Broadly, it loads in the qualtrics survey data; checks for outliers by looking at measures such as the duration of the standard deviation of the answers; and then removes the outliers and manipulates the data into a form to be used later.

##The code is split into the following sections, hopefully to make it easier to identify whuch bits do what

##SECTION: START_UP_R: this loads up the libraries etc. for R

##SECTION: LOAD_IN_THE_SURVEY: this section loads in the survey, and then separates out the different measures e.g., situational, networks, demographics etc.

##SECTION: DIAGNOSTICS: this sections plots data such as the durations, and also calculated the standard deviations and intraclass correlations (ICC) to identify any outliers.  The output from this section is a set of diagnostic dataframes, some identified outliers, and then the situational data with these outliers removed

##SECTION: CALC_FINAL_ICC: this section calculates the intraclass correlations for all individuals which have been included in the final analysis.

##SECTION: GENERATE_DATA_FILES: this section generates a number of dataframes for use in the later analysis, and then saves them

##SECTION: INITIAL_FACTOR_ANALYSIS: here an initial factor analysis is run on the SAM2 data

#########################################################################

##SECTION: START_UP_R

#########################
#                       #
#    Load packages      #
#                       #
#########################
library(readr)
library(reshape2)
library(dplyr)
library(tidyr)
library(ggplot2)
library(psych)
#install.packages("dplyr")


#########################
#    Main script        #
#########################

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################
#########################
#                       #
#    Load packages      #
#                       #
#########################
library(readr)
library(reshape2)
library(dplyr)
library(tidyr)
library(ggplot2)
library(psych)


##########################################################

##SECTION: LOAD_IN_THE_SURVEY

# Assign rating names in the original (unrandomised) block order
#####################################not required as our file already has the the source loaded 
##read in the measures and the situation names 
# 
# if (sch_num == 2) rating_names <- read.csv(paste0(gitaddress,"/situation_measures_names.csv"))
# if (sch_num == 3) rating_names <- read.csv(paste0(gitaddress,"/situation_measures_names_sch3.csv"))
# 
# 
# names(rating_names)[1] <- "Measure"
# no_ratings<-length(rating_names$Measure)
# 
# if (sch_num == 2) situation_names <-read.csv(paste0(gitaddress,"/situation_names.csv"))
# if (sch_num == 3) situation_names <-read.csv(paste0(gitaddress,"/situation_names_sch3.csv"))
# names(situation_names) <- "Situation"
# no_situations<-length(situation_names$Situation)

# 
# if (input == "raw" & sch_num == 2) df <- read_csv("SOCITS_school_2_raw_data.csv")
# if (is.numeric(input) & sch_num == 2) df <- read.csv(paste0("SOCITS_school_2_imp_",input,".csv"))
# 
# if (input == "raw" & sch_num == 3) df <- read_csv("SOCITS_school_3_raw_data.csv")
# if (is.numeric(input) & sch_num == 3) df <- read.csv(paste0("SOCITS_school_3_imp_",input,".csv"))
# 
# 
# 

####################################################################################
###this  is in 1300 till
#####################################################################################
##load in the data

sel_imp<-1 #"raw" ##decide which raw or imputed dataset to include

if(is.numeric(sel_imp)){
  
  df <- read.csv(paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_imp_",sel_imp,".csv"))
  
}else{
  
  df<-read.csv(paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_raw.csv"))
  
}
#df$...1 <- NULL ##get rid of the first columnd # doesnot work 
df<- df%>% select(-c(X))
head(df)##and have a look

##remove the detritus at the top of the dataframe

### REVISE as needed ###
# Set the number of participants to be analyzed
n_partic <- dim(df)[1]

df_2 <- df



#####Change to refer to the unsituated, demogs and networks block


#####

##durations

# Create a data frame for the durations, demographic information, and later individual difference measures (df_idm_2)
# Select the column with survey durations and add a column for participant numbers
df_idm_2 <- dplyr::select(df_2, grep("duration", names(df_2)))
colnames(df_idm_2) <- c("duration")
df_idm_2$duration <- as.numeric(unlist(df_idm_2$duration))


###the following works with the original data, but not with the imputed (hence using df_2 as an input.  With real data this can be adjusted)

# Response to the survey evaluation questions

#df_idm_2[, "qualitative_evaluation"] <- df_2[,"Feedback_survey_text"]

# Responses to the survey experience items
df_idm_2[, "survey_enjoyed"] <- df_2[,"Feedback_Survey_1"]
df_idm_2[, "survey_relevant_me"] <- df_2[,"Feedback_Survey_14"]
df_idm_2[, "survey_relevant_students"] <- df_2[,"Feedback_Survey_15"]
df_idm_2[, "survey_long"] <- df_2[,"Feedback_Survey_16"]
df_idm_2[, "survey_boring"] <- df_2[,"Feedback_Survey_17"]
hist(df_idm_2$survey_enjoyed)
hist(df_idm_2$survey_relevant_me)
hist(df_idm_2$survey_relevant_students)
hist(df_idm_2$survey_long)
hist(df_idm_2$survey_boring)
#Suggested additional situations

#df_idm_2[, "other_suggested_sits"] <- df_2[,"Feedback_other_qs"]

# Select the column names with the SAM2 data.
# First select the columns with the SAM2 DV (stress & loneliness), 
# and then select the columns with the SAM2 predictors
####*** Also do the same for loneliness
####Jim: have put loneliness and stress into the same df for now

##load in the imputed data for running the situational code


if (input == "raw" & sch_num == 2) df_imputed <- read_csv("SOCITS_school_2_raw_data.csv")
if (is.numeric(input) & sch_num == 2) df_imputed <- read.csv(paste0("SOCITS_school_2_imp_",input,".csv"))

if (input == "raw" & sch_num == 3) df_imputed <- read_csv("SOCITS_school_3_raw_data.csv")
if (is.numeric(input) & sch_num == 3) df_imputed <- read.csv(paste0("SOCITS_school_3_imp_",input,".csv"))


# if (input == "raw") df_imputed <- read_csv("SOCITS_school_3_raw_data.csv")
# if (is.numeric(input)) df_imputed <- read.csv(paste0("SOCITS_school_2_imp_",input,".csv"))

# df_imputed <- read_csv("SOCITS_school_2_imp_1.csv")
df_imputed$...1 <- NULL ##get rid of the first column 


situations.df <- df_imputed %>% select(grep("stress_s", names(df_imputed)), ##here the extra _s is due to the inclusion of eustress
                                       grep("loneliness_s", names(df_imputed)), ##and similarly here.  Jim: it might be worth doing this for all the inclusions here
                                       grep("lookinfrward_", names(df_imputed)),
                                       grep("feelingsupp_", names(df_imputed)),
                                       grep("keptthinking_", names(df_imputed)),
                                       grep("attention_", names(df_imputed)),
                                       grep("dealingwith_", names(df_imputed)),
                                       grep("idoit_", names(df_imputed)),
                                       grep("happensme_", names(df_imputed)),
                                       grep("staffthere_", names(df_imputed))
) %>% mutate(socits_ID=1:length(df_imputed$stress_s1_1))# %>% select(-duration)


situations.df <- df_imputed %>% dplyr::select(grep(paste(rating_names$Measure,collapse = "_s|"), names(df_imputed))) %>% mutate(socits_ID=1:length(df_imputed$stress_s1_1))

names(situations.df)

##the network questions

#networks.df <- df %>% dplyr::select(grep("net_", names(df))) %>% mutate(socits_ID=1:n_partic) ##@Mark: any I'm missing?

##the demographic items

demos.df<-df %>% dplyr::select(gender,grep("Disability", names(df)),grep("Ethnicity", names(df)),grep("Fam_", names(df))) %>% mutate(socits_ID=1:n_partic)

##################################################################################################################################################################
#done in the 1300_reject_*till 582 code line 
#################################################################################################################################################################

##SECTION: DIAGNOSTICS

##check the diagnostic values for the duration 

min(df_idm_2$duration)
median(df_idm_2$duration)
max(df_idm_2$duration)
IQR(df_idm_2$duration)

# Add participant numbers to the rows and reorder
df_idm_2 <- mutate(df_idm_2,socits_ID = 1:nrow(df_idm_2))
df_idm_2 <- df_idm_2[, c(ncol(df_idm_2),1:(ncol(df_idm_2)-1))]

# Plot the durations to assess outliers.  Ignore the warning message about Continuous X Aesthetic
ggplot(df_idm_2, aes(socits_ID, duration)) + geom_boxplot(colour="purple") + geom_jitter(width=.05, height=.0) +
  labs(title = "durations") + xlab("Participants") + scale_y_continuous(name="SD", limits=c(0, 6400))


########

##and the diagnostics for the standard deviation

# Compute the SD for each row in each file

###***Is this the SD for the outcome, or for all vars? 

# partic_SDs <- data.frame(matrix(ncol = 2, nrow = n_partic))
# names(partic_SDs) <- c("partic", "SD")
# partic_SDs[, 1] <- 1:n_partic
# 
# for (partic in 1:n_partic) {
#   partic_SDs[partic, 2] <- sd(situations.df[partic,-1], na.rm=TRUE)
# }

partic_SD_values <- situations.df %>% dplyr::select(-socits_ID)  %>% apply(2,as.numeric) %>% data.frame() %>% apply(1,sd,na.rm=T)

partic_SDs<-data.frame(partic=1:length(partic_SD_values),SD=partic_SD_values)


min(partic_SDs$SD,na.rm=T)
median(partic_SDs$SD,na.rm=T)
max(partic_SDs$SD,na.rm=T)

#Sd across all judgements for each participant
# Plot the SDs to assess outliers.  Ignore the warning message about Continuous X Aesthetic 
ggplot(partic_SDs, aes(partic, SD)) + geom_boxplot(colour="purple") + geom_jitter(width=.05, height=.0) + 
  labs(title = "SDs") + 
  xlab("Participants") + scale_y_continuous(name="SD", limits=c(1, 5))


#################################################

##Now look at the intraclass correlations; whether the standard deviation is zero for each participant; the average correlation of each participant with the mean; diag corr (which is whether two items we think should be correlated strongly are)

##initialise all the dataframes for this

n_partic<-length(df_imputed$stress_s1_1)

# Initialize a data frame for the intraclass correlations (nrow = # ratings)
icc <- data.frame(matrix(ncol = 3, nrow = length(rating_names$Measure)))
names(icc) <- c("rating", "ICC2", "ICC2k")
icc$rating <- rating_names$Measure

# Initialize a data frame for whether the SD for each of a participant's ratings is 0 or not
# (NA when it's not 0, and 99999 when it is).  ncol = # ratings +1 for socits_ID.
partic_rating_sds <- data.frame(matrix(0,ncol = length(rating_names$Measure) + 1, nrow = n_partic))
names(partic_rating_sds) <- c("partic", rating_names$Measure) 
partic_rating_sds$partic <- 1:n_partic

# Initialize a data frame for diagnostic correlations for Regularity X Behav_FeelGood (expected positive)
## *** For what in SOCITS? Check pre-reg expectations 
##Jim: I've chosen stress and feelgood, but obviously this can be changed.
diag_cor <- data.frame(matrix(ncol = 2, nrow = n_partic))
names(diag_cor) <- c("partic", "STRESSxFEELGOOD") 
diag_cor$partic <- 1:n_partic

# Initialize a data frame for the correlation for each participant with the mean ratings, once for each rating, 
# and then a grand mean across all the individual correlations.
# ncol = # ratings + 2 for socits_ID and the meant
ave_cor <- data.frame(matrix(ncol = length(rating_names$Measure) + 2, nrow = n_partic))
names(ave_cor) <- c("partic", rating_names$Measure, "mean") 
ave_cor$partic <- 1:n_partic



###***Update to read the number of situations and ratings from the rating_names 
###Jim: hopefully done
# Main loop for computing ICCs, average correlations to other participants, and diagnostic correlations.
#    The main loop steps through the 13 ratings, one by one, with a nested loop for  participants.
# Set the indices for the columns (situations) that contain each rating. 
#   There are 13 ratings, each containing 32 (23?) items.
#    The first rating starts in column 1 and runs through column 32


situations.df_icc<-situations.df ##set a new data frame for manipulating to calculate the ICC

situations.df_icc$socits_ID<-NULL ##remove the participant IDs to avoid messing up separating out each rating in the following loop

#no_situations_per_rating<-rating_names$No_situations ##this tells us how many situations are in each rating so that we can handle varying situation numbers when calculating the ICC

no_ratings<-length(rating_names$Measure)

for (rating in 1:no_ratings) {
  
  sel_rating<-rating_names$Measure[rating]
  
  # Create a temporary data frame that contains the data for the current rating, so that participants are in the columns.  
  current_ratings <- situations.df_icc %>% dplyr::select(grep(paste0(sel_rating,"_s"), names(situations.df_icc)))
  
  print(names(current_ratings)) ##a sense check that the loop's working
  
  # Now transpose the temporary data frame, so that it is appropriate for ICC() from the psych package.
  #    ICC requires that the data frame containing ratings be transposed, with participants as the columns.
  #    The t() function in r won't work because it produces a matrix of factors in the columns, which ICC() won't accept.
  #    So the transposed data frame must be created column by column using the for loop below.
  #    First, initialize an empty data frame to contain the transposed data, t_df_ratings.
  #    Second, in the for loop, create the new column name for each participant and write in the numeric data.
  #    Note the importance of using as.numeric() in the transposition.
  
  no_situations_per_rating<-length(names(current_ratings))
  
  t_current_ratings <- data.frame(matrix(ncol = n_partic, nrow =no_situations_per_rating))
  
  for (i1 in 1:n_partic) {
    t_current_ratings[, i1] <- as.numeric(current_ratings[i1,])
  }
  
  # Compute the intraclass correlation using ICC() from the psych package (participants judging situations)
  #    Note that the one relevant to us is ICC2, with a random sample of k judges rating all item.
  #    Also relevant is ICC2k, which gives the reliability of the means, bearing on how the unreliability of the mean ratings
  #       attenuates oprediction.
  
  ##Note: there is a possible error here, where the Matrix package needs to take a certain form.  I found that uninstalling, and then reinstalling the package seemed to solve this
  
  icc_results <- ICC(t_current_ratings)
  
  # Store ICC2 and ICC2k in the icc() data frame
  icc[rating,2] <- round(icc_results$results[2,2], 2)
  icc[rating,3] <- round(icc_results$results[5,2], 2)
  
  # Compute the mean ratings across participants for each situation on the current rating (to be used for correlations with the average later)
  rating_means <- numeric(length = no_situations_per_rating)
  for (c1 in 1:no_situations_per_rating) {
    rating_means[c1] <- mean(as.numeric(unlist(current_ratings[,c1])),na.rm=T)
  }
  
  # Embedded loop for participants
  for (partic in 1:n_partic) {
    
    # To assess flatlining, compute whether any of the participant's SDs for a rating are 0 (if so, enter a 99999 in partic_rating_sds)
    sd_temp <- sd(current_ratings[partic,],na.rm=T)
    if(sd_temp == 0 || is.na(sd_temp)) {
      partic_rating_sds[partic,rating+1] <- 99999
    } else {
      partic_rating_sds[partic,rating+1] <- round(sd_temp,1)
    }
    
    # Compute the correlation between a partipant's ratings and the mean rating for the current rating.
    ave_cor[partic, rating+1] <- cor(as.numeric(current_ratings[partic, ]), rating_means)
    
    # End of the participant loop
  }
  
  # End of the main rating loop
}

# Compute the average correlation of a participant's ratings to the mean ratings, across all ratings
# Note that it would be better to do this adding Fisher R to Z transformations
for (p1 in 1:n_partic) {
  ave_cor[p1, (no_ratings+2)] <- mean(as.numeric(ave_cor[p1, 2:(no_ratings+1)]), na.rm = TRUE)
}

# Plot the average correlations to assess outliers.  Ignore the warning message about Continuous X Aesthetic 
ggplot(ave_cor, aes(partic, mean)) + geom_boxplot(colour="purple") + geom_jitter(width=.05, height=.0) + 
  labs(title = "Average correlation to rating means") + 
  xlab("Participants") + scale_y_continuous(name="Avg correlations", limits=c(-1, 1))

###########################################################################################
# By participant, assess diagnostic correlations for STRESSxFEELGOODBAD (expected positive)
# First pull out the block of ratings for each of the 2 judgments

diagnos_df_1 <- df_imputed %>% dplyr::select(grep("stress_s", names(df)))
diagnos_df_2 <- df_imputed %>% dplyr::select(grep("lookinfrward_s", names(df)))

for (partic in 1:n_partic) {
  diag_cor[partic, 2] <- cor(as.numeric(diagnos_df_1[partic, ]), as.numeric(diagnos_df_2[partic,]))
}

# Plot the diagnostic correlations to assess outliers.  Ignore the warning message about Continuous X Aesthetic 
ggplot(diag_cor, aes(partic, STRESSxFEELGOOD)) + geom_boxplot(colour="purple") + geom_jitter(width=.05, height=.0) + 
  labs(title = "STRESSxFEELGOOD") + 
  xlab("Participants") + scale_y_continuous(name="Correlation", limits=c(-1, 1))

###########################################################################################
# Compute summary statistics to identify problematic participants, outlier participants who blew off the study
# Initialize a data frame for the summary statistics
check_summary <- data.frame(matrix(ncol = 5, nrow = n_partic))
names(check_summary) <- c("duration", "SD", "#_flatlines", "STRESSxFEELGOOD", "cor_with_average")

# Compute the threshold for outliers
# The threshold is the 25th percentile (lower end of the IQE) minus 1.5 of the IQR 
#    (i.e., the distance of an outlier from the 25th percentile)
duration_thold <- quantile(df_idm_2$duration, .25) - 
  1.5 * IQR(df_idm_2$duration)

# show all durations
duration_thold <- 100000

sd_thold <- quantile(partic_SDs$SD, .25,na.rm=T) - 
  1.5 * IQR(partic_SDs$SD,na.rm=T)

STRESSxFEELGOOD_thold  <- quantile(diag_cor$STRESSxFEELGOOD, .25, na.rm = TRUE) - 
  1.5 * IQR(diag_cor$STRESSxFEELGOOD, na.rm = TRUE)

ave_cor_thold <- quantile(ave_cor$mean, .25, na.rm = T) - 
  1.5 * IQR(ave_cor$mean, na.rm = T)

n_partic_check<-length(df_idm_2$socits_ID)

# In a participant loop, assess whether each participant has a problem for each relevant measure
for (partic in 1:n_partic_check) {
  
  # First check the durations. Indicate participants who are unusally fast.
  if(df_idm_2[partic, "duration"] < duration_thold) {
    check_summary[partic, "duration"] <- df_idm_2[partic, "duration"]}
  
  # Next check the run block SDs
  if(partic_SDs[partic, "SD"] < sd_thold) {
    check_summary[partic, "SD"] <- partic_SDs[partic, "SD"]}
  
  # Next count up the number of flatlines
  flatlines <- 0
  for (rating in 2:no_ratings) {
    if(partic_rating_sds[partic, rating] == 99999) {
      flatlines <- flatlines + 1
    }
  }
  if(flatlines > 0) {
    check_summary[partic, "#_flatlines"] <- flatlines
  }
  
  # Finally, assess the diagnostic correlations and the average correlation
  if(is.na(diag_cor[partic, "STRESSxFEELGOOD"])) {
    diag_cor[partic, "STRESSxFEELGOOD"] <- -99999
  }
  if(diag_cor[partic, "STRESSxFEELGOOD"] < STRESSxFEELGOOD_thold) {
    check_summary[partic, "STRESSxFEELGOOD"] <- diag_cor[partic, "STRESSxFEELGOOD"]}
  if(ave_cor[partic, "mean"] < ave_cor_thold) {
    check_summary[partic, "cor_with_average"] <- ave_cor[partic, "mean"]}
  
}

##Jim: the output of this is essentially all NAs, as the df_idm_2 is too small.
check_summary

# Delete participants with bad quality data and change n_partic subsequently, both the analysis and individual difference files

##Note from Jim: in this example I will just remove participants 5 and 8 
### MMcC - keeping everyone in test data for now
#situations.df <- situations.df[-c(5,8), ]
# df_5 <- df_5[-c(39,41,44,69,94), ]
# df_idm_1 <- df_idm_1[-c(39,41,44,69,94), ]
#df_idm_2 <- df_idm_2[-c(5,8), ]

##########

##generate a demographics data file for use in plotting for the report

##select only the necessary columns for the demographics, and then add a participant ID

all_demographics<-df_imputed %>% dplyr::select(c("school_year","gender")) %>% mutate(socits_ID=1:length(school_year))

##remove those participants with bad data

use_demographics<-all_demographics 

##redo the participant ID

use_demographics<-use_demographics %>% mutate(socits_ID=1:length(school_year))

##and save the demographics
setwd(working_dir)

write.csv(use_demographics,"use_demographics.csv")

##########



# Renumber the participants from 1 to n_partic, to remove the gaps created by deleting participants above
# First enter the final 
n_partic <- nrow(situations.df)
situations.df[, "socits_ID"] <- 1:n_partic
# situations.df_use<-dplyr::select(situations.df_use, -c("ResponseId"))



###############################################################################################################
#Thid part till code line 746 but ICC3 hasn't been done , but rest in 2000_create*
#####################################################################################################################
##SECTION: CALC_FINAL_ICC


# Recompute the intraclass correlations for the final set of participants
# Again this is the ICC for participants judging situations
# Initialize a data frame for the intraclass correlations
icc_final <- data.frame(matrix(ncol = 3, nrow = no_ratings))
names(icc_final) <- c("rating", "ICC2", "ICC2k")
icc_final$rating <- rating_names$Measure

# Main loop for computing ICCs
#    The main loop steps through the 5 ratings, one by one, with a nested loop for  participants.
# Set the indices for the columns that contain each rating. 
#    Column 1 contains the participant IDs, and then there are 9 ratings, each containing 48 situation-food items (2,125 columns total).
#    The first rating (frequency) starts in column 2 and runs through column 49

# Create a data frame for the ICC computations next

situations.df_icc<-situations.df

situations.df_icc$socits_ID<-NULL ##remove the participant IDs to avoid messing up separating out each rating in the following loop

no_ratings<-length(rating_names$Measure)

for (rating in 1:no_ratings) {
  
  sel_rating<-rating_names$Measure[rating]
  
  # Create a temporary data frame that contains the data for the current rating, so that participants are in the columns.  
  current_ratings <- situations.df_icc %>% dplyr::select(grep(paste0(sel_rating,"_s"), names(situations.df_icc)))
  
  print(names(current_ratings)) ##a sense check that the loop's working
  
  # Now transpose the temporary data frame, so that it is appropriate for ICC() from the psych package.
  #    ICC requires that the data frame containing ratings be transposed, with participants as the columns.
  #    The t() function in r won't work because it produces a matrix of factors in the columns, which ICC() won't accept.
  #    So the transposed data frame must be created column by column using the for loop below.
  #    First, initialize an empty data frame to contain the transposed data, t_df_ratings.
  #    Second, in the for loop, create the new column name for each participant and write in the numeric data.
  #    Note the importance of using as.numeric() in the transposition.
  
  no_situations_per_rating<-length(names(current_ratings))
  
  t_current_ratings <- data.frame(matrix(ncol = n_partic, nrow = no_situations_per_rating))
  
  for (i1 in 1:n_partic) {
    t_current_ratings[, i1] <- as.numeric(current_ratings[i1,])
  }
  
  # Compute the intraclass correlation using ICC() from the psych package (participants judging situations)
  #    Note that the one relevant to us is ICC2, with a random sample of k judges rating all item.
  #    Also relevant is ICC2k, which gives the reliability of the means, bearing on how the unreliability of the mean ratings
  #       attenuates oprediction.
  
  ##Note: there is a possible error here, where the Matrix package needs to take a certain form.  I found that uninstalling, and then reinstalling the package seemed to solve this
  
  icc_results <- ICC(t_current_ratings)
  
  # Store ICC2 and ICC2k in the icc() data frame
  icc_final[rating,2] <- round(icc_results$results[2,2], 2)
  icc_final[rating,3] <- round(icc_results$results[5,2], 2)
  
  # Compute the mean ratings across participants for each situation on the current rating (to be used for correlations with the average later)
  rating_means <- numeric(length = no_situations_per_rating)
  for (c1 in 1:no_situations_per_rating) {
    rating_means[c1] <- mean(as.numeric(unlist(current_ratings[,c1])),na.rm=T)
  }
  
  # Embedded loop for participants
  for (partic in 1:n_partic) {
    
    # To assess flatlining, compute whether any of the participant's SDs for a rating are 0 (if so, enter a 99999 in partic_rating_sds)
    sd_temp <- sd(current_ratings[partic,],na.rm=T)
    if(sd_temp == 0 || is.na(sd_temp)) {
      partic_rating_sds[partic,rating+1] <- 99999
    } else {
      partic_rating_sds[partic,rating+1] <- round(sd_temp,1)
    }
    
    # Compute the correlation between a partipant's ratings and the mean rating for the current rating.
    ave_cor[partic, rating+1] <- cor(as.numeric(current_ratings[partic, ]), rating_means)
    
    # End of the participant loop
  }
  
  # End of the main rating loop
}

# Write the final ICC data to disk
icc_final$ICC2 <- icc_final$ICC2
icc_final$ICC2k <- icc_final$ICC2k
write.csv(icc_final, "@0f-ICC_SAM2_agreement-partic_judge_situations.csv")

#########################################################################
# Compute a second batch of intraclass correlations for the final set of participants.
# This time compute ICCs where situations judge participants.
# Initialize a data frame for the intraclass correlations. nrow = # ratings

icc_final_2 <- data.frame(matrix(ncol = 3, nrow = no_ratings))
names(icc_final_2) <- c("rating", "ICC3", "ICC3k")
icc_final_2$rating <- rating_names$Measure

# Main loop for computing ICCs
#    The main loop steps through the 5 ratings, one by one, with a nested loop for  participants.
# Set the indices for the columns that contain each rating. 
#    Column 1 contains the participant IDs, and then there are 9 ratings, each containing 48 situation-food items (2,125 columns total).
#    The first rating (frequency) starts in column 2 and runs through column 49

# Unlike the previous ICCs, the data don't need to be transposed (they are already in the correct form)

no_ratings<-length(rating_names$Measure)

for (rating in 1:no_ratings) {
  
  sel_rating<-rating_names$Measure[rating]
  
  # Create a temporary data frame that contains the data for the current rating, so that participants are in the columns.  
  current_ratings <- situations.df_icc %>% dplyr::select(grep(paste0(sel_rating,"_s"), names(situations.df_icc)))
  
  print(names(current_ratings)) ##a sense check that the loop's working
  
  # Now transpose the temporary data frame, so that it is appropriate for ICC() from the psych package.
  #    ICC requires that the data frame containing ratings be transposed, with participants as the columns.
  #    The t() function in r won't work because it produces a matrix of factors in the columns, which ICC() won't accept.
  #    So the transposed data frame must be created column by column using the for loop below.
  #    First, initialize an empty data frame to contain the transposed data, t_df_ratings.
  #    Second, in the for loop, create the new column name for each participant and write in the numeric data.
  #    Note the importance of using as.numeric() in the transposition.
  
  no_situations_per_rating<-length(names(current_ratings))
  
  # Transform the data to numeric but don't transpose them
  t_current_ratings <- data.frame(matrix(ncol = no_situations_per_rating, nrow = n_partic))
  
  for (i1 in 1:n_partic) {
    t_current_ratings[i1,] <- as.numeric(current_ratings[i1,])
  }
  
  # Compute the intraclass correlation using ICC() from the psych package.
  #    Note that the one relevant to us is ICC2, with a random sample of k judges rating all item.
  #    Also relevant is ICC2k, which gives the reliability of the means, bearing on how the unreliability of the mean ratings
  #       attenuates oprediction.
  icc_results <- ICC(t_current_ratings)
  
  # Store ICC3 and ICC3k in the icc() data frame
  icc_final_2[rating,2] <- round(icc_results$results[3,2], 2)
  icc_final_2[rating,3] <- round(icc_results$results[6,2], 2)
  
  
  # End of the rating loop
}

# Write the final ICC data to disk
icc_final_2$ICC3 <- round(icc_final_2$ICC3, 2)
icc_final_2$ICC3k <- round(icc_final_2$ICC3k ,2)
write.csv(icc_final_2, "@0g-ICC_SAM2_agreement-situations_judge_partic.csv")

################################################################################
#this is present in 1000_prepare_raw_data till 795
################################################################################

##SECTION: GENERATE_DATA_FILES
#**** Temp_Vars not defined before this point. 
#* was it present in previous data?

# Create the primary data files for assessing critical hypotheses in later scripts
# First, write the file to long version, with all the condition names in a single column
#df_long_tmp <- melt(situations.df, id.vars = "socits_ID", variable.name = "Temp_Vars", value.name = "Rating")
df_long_tmp <- reshape2::melt(situations.df, id.vars = "socits_ID", variable.name = "Temp_Vars", value.name = "Rating")

# Separate the condition names into separate columns
df_long <- separate(df_long_tmp, Temp_Vars, c("Judgment", "Situation", "Junk"), sep="_")

# Remove any unneeded columns
df_long <- dplyr::select(df_long, socits_ID, Situation, Judgment, Rating)

# Add a leading 0 for each situation with a 1 digit number
situations <- df_long$Situation
for (sit in 1:length(situations)) {
  if (situations[sit] == "s1") {situations[sit] <- "s01"}
  if (situations[sit] == "s2") {situations[sit] <- "s02"}
  if (situations[sit] == "s3") {situations[sit] <- "s03"}
  if (situations[sit] == "s4") {situations[sit] <- "s04"}
  if (situations[sit] == "s5") {situations[sit] <- "s05"}
  if (situations[sit] == "s6") {situations[sit] <- "s06"}
  if (situations[sit] == "s7") {situations[sit] <- "s07"}
  if (situations[sit] == "s8") {situations[sit] <- "s08"}
  if (situations[sit] == "s9") {situations[sit] <- "s09"}
}
df_long$Situation <- situations

# Break out the scales into individual columns, and then reorder
df <- spread(df_long, Judgment, Rating)
# df_10 <-dplyr::select(df_stress, socits_ID, Situation, DV,
# SoPo1, SoPo2, SoPo3, SoPo4, SoPo5,
# Be1, Be2, Be3, Be1, Env1, Env2, Fin1, Med1)

##change the types of the relevant columns

df<-df %>% mutate(across(c("socits_ID","Situation"), as.character))

df<-df %>% mutate(across("dealingwith":"stress", as.numeric)) ##these column names should be checked each time


# Rename the columns for the SAM2 measures
# colnames(df_10) <- c("socits_ID", "Situation", rating_names)

####################################
# Write data to disk

# Write the assessment of flatlining to disk
write.csv(partic_rating_sds, "check_flatlining_results.csv") 

# Write the diagnostic correlations to disk
diag_cor <- round(diag_cor, 3)
write.csv(diag_cor, "check_diagnostic_correlations.csv") 

# Write the correlations to mean ratings to disk
ave_cor <- round(ave_cor, 3)
write.csv(ave_cor, "check_partic_corrs_to_rating_averages.csv")

# Write the summary of checks for problematic participants to disk
write.csv(check_summary, "check_summary.csv")

# Write the data file for analysis
write.csv(df, "@0a-SAM2_ratings.csv", row.names = FALSE)


################################################################
########################code till 848 in 2200_create_situations_correlation 
# Create an empty data frame for the SAM2 means for individual participants
#    to be used later in individual difference analyses.
################################################################
# df_11 is used in other scripts for purposes not needed in this script, but has been kept for consistency.
# df_11 <- df_10

df_SAM2_means <- df %>% group_by(socits_ID) %>% dplyr::select(-Situation)  %>% 
  summarise_all(~ mean(., na.rm = TRUE)) %>% dplyr::select(-socits_ID)

# Write the df_means file to disk
df_SAM2_means <- round(df_SAM2_means, 2)
write.csv(df_SAM2_means, "@0c-SAM2_indiv_means.csv", na="", row.names = FALSE)

# Compute the correlation matrix for the SAM2 individual differences means, and write them to file
cor_indiv_difr_SAM2 <- round(cor(df_SAM2_means,use = "complete.obs"), 2)
write.csv(cor_indiv_difr_SAM2, "RESULTS-indiv_corr_matrix-SAM2_means.csv")
qgraph::qgraph(cor_indiv_difr_SAM2)
qgraph::qgraph(cor_indiv_difr_SAM2, layout = "spring", title = "dealingwith feeldiscon feltgb frequent happensme \n idoit loneliness  loud opinionother stress")
# Compute the correlation matrix for the SAM2 raw data (by situations, not means), and write them to file
cor_SAM2_raw_data <- round(cor(df[,3:(no_ratings+2)],use = "complete.obs"), 2) ##use = "complete.obs" is added to deal with NA's where not all situations are used in all evaluations
write.csv(cor_SAM2_raw_data, "RESULTS-indiv_corr_matrix-SAM2_raw.csv")
qgraph::qgraph(cor_SAM2_raw_data)
qgraph::qgraph(cor_SAM2_raw_data, layout = "spring"
               , title = "dealingwith feeldiscon feltgb frequent happensme \n idoit loneliness  loud opinionother stress")

# Add the SAM2 means to the individual differences file and write this file to disk
df_idm_2 <- bind_cols(df_idm_2, df_SAM2_means) ##Jim: this won't work with the imputed data
write.csv(df_idm_2, "@0c-SAM2_indiv_differences-ALL.csv", na="")


########################################################################
##### is present it factor analysis 
##############################################################

##SECTION: INITIAL_FACTOR_ANALYSIS

# Perform exploratory factor analysis on the SAM2 means (NOT on the raw data here)
# The 3 factors solution appears the strongest.
# F1 contains all 5 SocPol measures and Media [6 measures total]
# F2 contains Behav_FeelGood and Behav_Anxiety, along with Environ_CarbEmis and Environ_NatPres [4 measures total]
#     (generally Behav and Environ, except Behav_Child)
# F3 contains Financial [1 measure]
# Beh_Child is spread out across all 3 factors, especially F2 and F3, most highly on F2 [1 measure]

# For all higher-order solutions, later factors don't capture much, and coherence falls apart

df_SAM2_FA <- df_SAM2_means[,-c(1)]
scree(df_SAM2_FA)

df_fa_1 <- fa(df_SAM2_FA, nfactors = 1, rotate = "varimax", fm = "minres", scores=TRUE)
df_fa_1

df_fa_2 <- fa(df_SAM2_FA, nfactors = 2, rotate = "varimax", fm = "minres", scores=TRUE)
df_fa_2

df_fa_3 <- fa(df_SAM2_FA, nfactors = 3, rotate = "varimax", fm = "minres", scores=TRUE)
df_fa_3

df_fa_4 <- fa(df_SAM2_FA, nfactors = 4, rotate = "varimax", fm = "minres", scores=TRUE)
df_fa_4

df_fa_5 <- fa(df_SAM2_FA, nfactors = 5, rotate = "varimax", fm = "minres", scores=TRUE)
df_fa_5

df_fa_6 <- fa(df_SAM2_means, nfactors = 6, rotate = "varimax", fm = "minres", scores=TRUE)
df_fa_6

df_fa_7 <- fa(df_SAM2_FA, nfactors = 7, rotate = "varimax", fm = "minres", scores=TRUE)
df_fa_7

df_fa_8 <- fa(df_SAM2_FA, nfactors = 8, rotate = "varimax", fm = "minres", scores=TRUE)
df_fa_8


