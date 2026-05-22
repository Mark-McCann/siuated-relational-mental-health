#########################

##PURPOSE

##Take the processed raw data, add a socits ID and split the data into survey, network and qual responses

##INPUT

##The raw data frames

##OUTPUT

##Four dataframes with all relevant columns: survey, networks qual responses and survey feedback for all times and schools

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0001_code_header.R")

##################################################################################################################

##load in the socits IDs

IDs_data_file<-paste0(raw_data_loc,"/1010_all_socits_IDs.csv")

unique_participants<-read.csv(IDs_data_file)

##define the columns where we need to reverse the scales

cols_to_reverse <- c("Perceived_Stress_2", "Perceived_Stress_4", "Perceived_Stress_6", "Stigma_scale_2", "Stigma_scale_4")

##################################################################################################################

##school 2 time 1

school_id<-2

timepoint<-1

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

#Load in the data

trim_data_file<-paste0(raw_data_loc,"/1010_sch",school_id,"_time_",timepoint,"_all_raw.csv")

trim.df  <- read.csv(trim_data_file)

##add the socits ID

trim.df<-merge(trim.df, unique_participants, by="full_name")

##take out any remaining NAs in the participants

trim.df<-trim.df %>% filter(!is.na(socits_ID))

##double check if we have any replicated socits IDs

dup_check_df<-trim.df %>% select("row_id", "socits_ID") %>% group_by(socits_ID) %>% 
  dplyr::mutate(count=1:n()) %>% mutate(max_count=max(count)) %>% filter(max_count>1)

rows_to_remove<-c(407)

trim.df<-trim.df %>% filter(!row_id %in% rows_to_remove)

##remove the unnecessary columns

trim.df<-trim.df %>% select(-c("Duration..in.seconds.", "ResponseId", "row_id"))

########

##now separate out the different bits of the data

##situational responses

rating_names<-school_time_info$rating_names

situations.df <- trim.df %>% dplyr::select("socits_ID", grep(paste(rating_names$Measure,collapse = "_s|"), names(trim.df)))

## First, write the file to long version, with all the condition names in a single column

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
  # if (situations[sit] == "s7Sch3") {situations[sit] <- "s07Sch3"} ##these are included to ensure our schools were more anonymous
  if (situations[sit] == "s12SchD") {situations[sit] <- "s12Sch2"}
}
df_long$Situation <- situations

df_long<-df_long %>% mutate(full_situation=paste0(Judgment,".",Situation)) ##I have changed this from an underscore
##in order to distinctly differentiate the situational measures from the unsituational ones 

df_long$Situation<-NULL
df_long$Judgment<-NULL

# Break out the scales into individual columns, and then reorder

df_updated_situations <- spread(df_long, full_situation, Rating)

##now select all the network bits
network_names.df<-trim.df %>% select("socits_ID", "full_name", "school_year", 
                                     grep("Friends_", names(trim.df)), grep("Not_", names(trim.df)), 
                                grep("Whoelse_", names(trim.df)))

network_info.df <- trim.df %>%
  select(socits_ID, matches("Who_"), matches("Network_"), matches("Other_"), matches("Whoelse_V"))


network_names.df<-network_names.df %>% select(-grep("_why", names(network_names.df)))

##form a single variable for each network name

##first for the friends

friend_names.df<-network_names.df %>% select(-grep("neg", names(network_names.df)))

friend_names_long.df<-friend_names.df %>% gather(key="item", value="name", !c("socits_ID", "full_name", "school_year"))

friend_names_long.df<-separate(friend_names_long.df, "item", c("net", "namegen", "friend", "name_part"), sep="_")

friend_names_first_last.df<-friend_names_long.df %>% spread(key="name_part", value="name") %>% 
  mutate(full_net_name=paste0(`1`," ",`2`)) %>% mutate(full_net_name=na_if(full_net_name, "NA NA")) %>% 
  mutate(item=paste0(net,"_",namegen,"_",friend)) %>% select("socits_ID", "full_name", "school_year", "item", "full_net_name")

dislike_names.df<-network_names.df %>% select("socits_ID", "full_name", "school_year", grep("neg", names(network_names.df)))

dislike_names_long.df<-dislike_names.df %>% gather(key="item", value="name", !c("socits_ID", "full_name", "school_year"))

dislike_names_long.df<-separate(dislike_names_long.df, "item", c("net", "namegen", "neg", "friend", "name_part"), sep="_")

dislike_names_first_last.df<-dislike_names_long.df %>% spread(key="name_part", value="name") %>% 
  mutate(full_net_name=paste0(`1`," ",`2`)) %>% mutate(full_net_name=na_if(full_net_name, "NA NA")) %>% 
  mutate(item=paste0(net,"_",namegen,"_",neg,"_",friend)) %>% select("socits_ID", "full_name", "school_year", "item", "full_net_name")

##now put all this together for an array of full names

network_names_long.df<-rbind(friend_names_first_last.df, dislike_names_first_last.df)

network_names.df<-network_names_long.df %>% spread(key="item", value="full_net_name")

##and the network info

network_info.df<-trim.df %>% select("socits_ID", "school_year", grep("_inyear", names(trim.df)), 
                                    grep("_emo_", names(trim.df)), grep("neg_why", names(trim.df)))

##and the feedback

feedback.df<-trim.df %>% select("socits_ID", grep("Feedback_", names(trim.df)))

##and any qualitative responses that should be removed

qual.df<-trim.df %>% select("socits_ID", "Disability_info", "Ethnicity_other")

##########

##remove all the sensitive data from the main data frame

unsituated_df<-trim.df %>% select(-c("full_name", "Disability_info", "Ethnicity_other", grep("net_", names(trim.df)), grep("Feedback_", names(trim.df)), grep(paste(rating_names$Measure,collapse = "_s|"), names(trim.df))))

####Create autism variable

unsituated_df$asd <- 2
unsituated_df$asd[is.na(unsituated_df$Disability)] <- NA
unsituated_df$asd[grepl("auti",unsituated_df$Disability_info)]  <- 1
unsituated_df$asd[grepl("Auti",unsituated_df$Disability_info)]  <- 1
unsituated_df$asd[grepl("AUSTI",unsituated_df$Disability_info)] <- 1

##and add the situations back in

survey.df<-merge(df_updated_situations, unsituated_df)

##save this one as a numeric version for later imputation

survey_numeric.df<-merge(df_updated_situations, unsituated_df)

##and now update the scales (reverse coding etc.)

survey.df<-reverse_code(survey.df, cols_to_reverse)

survey.df <- data.frame(lapply(list(survey.df), create_composite_variable))

survey.df<-Update_Factors(survey.df)

#####

##and now save them all

anon_survey_file<-paste0(school_time_info$dataframe_loc,"/1110_anon_no_networks_sch_",school_id,"_time_",timepoint,".csv")

write.csv(survey.df, anon_survey_file, row.names = F)

anon_numeric_survey_file<-paste0(school_time_info$dataframe_loc,"/1110_anon_numeric_no_networks_sch_",school_id,"_time_",timepoint,".csv")

write.csv(survey_numeric.df, anon_numeric_survey_file, row.names = F)

networks_file<-paste0(raw_data_loc,"/1110_network_names_sch_",school_id,"_time_",timepoint,".csv")

write.csv(network_names.df, networks_file, row.names = F)

network_info_file<-paste0(raw_data_loc,"/1110_network_info_sch_",school_id,"_time_",timepoint,".csv")

write.csv(network_info.df, network_info_file, row.names = F)

feedback_file<-paste0(raw_data_loc,"/1110_survey_feedback_sch_",school_id,"_time_",timepoint,".csv")

write.csv(feedback.df, feedback_file, row.names = F)

qual_file<-paste0(raw_data_loc,"/1110_qual_responses_sch_",school_id,"_time_",timepoint,".csv")

write.csv(qual.df, qual_file, row.names = F)


###########################################################################################################

##school 3 time 1

school_id<-3

timepoint<-1

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

#Load in the data

trim_data_file<-paste0(raw_data_loc,"/1010_sch",school_id,"_time_",timepoint,"_all_raw.csv")

trim.df  <- read.csv(trim_data_file)

##add the socits ID

trim.df<-merge(trim.df, unique_participants, by="full_name")

##take out any remaining NAs in the participants

trim.df<-trim.df %>% filter(!is.na(socits_ID))

##double check if we have any replicated socits IDs

dup_check_df<-trim.df %>% select("row_id", "school_year", "Duration..in.seconds.", "socits_ID") %>% group_by(socits_ID) %>% 
  dplyr::mutate(count=1:n()) %>% mutate(max_count=max(count)) %>% filter(max_count>1)

max_id<-max(unique_participants$socits_ID, na.rm = T)

trim.df[236, "socits_ID"]<-max_id+1

max_id<-max_id+1

##remove the unnecessary columns

trim.df<-trim.df %>% select(-c("Duration..in.seconds.", "ResponseId", "row_id"))

########

##now separate out the different bits of the data

##situational responses

rating_names<-school_time_info$rating_names

situations.df <- trim.df %>% dplyr::select("socits_ID", grep(paste(rating_names$Measure,collapse = "_s|"), names(trim.df)))

## First, write the file to long version, with all the condition names in a single column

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
  if (situations[sit] == "s7Sch3") {situations[sit] <- "s07Sch3"} ##these are included to ensure our schools were more anonymous
  # if (situations[sit] == "s12SchD") {situations[sit] <- "s12Sch2"}
}
df_long$Situation <- situations

df_long<-df_long %>% mutate(full_situation=paste0(Judgment,".",Situation)) ##: I have changed this from an underscore
##in order to distinctly differentiate the situational measures from the unsituational ones 

df_long$Situation<-NULL
df_long$Judgment<-NULL

# Break out the scales into individual columns, and then reorder

df_updated_situations <- spread(df_long, full_situation, Rating)

##now select all the network bits

network_names.df<-trim.df %>% select("socits_ID", "full_name", "school_year", 
                                     grep("Friends_", names(trim.df)), grep("Not_", names(trim.df)), 
                                grep("Whoelse_", names(trim.df)))

network_info.df<-trim.df %>% select("socits_ID", grep("Who_", names(trim.df)), 
                                grep("Network_", names(trim.df)), grep("Other_", names(trim.df)))


##and the feedback

feedback.df<-trim.df %>% select("socits_ID", grep("Feedback_", names(trim.df)))

##and any qualitative responses that should be removed

qual.df<-trim.df %>% select("socits_ID", "Disability_info", "Ethnicity_other")

##########

##remove all the sensitive data from the main data frame

unsituated_df<-trim.df %>% select(-c("full_name", "Disability_info", "Ethnicity_other", grep("Friends_", names(trim.df)), grep("Not_", names(trim.df)), 
                                     grep("Whoelse_", names(trim.df)), grep("Feedback_", names(trim.df)), 
                                     grep(paste(rating_names$Measure,collapse = "_s|"), names(trim.df)), 
                                     grep("Who_", names(trim.df)), 
                                     grep("Network_", names(trim.df)), grep("Other_", names(trim.df))))

####Create autism variable

unsituated_df$asd <- 2
unsituated_df$asd[is.na(unsituated_df$Disability)] <- NA
unsituated_df$asd[grepl("auti",unsituated_df$Disability_info)]  <- 1
unsituated_df$asd[grepl("Auti",unsituated_df$Disability_info)]  <- 1
unsituated_df$asd[grepl("AUSTI",unsituated_df$Disability_info)] <- 1

##and add the situations back in

survey.df<-merge(df_updated_situations, unsituated_df)

##save this one as a numeric version for later imputation

survey_numeric.df<-merge(df_updated_situations, unsituated_df)

##and now update the scales (reverse coding etc.)

survey.df<-reverse_code(survey.df, cols_to_reverse)

survey.df <- data.frame(lapply(list(survey.df), create_composite_variable))

survey.df<-Update_Factors(survey.df)

#####

##and now save them all

anon_survey_file<-paste0(school_time_info$dataframe_loc,"/1110_anon_no_networks_sch_",school_id,"_time_",timepoint,".csv")

write.csv(survey.df, anon_survey_file, row.names = F)

anon_numeric_survey_file<-paste0(school_time_info$dataframe_loc,"/1110_anon_numeric_no_networks_sch_",school_id,"_time_",timepoint,".csv")

write.csv(survey_numeric.df, anon_numeric_survey_file, row.names = F)

networks_file<-paste0(raw_data_loc,"/1110_network_names_sch_",school_id,"_time_",timepoint,".csv")

write.csv(network_names.df, networks_file, row.names = F)

network_info_file<-paste0(raw_data_loc,"/1110_network_info_sch_",school_id,"_time_",timepoint,".csv")

write.csv(network_info.df, network_info_file, row.names = F)

feedback_file<-paste0(raw_data_loc,"/1110_survey_feedback_sch_",school_id,"_time_",timepoint,".csv")

write.csv(feedback.df, feedback_file, row.names = F)

qual_file<-paste0(raw_data_loc,"/1110_qual_responses_sch_",school_id,"_time_",timepoint,".csv")

write.csv(qual.df, qual_file, row.names = F)


###########################################################################################################

##school 3 time 2

school_id<-3

timepoint<-2

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

#Load in the data

trim_data_file<-paste0(raw_data_loc,"/1010_sch",school_id,"_time_",timepoint,"_all_raw.csv")

trim.df  <- read.csv(trim_data_file)

##add the socits ID

trim.df<-merge(trim.df, unique_participants, by="full_name")

##take out any remaining NAs in the participants

trim.df<-trim.df %>% filter(!is.na(socits_ID))

##double check if we have any replicated socits IDs

dup_check_df<-trim.df %>% select("row_id", "school_year", "Duration..in.seconds.", "socits_ID") %>% group_by(socits_ID) %>% 
  dplyr::mutate(count=1:n()) %>% mutate(max_count=max(count)) %>% filter(max_count>1)

rows_to_remove<-c(187)

trim.df<-trim.df %>% filter(!row_id %in% rows_to_remove)

##remove the unnecessary columns

trim.df<-trim.df %>% select(-c("Duration..in.seconds.", "ResponseId", "row_id"))

########

##now separate out the different bits of the data

##situational responses

rating_names<-school_time_info$rating_names

situations.df <- trim.df %>% dplyr::select("socits_ID", grep(paste(rating_names$Measure,collapse = "_s|"), names(trim.df)))

## First, write the file to long version, with all the condition names in a single column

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
  if (situations[sit] == "s7Sch3") {situations[sit] <- "s07Sch3"} ##these are included to ensure our schools were more anonymous
  # if (situations[sit] == "s12SchD") {situations[sit] <- "s12Sch2"}
}
df_long$Situation <- situations

df_long<-df_long %>% mutate(full_situation=paste0(Judgment,".",Situation)) ##: I have changed this from an underscore
##in order to distinctly differentiate the situational measures from the unsituational ones 

df_long$Situation<-NULL
df_long$Judgment<-NULL

# Break out the scales into individual columns, and then reorder

df_updated_situations <- spread(df_long, full_situation, Rating)

##now select all the network bits

network_names.df<-trim.df %>% select("socits_ID", "full_name", "school_year", 
                                     grep("Friends_", names(trim.df)), grep("Not_", names(trim.df)), 
                                     grep("Whoelse_", names(trim.df)))

network_names.df<-network_names.df %>% select(-grep("Whoelse_V", names(network_names.df)))
  

network_info.df <- trim.df %>%
  select(
    socits_ID,
    matches("^Who_"),
    matches("^Network_"),
    matches("^Other_"),
    matches("^Whoelse_V")
  )

network_info.df$Feedback_other_qs<-NULL

##and the feedback

feedback.df<-trim.df %>% select("socits_ID", grep("Feedback_", names(trim.df)))

##and any qualitative responses that should be removed

qual.df<-trim.df %>% select("socits_ID", "Disability_info", "Ethnicity_other", "qualinput", grep("Person", names(trim.df)))

##########

##remove all the sensitive data from the main data frame

unsituated_df<-trim.df %>% select(-c("full_name", "Disability_info", "Ethnicity_other", "qualinput", 
                                     grep("Friends_", names(trim.df)), grep("Not_", names(trim.df)), grep("Whoelse_", names(trim.df)), 
                                     grep("Feedback_", names(trim.df)), grep("Person", names(trim.df)), 
                                     grep(paste(rating_names$Measure,collapse = "_s|"), names(trim.df)),
                                     grep("Who_", names(trim.df)), grep("Network_", names(trim.df)), 
                                     grep("Other_", names(trim.df))))

####Create autism variable

unsituated_df$asd <- 2
unsituated_df$asd[is.na(unsituated_df$Disability)] <- NA
unsituated_df$asd[grepl("auti",unsituated_df$Disability_info)]  <- 1
unsituated_df$asd[grepl("Auti",unsituated_df$Disability_info)]  <- 1
unsituated_df$asd[grepl("AUSTI",unsituated_df$Disability_info)] <- 1

##and add the situations back in

survey.df<-merge(df_updated_situations, unsituated_df)

##save this one as a numeric version for later imputation

survey_numeric.df<-merge(df_updated_situations, unsituated_df)

##and now update the scales (reverse coding etc.)

survey.df<-reverse_code(survey.df, cols_to_reverse)

survey.df <- data.frame(lapply(list(survey.df), create_composite_variable))

survey.df<-Update_Factors(survey.df)

#####

##and now save them all

anon_survey_file<-paste0(school_time_info$dataframe_loc,"/1110_anon_no_networks_sch_",school_id,"_time_",timepoint,".csv")

write.csv(survey.df, anon_survey_file, row.names = F)

anon_numeric_survey_file<-paste0(school_time_info$dataframe_loc,"/1110_anon_numeric_no_networks_sch_",school_id,"_time_",timepoint,".csv")

write.csv(survey_numeric.df, anon_numeric_survey_file, row.names = F)

networks_file<-paste0(raw_data_loc,"/1110_network_names_sch_",school_id,"_time_",timepoint,".csv")

write.csv(network_names.df, networks_file, row.names = F)

network_info_file<-paste0(raw_data_loc,"/1110_network_info_sch_",school_id,"_time_",timepoint,".csv")

write.csv(network_info.df, network_info_file, row.names = F)

feedback_file<-paste0(raw_data_loc,"/1110_survey_feedback_sch_",school_id,"_time_",timepoint,".csv")

write.csv(feedback.df, feedback_file, row.names = F)

qual_file<-paste0(raw_data_loc,"/1110_qual_responses_sch_",school_id,"_time_",timepoint,".csv")

write.csv(qual.df, qual_file, row.names = F)


###########################################################################################################

##school 3 time 3

school_id<-3

timepoint<-3

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

#Load in the data

trim_data_file<-paste0(raw_data_loc,"/1010_sch",school_id,"_time_",timepoint,"_all_raw.csv")

trim.df  <- read.csv(trim_data_file)

##add the socits ID

trim.df<-merge(trim.df, unique_participants, by="full_name")

##take out any remaining NAs in the participants

trim.df<-trim.df %>% filter(!is.na(socits_ID))

##double check if we have any replicated socits IDs

dup_check_df<-trim.df %>% select("row_id", "school_year", "Duration..in.seconds.", "socits_ID") %>% group_by(socits_ID) %>% 
  dplyr::mutate(count=1:n()) %>% mutate(max_count=max(count)) %>% filter(max_count>1)


##remove the unnecessary columns

trim.df<-trim.df %>% select(-c("Duration..in.seconds.", "ResponseId", "row_id"))

########

##now separate out the different bits of the data

##situational responses

rating_names<-school_time_info$rating_names

situations.df <- trim.df %>% dplyr::select("socits_ID", grep(paste(rating_names$Measure,collapse = "_s|"), names(trim.df)))

## First, write the file to long version, with all the condition names in a single column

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
  if (situations[sit] == "s7Sch3") {situations[sit] <- "s07Sch3"} ##these are included to ensure our schools were more anonymous
  # if (situations[sit] == "s12SchD") {situations[sit] <- "s12Sch2"}
}
df_long$Situation <- situations

df_long<-df_long %>% mutate(full_situation=paste0(Judgment,".",Situation)) ##: I have changed this from an underscore
##in order to distinctly differentiate the situational measures from the unsituational ones 

df_long$Situation<-NULL
df_long$Judgment<-NULL

# Break out the scales into individual columns, and then reorder

df_updated_situations <- spread(df_long, full_situation, Rating)

##now select all the network bits

network_names.df<-trim.df %>% select("socits_ID", "full_name", "school_year", 
                                     grep("Friends_", names(trim.df)), grep("Not_", names(trim.df)), 
                                     grep("Whoelse_", names(trim.df)))

network_names.df<-network_names.df %>% select(-grep("Whoelse_V", names(network_names.df)))


network_info.df <- trim.df %>%
  select(
    socits_ID,
    matches("^Who_"),
    matches("^Network_"),
    matches("^Other_"),
    matches("^Whoelse_V")
  )


network_info.df$Feedback_other_qs<-NULL

##and the feedback

feedback.df<-trim.df %>% select("socits_ID", grep("Feedback_", names(trim.df)))

##and any qualitative responses that should be removed

qual.df<-trim.df %>% select("socits_ID", "Disability_info", "Ethnicity_other", grep("Person", names(trim.df)))

##########

##remove all the sensitive data from the main data frame

unsituated_df<-trim.df %>% select(-c("full_name", "Disability_info", "Ethnicity_other", grep("Friends_", names(trim.df)), 
                                     grep("Not_", names(trim.df)), grep("Whoelse_", names(trim.df)), 
                                     grep("Feedback_", names(trim.df)), grep("Person", names(trim.df)), 
                                     grep(paste(rating_names$Measure,collapse = "_s|"), names(trim.df)),
                                     grep("Who_", names(trim.df)), grep("Network_", names(trim.df)), grep("Other_", names(trim.df))))

####Create autism variable

unsituated_df$asd <- 2
unsituated_df$asd[is.na(unsituated_df$Disability)] <- NA
unsituated_df$asd[grepl("auti",unsituated_df$Disability_info)]  <- 1
unsituated_df$asd[grepl("Auti",unsituated_df$Disability_info)]  <- 1
unsituated_df$asd[grepl("AUSTI",unsituated_df$Disability_info)] <- 1

##and add the situations back in

survey.df<-merge(df_updated_situations, unsituated_df)

##save this one as a numeric version for later imputation

survey_numeric.df<-merge(df_updated_situations, unsituated_df)

##and now update the scales (reverse coding etc.)

survey.df<-reverse_code(survey.df, cols_to_reverse)

survey.df <- data.frame(lapply(list(survey.df), create_composite_variable))

survey.df<-Update_Factors(survey.df)

#####

##and now save them all

anon_survey_file<-paste0(school_time_info$dataframe_loc,"/1110_anon_no_networks_sch_",school_id,"_time_",timepoint,".csv")

write.csv(survey.df, anon_survey_file, row.names = F)

anon_numeric_survey_file<-paste0(school_time_info$dataframe_loc,"/1110_anon_numeric_no_networks_sch_",school_id,"_time_",timepoint,".csv")

write.csv(survey_numeric.df, anon_numeric_survey_file, row.names = F)

networks_file<-paste0(raw_data_loc,"/1110_network_names_sch_",school_id,"_time_",timepoint,".csv")

write.csv(network_names.df, networks_file, row.names = F)

network_info_file<-paste0(raw_data_loc,"/1110_network_info_sch_",school_id,"_time_",timepoint,".csv")

write.csv(network_info.df, network_info_file, row.names = F)

feedback_file<-paste0(raw_data_loc,"/1110_survey_feedback_sch_",school_id,"_time_",timepoint,".csv")

write.csv(feedback.df, feedback_file, row.names = F)

qual_file<-paste0(raw_data_loc,"/1110_qual_responses_sch_",school_id,"_time_",timepoint,".csv")

write.csv(qual.df, qual_file, row.names = F)














