#########################

##PURPOSE

##Take the raw data, remove any test participants, and also any repeat participants.

##INPUT

##The raw Qualtrics data

##OUTPUT

##A dataframe with all relevant columns.

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0001_code_header.R")

##################################################################################################################

##school 2 time 1

school_id<-2

timepoint<-1

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

#Load in the data
###Options for downloading from qualtrics. 

# Use Numeric values instead of choice text
# recode seen but unanswered questions as -99 
# recode seen but unanswered multi-value fields as 0 

## read in complete qualtrics data
#raw.df  <- read_survey([original file name redacted])

raw_data_file<-paste0(raw_data_loc,"/sch",school_id,"_time_",timepoint,"_raw.csv")

raw.df  <- read_survey(raw_data_file)

##set some null responses to be NA's

raw.df[raw.df == -99] <- NA

##Select some of the obvious individuals to be taken out of the dataset at this point

###Filter out 19 rows of test responses at start of the file
raw.df
raw.df <- raw.df[20:dim(raw.df)[1],]

####Filter those with no last names. 
# These are non-completers
raw.df <- raw.df[!is.na(raw.df$Last_name),]
#Filter false names: invalid responses with no record of consent
raw.df <- raw.df[!raw.df$Last_name=="gobble",]
raw.df <- raw.df[!raw.df$Last_name=="A",]
raw.df <- raw.df[!raw.df$Last_name=="G",]
raw.df$school_year[raw.df$Last_name=="mourinho"]
raw.df <- raw.df[!raw.df$Last_name=="mourinho",]

##create a full name variable
##breakdown in 75 line Error in `n()`:
#! Must only be used inside data-masking verbs like `mutate()`, `filter()`, and
#`group_by()`.
#Run `rlang::last_trace()` to see where the error occurred. as the system was using plyr for mutate i had to change it dplyr to get the code running 
raw.df<-raw.df %>% mutate(full_name=tolower(paste0(First_Name," ",Last_name))) %>% dplyr::mutate(row_id= dplyr::row_number())
library(dplyr)
#Run `rlang::last_trace()` to see where the error occurred.
raw.df<-raw.df %>% mutate(full_name=tolower(paste0(First_Name," ",Last_name))) %>% mutate(row_id=1:n())

##and then create a dataframe to help remove duplicates

dup_check_df<-raw.df %>% select("row_id", "full_name", "school_year", "Duration (in seconds)") %>% group_by(full_name) %>% 
  dplyr::mutate(count=1:n()) %>% dplyr::mutate(max_count=max(count)) %>% filter(max_count>1)

##remove the duplicates in the data using the duration

rows_to_remove<-c(458, 400, 274, 436, 269, 267, 348, 373, 168, 375, 162, 256, 433, 371, 270, 273, 272, 409, 411, 434)

raw.df<-raw.df %>% filter(!row_id %in% rows_to_remove)

##get rid of the variables we don't need

trim.df <- raw.df[, -which(names(raw.df) %in% c("StartDate","EndDate","Status","IPAddress",             
                                                "Progress",  "Finished", "RecordedDate", 
                                                "RecipientLastName", "RecipientFirstName", "RecipientEmail",
                                                "ExternalReference", "LocationLatitude", "LocationLongitude",
                                                "DistributionChannel", "UserLanguage", "Consent", "Login_provided",
                                                "First_Name", "Last_name",
                                                "DOB#1_1","DOB#2_1","DOB#3_1"))]

##save this back for future use

trim.df$school_id<-school_id
trim.df$timepoint<-timepoint

trim_data_file<-paste0(raw_data_loc,"/1010_sch",school_id,"_time_",timepoint,"_all_raw.csv")

write.csv(trim.df, trim_data_file, row.names = F)

##and take out all the names for assigning socits IDs later

all_participants_sch_tp<-data.frame(full_name=trim.df$full_name)

all_participants<-all_participants_sch_tp

###########################################################################################################

##school 3 time 1

school_id<-3

timepoint<-1

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

#Load in the data
###Options for downloading from qualtrics. 

# Use Numeric values instead of choice text
# recode seen but unanswered questions as -99 
# recode seen but unanswered multi-value fields as 0 

## read in complete qualtrics data
#raw.df  <- read_survey([Original file name redacted])

raw_data_file<-paste0(raw_data_loc,"/sch",school_id,"_time_",timepoint,"_raw_wide.csv")

raw.df  <- read_survey(raw_data_file)

##set some null responses to be NA's

raw.df[raw.df == -99] <- NA

raw.df <- raw.df[!is.na(raw.df$Last_name),]

##Select some of the obvious individuals to be taken out of the dataset at this point

###Filter out rows of test responses at start of the file

raw.df <- raw.df[16:dim(raw.df)[1],]

####Filter those with no last names. 
# These are non-completers

#Filter false names: invalid responses with no record of consent
raw.df <- raw.df[!(raw.df$Last_name %in% c("Last name", "2s2", "e", ".")), ]

##create a full name variable

raw.df<-raw.df %>% mutate(full_name=tolower(paste0(First_Name," ",Last_name))) %>% dplyr::mutate(row_id=1:n())

##and then create a dataframe to help remove duplicates

dup_check_df<-raw.df %>% select("row_id", "full_name", "school_year", "Duration (in seconds)") %>% group_by(full_name) %>% 
  dplyr::mutate(count=1:n()) %>% dplyr::mutate(max_count=max(count)) %>% filter(max_count>1)

##remove the duplicates in the data using the duration

rows_to_remove<-c(378, 379, 393, 319, 392, 394, 383, 178)

raw.df<-raw.df %>% filter(!row_id %in% rows_to_remove)

##get rid of the variables we don't need

trim.df <- raw.df[, -which(names(raw.df) %in% c("StartDate","EndDate","Status","IPAddress",             
                                                "Progress",  "Finished", "RecordedDate", 
                                                "RecipientLastName", "RecipientFirstName", "RecipientEmail",
                                                "ExternalReference", "LocationLatitude", "LocationLongitude",
                                                "DistributionChannel", "UserLanguage", "Consent", "Login_provided",
                                                "First_Name", "Last_name",
                                                "DOB#1_1","DOB#2_1","DOB#3_1"))]

##save this back for future use

trim.df$school_id<-school_id
trim.df$timepoint<-timepoint

trim_data_file<-paste0(raw_data_loc,"/1010_sch",school_id,"_time_",timepoint,"_all_raw.csv")

write.csv(trim.df, trim_data_file, row.names = F)

##and take out all the names for assigning socits IDs later

all_participants_sch_tp<-data.frame(full_name=trim.df$full_name)

all_participants<-rbind(all_participants, all_participants_sch_tp)

###########################################################################################################

##school 3 time 2

school_id<-3

timepoint<-2

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

#Load in the data
###Options for downloading from qualtrics. 

# Use Numeric values instead of choice text
# recode seen but unanswered questions as -99 
# recode seen but unanswered multi-value fields as 0 

## read in complete qualtrics data
#raw.df  <- read_survey([File name redacted])

raw_data_file<-paste0(raw_data_loc,"/sch",school_id,"_time_",timepoint,"_all_raw_wide.csv")

raw.df  <- read_survey(raw_data_file)

##set some null responses to be NA's

raw.df[raw.df == -99] <- NA

raw.df <- raw.df[!is.na(raw.df$Last_name),]

##Select some of the obvious individuals to be taken out of the dataset at this point

###Filter out test responses at start of the file

raw.df <- raw.df[7:dim(raw.df)[1],]

####Filter those with no last names. 
# These are non-completers

#Filter false names: invalid responses with no record of consent
raw.df <- raw.df[!(raw.df$Last_name %in% c("No", "tbntjnmkq2prol")), ]

##create a full name variable

raw.df<-raw.df %>% mutate(full_name=tolower(paste0(First_Name," ",Last_name))) %>% dplyr::mutate(row_id=1:n())

##and then create a dataframe to help remove duplicates

dup_check_df<-raw.df %>% select("row_id", "full_name", "school_year", "Duration (in seconds)") %>% group_by(full_name) %>% 
  dplyr::mutate(count=1:n()) %>% mutate(max_count=max(count)) %>% filter(max_count>1)

##remove the duplicates in the data using the duration

rows_to_remove<-c(102, 139, 140, 148, 177, 131, 134)

raw.df<-raw.df %>% filter(!row_id %in% rows_to_remove)

##get rid of the variables we don't need

trim.df <- raw.df[, -which(names(raw.df) %in% c("StartDate","EndDate","Status","IPAddress",             
                                                "Progress",  "Finished", "RecordedDate", 
                                                "RecipientLastName", "RecipientFirstName", "RecipientEmail",
                                                "ExternalReference", "LocationLatitude", "LocationLongitude",
                                                "DistributionChannel", "UserLanguage", "Consent", "Login_provided",
                                                "First_Name", "Last_name",
                                                "DOB#1_1","DOB#2_1","DOB#3_1"))]

##save this back for future use

trim.df$school_id<-school_id
trim.df$timepoint<-timepoint

trim_data_file<-paste0(raw_data_loc,"/1010_sch",school_id,"_time_",timepoint,"_all_raw.csv")

write.csv(trim.df, trim_data_file, row.names = F)

##and take out all the names for assigning socits IDs later

all_participants_sch_tp<-data.frame(full_name=trim.df$full_name)

all_participants<-rbind(all_participants, all_participants_sch_tp)

###########################################################################################################

##school 3 time 2

school_id<-3

timepoint<-3

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

#Load in the data
###Options for downloading from qualtrics. 

# Use Numeric values instead of choice text
# recode seen but unanswered questions as -99 
# recode seen but unanswered multi-value fields as 0 

## read in complete qualtrics data
#raw.df  <- read_survey(dir()[redacted])

raw_data_file<-paste0(raw_data_loc,"/sch",school_id,"_time_",timepoint,"_raw.csv")

raw.df  <- read_survey(raw_data_file)

##set some null responses to be NA's

raw.df[raw.df == -99] <- NA

raw.df <- raw.df[!is.na(raw.df$Last_name),]

##Select some of the obvious individuals to be taken out of the dataset at this point

###Filter out test responses at start of the file

raw.df <- raw.df[4:dim(raw.df)[1],]

####Filter those with no last names. 
# These are non-completers

#Filter false names: invalid responses with no record of consent

raw.df <- raw.df[!(raw.df$Last_name %in% c("No")), ]

##create a full name variable

raw.df<-raw.df %>% mutate(full_name=tolower(paste0(First_Name," ",Last_name))) %>% dplyr::mutate(row_id=1:n())

##and then create a dataframe to help remove duplicates

dup_check_df<-raw.df %>% select("row_id", "full_name", "school_year", "Duration (in seconds)") %>% group_by(full_name) %>% 
  dplyr::mutate(count=1:n()) %>% mutate(max_count=max(count)) %>% filter(max_count>1)

##remove the duplicates in the data using the duration

rows_to_remove<-c(30)

raw.df<-raw.df %>% filter(!row_id %in% rows_to_remove)

##get rid of the variables we don't need

trim.df <- raw.df[, -which(names(raw.df) %in% c("StartDate","EndDate","Status","IPAddress",             
                                                "Progress",  "Finished", "RecordedDate", 
                                                "RecipientLastName", "RecipientFirstName", "RecipientEmail",
                                                "ExternalReference", "LocationLatitude", "LocationLongitude",
                                                "DistributionChannel", "UserLanguage", "Consent", "Login_provided",
                                                "First_Name", "Last_name",
                                                "DOB#1_1","DOB#2_1","DOB#3_1"))]

##save this back for future use

trim.df$school_id<-school_id
trim.df$timepoint<-timepoint

trim_data_file<-paste0(raw_data_loc,"/1010_sch",school_id,"_time_",timepoint,"_all_raw.csv")

write.csv(trim.df, trim_data_file, row.names = F)

##and take out all the names for assigning socits IDs later

all_participants_sch_tp<-data.frame(full_name=trim.df$full_name)

all_participants<-rbind(all_participants, all_participants_sch_tp)

#####################################################################################################

##assign socits IDs to all participants

unique_participants<-unique(all_participants)

unique_participants<-unique_participants %>% arrange(full_name) %>% dplyr::mutate(socits_ID=1:n())

IDs_data_file<-paste0(raw_data_loc,"/1010_all_socits_IDs.csv")

write.csv(unique_participants, IDs_data_file, row.names = F)












