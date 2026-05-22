#########################

##REQUIRED SCRIPTS TO BE RUN

##All scripts smaller than 1400 if only using raw
##1450 needs to be run for imputed data

##PURPOSE

##Take the anonymised raw and imputed data and generate the composite variables for any scales of interest
##across two timepoints.  
##We then also update the factors of any unsituated responses to give them text labels.

##INPUT

##The anonymised raw and imputed data frames

##OUTPUT

##The anonymised raw and imputed data frames with the additional composite variables and updated unsituated scale factors

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

# Imputed data files

imp1 <- read.csv(paste0(dataframe_loc,"/1450_SOCITS_school_",school_id,"_timepoint_1_2_imp_1.csv"))  
imp2 <- read.csv(paste0(dataframe_loc,"/1450_SOCITS_school_",school_id,"_timepoint_1_2_imp_2.csv"))
imp3 <- read.csv(paste0(dataframe_loc,"/1450_SOCITS_school_",school_id,"_timepoint_1_2_imp_3.csv"))

###above aren't working. 1550 saves these

imp1 <- read.csv(paste0(school_time_info$dataframe_loc,"/1450_SOCITS_school_",school_id,"_imp_1.csv"))
imp2 <- read.csv(paste0(school_time_info$dataframe_loc,"/1450_SOCITS_school_",school_id,"_imp_2.csv"))
imp3 <- read.csv(paste0(school_time_info$dataframe_loc,"/1450_SOCITS_school_",school_id,"_imp_3.csv"))
##But these all appear as character rather than integer below
############################################


#checks
colnames (imp1)
colnames (imp2)
colnames (imp3)
class (imp1$Stigma_scale_1_time_1) # integer
class (imp1$UCLA_loneliness_1_time_1) #integer
class (imp1$GAD2_1_time_1)#integer
class (imp1$PHQ2_1_time_1) #integer
class (imp1$SCI12a_time_1) #integer
class (imp1$Perceived_Stress_1_time_1) #integer
class (imp1$Eustress_Scale_1_time_1) #integer
class (imp1$Fam_Aff_Bath_time_1) #integer

print(head(imp1$Stigma_scale_2_time_1))

# Function to reverse code specific variables
reverse_code <- function(data, cols) {
  reversed_mapping <- c("1" = "5", "2" = "4", "3" = "3", "4" = "2", "5" = "1")
  for (col in cols) {
    data[[col]] <- as.integer(reversed_mapping[data[[col]]])
  }
  return(data)
}

# Reverse code the relevant variables in each imputed dataset
base_cols_to_reverse <- c("Perceived_Stress_2", "Perceived_Stress_4", "Perceived_Stress_6", "Stigma_scale_2", "Stigma_scale_4")

cols_to_reverse<-c(paste0(base_cols_to_reverse, "_time_1"), paste0(base_cols_to_reverse, "_time_2"))

imp1 <- reverse_code(imp1, cols_to_reverse)
imp2 <- reverse_code(imp2, cols_to_reverse)
imp3 <- reverse_code(imp3, cols_to_reverse)

head(imp1$Stigma_scale_2_time_1)


# Function to create composite variables for imputed datasets

create_composite_variable_time_1 <- function(data) {
  #### Create Stigma_total variable###
  data$Stigma_total_time_1 <- rowSums(data[, c("Stigma_scale_1_time_1", "Stigma_scale_2_time_1", "Stigma_scale_3_time_1", 
                                        "Stigma_scale_4_time_1", "Stigma_scale_5_time_1", "Stigma_scale_6_time_1")])
  
  
  #### Loneliness_total ####
  data$Loneliness_total_time_1 <- rowSums(data[, c("UCLA_loneliness_1_time_1", "UCLA_loneliness_2_time_1", "UCLA_loneliness_3_time_1", 
                                            "UCLA_loneliness_4_time_1")])
  #### GAD total ####
  data$generalised_anxiety_Total_time_1 <- rowSums(data[, c("GAD2_1_time_1", "GAD2_2_time_1")])
  #### PHQ total ####
  data$depression_Total_time_1 <- rowSums (data[, c("PHQ2_1_time_1", "PHQ2_2_time_1")])
  
  # SCI12 / sleep total
  data$sleep_12_total_time_1 <- rowSums (data[, c("SCI12a_time_1", "SCI12b_time_1")])
  
  ##General wellbeing total
  
  data$general_mental_health_time_1<-rowSums (data[, c("generalised_anxiety_Total_time_1", "depression_Total_time_1", 
                                                "sleep_12_total_time_1")])
  
  #### Perceived Stress Scale ####
  data$Perceived_Stress_Total_time_1 <- rowSums(data [, c("Perceived_Stress_1_time_1", "Perceived_Stress_2_time_1", "Perceived_Stress_3_time_1",
                                                   "Perceived_Stress_4_time_1", "Perceived_Stress_5_time_1", "Perceived_Stress_6_time_1")])
  
  # Eustress Scale
  data$Eustress_total_time_1 <- rowSums (data [, c("Eustress_Scale_1_time_1", "Eustress_Scale_2_time_1", "Eustress_Scale_3_time_1",
                                            "Eustress_Scale_4_time_1", "Eustress_Scale_5_time_1", "Eustress_Scale_6_time_1")])
  
  # Family Affluence
  # **check scoring of FAS**
  data$family_affluence_total_time_1 <- rowSums (data [, c ("Fam_Aff_Car_time_1", "Fam_aff_bed_time_1", "Fam_Aff_comp_time_1", "Fam_Aff_Holl_time_1", "Fam_Aff_Bath_time_1",
                                        "Fam_Aff_Dish_time_1")])
  
  return(data)
}

########################

create_composite_variable_time_2 <- function(data) {
  #### Create Stigma_total variable###
  data$Stigma_total_time_2 <- rowSums(data[, c("Stigma_scale_1_time_2", "Stigma_scale_2_time_2", "Stigma_scale_3_time_2", 
                                               "Stigma_scale_4_time_2", "Stigma_scale_5_time_2", "Stigma_scale_6_time_2")])
  
  
  #### Loneliness_total ####
  data$Loneliness_total_time_2 <- rowSums(data[, c("UCLA_loneliness_1_time_2", "UCLA_loneliness_2_time_2", "UCLA_loneliness_3_time_2", 
                                                   "UCLA_loneliness_4_time_2")])
  #### GAD total ####
  data$generalised_anxiety_Total_time_2 <- rowSums(data[, c("GAD2_1_time_2", "GAD2_2_time_2")])
  #### PHQ total ####
  data$depression_Total_time_2 <- rowSums (data[, c("PHQ2_1_time_2", "PHQ2_2_time_2")])
  
  # SCI12 / sleep total
  data$sleep_12_total_time_2 <- rowSums (data[, c("SCI12a_time_2", "SCI12b_time_2")])
  
  ##General wellbeing total
  
  data$general_mental_health_time_2<-rowSums (data[, c("generalised_anxiety_Total_time_2", "depression_Total_time_2", 
                                                "sleep_12_total_time_2")])
  
  #### Perceived Stress Scale ####
  data$Perceived_Stress_Total_time_2 <- rowSums(data [, c("Perceived_Stress_1_time_2", "Perceived_Stress_2_time_2", "Perceived_Stress_3_time_2",
                                                          "Perceived_Stress_4_time_2", "Perceived_Stress_5_time_2", "Perceived_Stress_6_time_2")])
  
  # Eustress Scale
  data$Eustress_total_time_2 <- rowSums (data [, c("Eustress_Scale_1_time_2", "Eustress_Scale_2_time_2", "Eustress_Scale_3_time_2",
                                                   "Eustress_Scale_4_time_2", "Eustress_Scale_5_time_2", "Eustress_Scale_6_time_2")])
  
  # Family Affluence
  # **check scoring of FAS**
  data$family_affluence_total_time_2 <- rowSums (data [, c ("Fam_Aff_Car_time_2", "Fam_aff_bed_time_2", "Fam_Aff_comp_time_2", "Fam_Aff_Holl_time_2", "Fam_Aff_Bath_time_2",
                                                            "Fam_Aff_Dish_time_2")])
  
  return(data)
}

######################

# Apply the function to each dataset using lapply

imp1 <- data.frame(lapply(list(imp1), create_composite_variable_time_1))
imp2 <- data.frame(lapply(list(imp2), create_composite_variable_time_1))
imp3 <- data.frame(lapply(list(imp3), create_composite_variable_time_1))

imp1 <- data.frame(lapply(list(imp1), create_composite_variable_time_2))
imp2 <- data.frame(lapply(list(imp2), create_composite_variable_time_2))
imp3 <- data.frame(lapply(list(imp3), create_composite_variable_time_2))


########################################################################


###Setting factor variable labels

##below is a function to set the variable labels for an input dataframe, trim.df

##CAUTION: you need to make sure that if any scales have been reversed above for the composite variables, they are
##also reversed below

Update_Factors_Time_1<-function(trim.df){

  ##stigma
  
  value_mapping <- c("Disagree Completely" = 1, "Disagree" = 2, "Neither" = 3, "Agree" = 4, "Agree Completely" = 5)
  
  # Apply the mapping to all columns in the data frame
  for (col in c("Stigma_scale_1_time_1","Stigma_scale_3_time_1",  "Stigma_scale_5_time_1",  "Stigma_scale_6_time_1")) {
    trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping)))
  }
  
  value_mapping <- c("Disagree Completely" = 5, "Disagree" = 4, "Neither" = 3, "Agree" = 2, "Agree Completely" = 1)
  
  # Apply the mapping to all columns in the data frame
  for (col in c("Stigma_scale_2_time_1", "Stigma_scale_4_time_1")) {
    trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping)))
  }
  
  ###Loneliness
  value_mapping <- c("Hardly ever" = 1, "Some of the time" = 2, "Often" = 3)
  
  # Apply the mapping to all columns in the data frame
  for (col in c("UCLA_loneliness_1_time_1", "UCLA_loneliness_2_time_1", "UCLA_loneliness_3_time_1", "UCLA_loneliness_4_time_1")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:3, labels = names(value_mapping))
  }
  ###Gad PHQ
  value_mapping <- c("Not at all" = 1, "Several days" = 2, "More than half the days" = 3, "Nearly every day" = 4)
  # Apply the mapping to all columns in the data frame
  for (col in c("GAD2_1_time_1", "GAD2_2_time_1", "PHQ2_1_time_1", "PHQ2_2_time_1")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:4, labels = names(value_mapping))
  }
  
  ###SCI2
  value_mapping <- c("Not at all" = 1, "A little" = 2, "Somewhat" = 3, "Much" = 4, "Very much" = 5)
  # Apply the mapping to all columns in the data frame
  for (col in c("SCI12a_time_1")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  ###SCI2b
  value_mapping <- c("None or one" = 1, "Two" = 2, "Three" = 3, "Four" = 4, "Five to seven" = 5)
  # Apply the mapping to all columns in the data frame
  for (col in c("SCI12b_time_1")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  ###Stress
  value_mapping <- c("Never" = 1, "Almost never" = 2, "Sometimes" = 3, "Fairly often" = 4, "Very often" = 5)
  # Apply the mapping to all columns in the data frame
  for (col in c("Perceived_Stress_1_time_1", "Perceived_Stress_3_time_1",
                "Perceived_Stress_5_time_1",
                "Eustress_Scale_1_time_1",   "Eustress_Scale_2_time_1",   "Eustress_Scale_3_time_1",
                "Eustress_Scale_4_time_1",  "Eustress_Scale_5_time_1",  "Eustress_Scale_6_time_1")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  value_mapping <- c("Never" = 5, "Almost never" = 4, "Sometimes" = 3, "Fairly often" = 2, "Very often" = 1)
  # Apply the mapping to all columns in the data frame
  for (col in c("Perceived_Stress_2_time_1", "Perceived_Stress_4_time_1", "Perceived_Stress_6_time_1")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  names(trim.df)
  trim.df$Identity_time_1    <- factor(
    trim.df$Identity_time_1,
    levels = 1:4,
    labels = c(
      "Young man/ boy",
      "Young woman/ girl",
      "Young trans / non-binary person",
      "Other"
    )
  )
  
  trim.df <- trim.df %>%
    mutate(Identity_time_1 = dplyr::recode(Identity_time_1,
                                    "Young man/ boy" = "Boy",
                                    "Young woman/ girl" = "Girl",
                                    "Young trans / non-binary person" = "Trans/NB",
                                    "Other" = "Trans/NB"))
  
  
  
  trim.df$Disability_time_1 <- factor(trim.df$Disability_time_1, levels = 1:3, labels = c("Yes",
                                                                            "No",
                                                                            "Prefer not to say"))
  
  trim.df$Ethnicity_time_1 <- factor(as.integer(trim.df$Ethnicity_time_1), levels = 1:9, labels = c("White Scot/Brit",
                                                                                      "White other",
                                                                                      "Asian Scot/Brit",
                                                                                      "Asian other",
                                                                                      "Black Scot/Brit",
                                                                                      "Black other",
                                                                                      "Mixed ethnic Scot/Brit",
                                                                                      "Mixed other",
                                                                                      "Other"))
  
  ###Need coded once responses are full
  trim.df$Disability_info_time_1[!is.na(trim.df$Disability_info_time_1)]
  
  ####Create autism variable
  trim.df$asd_time_1 <- 2
  trim.df$asd_time_1[is.na(trim.df$Disability_time_1)] <- NA
  trim.df$asd_time_1[grepl("auti",trim.df$Disability_info_time_1)]  <- 1
  trim.df$asd_time_1[grepl("Auti",trim.df$Disability_info_time_1)]  <- 1
  trim.df$asd_time_1[grepl("AUSTI",trim.df$Disability_info_time_1)] <- 1
  table(trim.df$asd_time_1)
  
  trim.df$asd_time_1      <- factor(as.integer(trim.df$asd_time_1), levels = 1:2, labels = c("Yes","No"))
  
  
  trim.df$Ethnicity_other_time_1[!is.na(trim.df$Ethnicity_other_time_1)]
  
  trim.df$Ethnicity_other_time_1 <- NULL
  trim.df$Disability_info_time_1 <- NULL
  
  
  trim.df$Fam_Aff_Car_time_1      <- factor(as.integer(trim.df$Fam_Aff_Car_time_1), levels = 1:2, labels = c("Yes","No"))
  trim.df$Fam_aff_bed_time_1      <- factor(as.integer(trim.df$Fam_aff_bed_time_1), levels = 1:2, labels = c("Yes","No"))
  ###Coded as 1,2,4,5
  trim.df$Fam_Aff_comp_time_1     <- factor(as.integer(trim.df$Fam_Aff_comp_time_1), levels = c(1,2,4,5), labels = c("None","One","Two","More than two"))
  trim.df$Fam_Aff_Holl_time_1     <- factor(as.integer(trim.df$Fam_Aff_Holl_time_1), levels = 1:4, labels = c("Not at all","Once","Twice","More than twice"))
  trim.df$Fam_Aff_Bath_time_1     <- factor(as.integer(trim.df$Fam_Aff_Bath_time_1), levels = 1:4, labels = c("None","One","Two","More than two"))
  trim.df$Fam_Aff_Dish_time_1     <- factor(as.integer(trim.df$Fam_Aff_Dish_time_1), levels = 1:2, labels = c("Yes","No"))
  
  return(trim.df)
  
}  


################

Update_Factors_Time_2<-function(trim.df){
  
  ##stigma
  
  value_mapping <- c("Disagree Completely" = 1, "Disagree" = 2, "Neither" = 3, "Agree" = 4, "Agree Completely" = 5)
  
  # Apply the mapping to all columns in the data frame
  for (col in c("Stigma_scale_1_time_2","Stigma_scale_3_time_2",  "Stigma_scale_5_time_2",  "Stigma_scale_6_time_2")) {
    trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping)))
  }
  
  value_mapping <- c("Disagree Completely" = 5, "Disagree" = 4, "Neither" = 3, "Agree" = 2, "Agree Completely" = 1)
  
  # Apply the mapping to all columns in the data frame
  for (col in c("Stigma_scale_2_time_2", "Stigma_scale_4_time_2")) {
    trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping)))
  }
  
  ###Loneliness
  value_mapping <- c("Hardly ever" = 1, "Some of the time" = 2, "Often" = 3)
  
  # Apply the mapping to all columns in the data frame
  for (col in c("UCLA_loneliness_1_time_2", "UCLA_loneliness_2_time_2", "UCLA_loneliness_3_time_2", "UCLA_loneliness_4_time_2")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:3, labels = names(value_mapping))
  }
  ###Gad PHQ
  value_mapping <- c("Not at all" = 1, "Several days" = 2, "More than half the days" = 3, "Nearly every day" = 4)
  # Apply the mapping to all columns in the data frame
  for (col in c("GAD2_1_time_2", "GAD2_2_time_2", "PHQ2_1_time_2", "PHQ2_2_time_2")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:4, labels = names(value_mapping))
  }
  
  ###SCI2
  value_mapping <- c("Not at all" = 1, "A little" = 2, "Somewhat" = 3, "Much" = 4, "Very much" = 5)
  # Apply the mapping to all columns in the data frame
  for (col in c("SCI12a_time_2")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  ###SCI2b
  value_mapping <- c("None or one" = 1, "Two" = 2, "Three" = 3, "Four" = 4, "Five to seven" = 5)
  # Apply the mapping to all columns in the data frame
  for (col in c("SCI12b_time_2")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  ###Stress
  value_mapping <- c("Never" = 1, "Almost never" = 2, "Sometimes" = 3, "Fairly often" = 4, "Very often" = 5)
  # Apply the mapping to all columns in the data frame
  for (col in c("Perceived_Stress_1_time_2", "Perceived_Stress_3_time_2",
                "Perceived_Stress_5_time_2",
                "Eustress_Scale_1_time_2",   "Eustress_Scale_2_time_2",   "Eustress_Scale_3_time_2",
                "Eustress_Scale_4_time_2",  "Eustress_Scale_5_time_2",  "Eustress_Scale_6_time_2")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  value_mapping <- c("Never" = 5, "Almost never" = 4, "Sometimes" = 3, "Fairly often" = 2, "Very often" = 1)
  # Apply the mapping to all columns in the data frame
  for (col in c("Perceived_Stress_2_time_2", "Perceived_Stress_4_time_2", "Perceived_Stress_6_time_2")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  names(trim.df)
  trim.df$Identity_time_2    <- factor(
    trim.df$Identity_time_2,
    levels = 1:4,
    labels = c(
      "Young man/ boy",
      "Young woman/ girl",
      "Young trans / non-binary person",
      "Other"
    )
  )
  
  trim.df <- trim.df %>%
    mutate(Identity_time_2 = dplyr::recode(Identity_time_2,
                                           "Young man/ boy" = "Boy",
                                           "Young woman/ girl" = "Girl",
                                           "Young trans / non-binary person" = "Trans/NB",
                                           "Other" = "Trans/NB"))
  
  
  
  trim.df$Disability_time_2 <- factor(trim.df$Disability_time_2, levels = 1:3, labels = c("Yes",
                                                                                          "No",
                                                                                          "Prefer not to say"))
  
  trim.df$Ethnicity_time_2 <- factor(as.integer(trim.df$Ethnicity_time_2), levels = 1:9, labels = c("White Scot/Brit",
                                                                                                    "White other",
                                                                                                    "Asian Scot/Brit",
                                                                                                    "Asian other",
                                                                                                    "Black Scot/Brit",
                                                                                                    "Black other",
                                                                                                    "Mixed ethnic Scot/Brit",
                                                                                                    "Mixed other",
                                                                                                    "Other"))
  
  ###Need coded once responses are full
  trim.df$Disability_info_time_2[!is.na(trim.df$Disability_info_time_2)]
  
  ####Create autism variable
  trim.df$asd_time_2 <- 2
  trim.df$asd_time_2[is.na(trim.df$Disability_time_2)] <- NA
  trim.df$asd_time_2[grepl("auti",trim.df$Disability_info_time_2)]  <- 1
  trim.df$asd_time_2[grepl("Auti",trim.df$Disability_info_time_2)]  <- 1
  trim.df$asd_time_2[grepl("AUSTI",trim.df$Disability_info_time_2)] <- 1
  table(trim.df$asd_time_2)
  
  trim.df$asd_time_2      <- factor(as.integer(trim.df$asd_time_2), levels = 1:2, labels = c("Yes","No"))
  
  
  trim.df$Ethnicity_other_time_2[!is.na(trim.df$Ethnicity_other_time_2)]
  
  trim.df$Ethnicity_other_time_2 <- NULL
  trim.df$Disability_info_time_2 <- NULL
  
  
  trim.df$Fam_Aff_Car_time_2      <- factor(as.integer(trim.df$Fam_Aff_Car_time_2), levels = 1:2, labels = c("Yes","No"))
  trim.df$Fam_aff_bed_time_2      <- factor(as.integer(trim.df$Fam_aff_bed_time_2), levels = 1:2, labels = c("Yes","No"))
  ###Coded as 1,2,4,5
  trim.df$Fam_Aff_comp_time_2     <- factor(as.integer(trim.df$Fam_Aff_comp_time_2), levels = c(1,2,4,5), labels = c("None","One","Two","More than two"))
  trim.df$Fam_Aff_Holl_time_2     <- factor(as.integer(trim.df$Fam_Aff_Holl_time_2), levels = 1:4, labels = c("Not at all","Once","Twice","More than twice"))
  trim.df$Fam_Aff_Bath_time_2     <- factor(as.integer(trim.df$Fam_Aff_Bath_time_2), levels = 1:4, labels = c("None","One","Two","More than two"))
  trim.df$Fam_Aff_Dish_time_2     <- factor(as.integer(trim.df$Fam_Aff_Dish_time_2), levels = 1:2, labels = c("Yes","No"))
  
  return(trim.df)
  
}  
 

################


##now we will run this function for each of our data frames

imp1<-Update_Factors_Time_1(imp1)
imp2<-Update_Factors_Time_1(imp2)
imp3<-Update_Factors_Time_1(imp3)

imp1<-Update_Factors_Time_2(imp1)
imp2<-Update_Factors_Time_2(imp2)
imp3<-Update_Factors_Time_2(imp3)


##########################################################################

##finally, add in the networks stuff that Srebrenka put together

timepoint<-1

school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_",timepoint) ##where should we save outputs?

dataframe_loc<-paste0(school_time_outputs_loc,"/dataframes") ##where should any data outputs be stored?

all_network_data_1<-read.xlsx(paste0(dataframe_loc,"/4000_SOCITS_school_",school_id,"_timepoint_",timepoint,".xlsx"))

network_data_1<-all_network_data_1 %>% select("socits_ID", "pos_outdegree", "pos_indegree", "neg_outdegree", "neg_indegree")

##find the unique ids in the network data

network_data_1<-network_data_1 %>% group_by(socits_ID) %>% mutate(n_items=1:n()) %>% filter(n_items==1)

network_data_1$n_items<-NULL

##and then merge the network data in

imp1<-merge(imp1, network_data_1, by="socits_ID", all.x=T)
imp2<-merge(imp2, network_data_1, by="socits_ID", all=T)
imp3<-merge(imp3, network_data_1, by="socits_ID", all=T)



##########################################################################

# Write modified datasets to files

timepoint<-2

school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_",timepoint) ##where should we save outputs?

dataframe_loc<-paste0(school_time_outputs_loc,"/dataframes") ##where should any data outputs be stored?

write.csv(imp1, paste0(dataframe_loc,"/1550_SOCITS_school_",school_id,"_timepoint_1_2_imp_1.csv"), row.names = FALSE)
write.csv(imp2, paste0(dataframe_loc,"/1550_SOCITS_school_",school_id,"_timepoint_1_2_imp_2.csv"), row.names = FALSE)
write.csv(imp3, paste0(dataframe_loc,"/1550_SOCITS_school_",school_id,"_timepoint_1_2_imp_3.csv"), row.names = FALSE)





