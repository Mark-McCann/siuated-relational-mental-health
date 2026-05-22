#########################

##PURPOSE

##An initial file to go at the top of every piece of code.  This will include all libraries, and the locations of e.g., 
##the raw data, and where figures should go.

##There are two header files to account for different input files.
#  The relevant scripts have a source() command for this or the 0000 file as appropriate.

##INPUT

##None

##OUTPUT

##Folders for the data and plots (if they didn't already exist)

###############################

##the following code is used to make sure Renv is working

# renv::init() ##this line only needs to be run once, and never by anyone using these scripts in the future.  It's included for completion

# renv::snapshot() ##this line takes a snapshot of the packages, and so can update what packages we've got

# renv::restore() ##this is the code that will load up the specific packages in this project


############################

##libraries required

rm(list = ls())
library(rstudioapi)
library(renv)
library(tidyverse)
library(reshape2)
library(psych)
library(ltm)
library(here)
library(knitr)
library(car)
library(corrplot)
library(mclust)   #Latent profile analysis
library(qgraph)
library(apaTables) #format output tables
library(nnet)
library(ggplot2)
library(dplyr)
library(kableExtra)
library(gplots)
library(stargazer)
library(MCMCglmm)
library(qualtRics)  # Loading Qualtrics data
library(mice)
library(plotly)
library(zoo)
library(cowplot)
library(pheatmap)
library(patchwork)
library(sjPlot)
library(openxlsx)
library(igraph)
library(readxl)
library(openxlsx)
library(brms)
library(bayesplot)
library(plyr)

##Add networks libs here


standard_plot_cols<-c("#000000","#004949","#009292","#FF6DB6","#FFB6DB",
  "#490092","#006DDB","#B66DFF","#6DB6FF","#B6DBFF",
  "#920000","#924900","#DB6D00","#24FF24","#FFFF6D") 

###############################

##school info

school_id <- 3
timepoint <- 1

#school_id <- 3
#timepoint <- 1


##data to be used

#sel_imp<-"raw"#1 ##options are a number, which will use that imputed dataset, or "raw", which will use the raw dataset
sel_imp<- 1 ##options are a number, which will use that imputed dataset, or "raw", which will use the raw dataset

sel_measure<-""

###############################

raw_data_loc<-  "<INSERT YOUR LOCAL DIRECTORY HERE>"

##file destinations

Set_File_Dirs_And_Measures<-function(school_id, timepoint){

  raw_data_loc<- "<INSERT YOUR LOCAL DIRECTORY HERE>"
  
  all_outputs_loc<- "<INSERT YOUR LOCAL DIRECTORY HERE>" 
  
  school_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id) ##where should we save outputs?
  
#  school_time_outputs_loc<-paste0(school_outputs_loc,"/time_",timepoint) ##where should we save outputs?
  
  dataframe_loc<-paste0(school_outputs_loc,"/dataframes") ##where should any data outputs be stored?
  
  plots_loc<-paste0(school_outputs_loc,"/figures") ##where should any plots be stored?
  
  current_path<-rstudioapi::getActiveDocumentContext()$path 
  
  code_loc<-dirname(current_path) ##in what location is the source code (most likely a local git folder)
  
  
  #############################################
  
  ##load in other regularly used information
  
  rating_names <- read.csv(paste0(code_loc,"/situation_measures_names_sch__panel_timepoint_",timepoint,".csv"))
  names(rating_names)[1] <- "Measure"
  no_ratings<-length(rating_names$Measure)
  
  situation_names<-read.csv(paste0(code_loc,"/situations_with_full_names_sch__panel_timepoint_",timepoint,".csv"))
  # names(situation_names) <- "Situation"
  no_situations<-length(situation_names$Situation)
  
  #############################################
  
  ##create output folders (if they don't exist)
  
  sel_directory <- file.path(school_outputs_loc)
  
  #create directory if it doesn't exist
  if (!dir.exists(sel_directory)) {dir.create(sel_directory)}
  
  # sel_directory <- file.path(school_time_outputs_loc)
  # 
  # #create directory if it doesn't exist
  # if (!dir.exists(sel_directory)) {dir.create(sel_directory)}
  
  sel_directory <- file.path(dataframe_loc)
  
  #create directory if it doesn't exist
  if (!dir.exists(sel_directory)) {dir.create(sel_directory)}
  
  sel_directory <- file.path(plots_loc)
  
  #create directory if it doesn't exist
  if (!dir.exists(sel_directory)) {dir.create(sel_directory)}
  
  school_time_info<-list("dataframe_loc"=dataframe_loc, "plots_loc"=plots_loc, "rating_names"=rating_names, 
                               "situation_names"=situation_names)
  
  return(school_time_info)
  
}
#############################################

raw_data_loc<- "<INSERT YOUR LOCAL DIRECTORY HERE>" 

all_outputs_loc<-  "<INSERT YOUR LOCAL DIRECTORY HERE>"

school_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id) ##where should we save outputs?
panel_output_loc<- paste0(all_outputs_loc,"/school_panel")
#  school_time_outputs_loc<-paste0(school_outputs_loc,"/time_",timepoint) ##where should we save outputs?

dataframe_loc<-paste0(school_outputs_loc,"/dataframes") ##where should any data outputs be stored?

Pdataframe_loc<-paste0(panel_output_loc,"/dataframes") ##where should any data if panel survey be stored 
plots_loc<-paste0(school_outputs_loc,"/figures") ##where should any plots be stored?

current_path<-rstudioapi::getActiveDocumentContext()$path 

code_loc<-dirname(current_path) ##in what location is the source code (most likely a local git folder)


#############################################

##load in other regularly used information

rating_names <- read.csv(paste0(code_loc,"/situation_measures_names_sch_panel_timepoint_",timepoint,".csv"))
names(rating_names)[1] <- "Measure"
no_ratings<-length(rating_names$Measure)

situation_names<-read.csv(paste0(code_loc,"/situations_with_full_names_sch_panel_timepoint_",timepoint,".csv"))
# names(situation_names) <- "Situation"
no_situations<-length(situation_names$Situation)

#############################################

##create output folders (if they don't exist)

sel_directory <- file.path(school_outputs_loc)

#create directory if it doesn't exist
if (!dir.exists(sel_directory)) {dir.create(sel_directory)}

# sel_directory <- file.path(school_time_outputs_loc)
# 
# #create directory if it doesn't exist
# if (!dir.exists(sel_directory)) {dir.create(sel_directory)}

sel_directory <- file.path(dataframe_loc)

#create directory if it doesn't exist
if (!dir.exists(sel_directory)) {dir.create(sel_directory)}

sel_directory <- file.path(plots_loc)

#create directory if it doesn't exist
if (!dir.exists(sel_directory)) {dir.create(sel_directory)}

school_time_info<-list("dataframe_loc"=dataframe_loc, "plots_loc"=plots_loc, "rating_names"=rating_names, 
                       "situation_names"=situation_names)

return(school_time_info)
##useful functions required in the rest of the code

# Function to reverse code specific variables
reverse_code <- function(data, cols) {
  reversed_mapping <- c("1" = "5", "2" = "4", "3" = "3", "4" = "2", "5" = "1")
  for (col in cols) {
    data[[col]] <- as.integer(reversed_mapping[data[[col]]])
  }
  return(data)
}



# Function to create composite variables for imputed datasets

create_composite_variable <- function(data) {
  #### Create Stigma_total variable###
  data$Stigma_total <- rowSums(data[, c("Stigma_scale_1", "Stigma_scale_2", "Stigma_scale_3", 
                                        "Stigma_scale_4", "Stigma_scale_5", "Stigma_scale_6")])
  
  
  #### Loneliness_total ####
  data$Loneliness_total <- rowSums(data[, c("UCLA_loneliness_1", "UCLA_loneliness_2", "UCLA_loneliness_3", 
                                            "UCLA_loneliness_4")])
  #### GAD total ####
  data$generalised_anxiety_Total <- rowSums(data[, c("GAD2_1", "GAD2_2")])
  #### PHQ total ####
  data$depression_Total <- rowSums (data[, c("PHQ2_1", "PHQ2_2")])
  
  # SCI12 / sleep total
  data$sense_community_12_total <- rowSums (data[, c("SCI12a", "SCI12b")])
  
  #### Perceived Stress Scale ####
  data$Perceived_Stress_Total <- rowSums(data [, c("Perceived_Stress_1", "Perceived_Stress_2", "Perceived_Stress_3",
                                                   "Perceived_Stress_4", "Perceived_Stress_5", "Perceived_Stress_6")])
  
  # Eustress Scale
  data$Eustress_total <- rowSums (data [, c("Eustress_Scale_1", "Eustress_Scale_2", "Eustress_Scale_3",
                                            "Eustress_Scale_4", "Eustress_Scale_5", "Eustress_Scale_6")])
  
  # Family Affluence
  # **check scoring of FAS**
  data$family_affluence_total <- rowSums (data [, c ("Fam_Aff_Car", "Fam_aff_bed", "Fam_Aff_comp", "Fam_Aff_Holl", "Fam_Aff_Bath",
                                                     "Fam_Aff_Dish")])
  
  return(data)
}


create_composite_variable_panel <- function(data) {
  #### Create Stigma_total variable###
  #### Loneliness_total ####
  data$Loneliness_total <- rowSums(data[, c("UCLA_loneliness_1", "UCLA_loneliness_2", "UCLA_loneliness_3", 
                                            "UCLA_loneliness_4")])
  #### GAD total ####
  data$generalised_anxiety_Total <- rowSums(data[, c("GAD2_1", "GAD2_2")])
  #### PHQ total ####
  data$depression_Total <- rowSums (data[, c("PHQ2_1", "PHQ2_2")])
  
  # SCI12 / sleep total
  data$sleep_condition_12_total <- rowSums (data[, c("SCI12a", "SCI12b")])
  
  #### Perceived Stress Scale ####
  data$Perceived_Stress_Total <- rowSums(data [, c("Perceived_Stress_1", "Perceived_Stress_2", "Perceived_Stress_3",
                                                   "Perceived_Stress_4", "Perceived_Stress_5", "Perceived_Stress_6")])
  
  # Eustress Scale
  data$Eustress_total <- rowSums (data [, c("Eustress_Scale_1", "Eustress_Scale_2", "Eustress_Scale_3",
                                            "Eustress_Scale_4", "Eustress_Scale_5", "Eustress_Scale_6")])
  
  # Family Affluence
  # **check scoring of FAS**
  data$family_affluence_total <- rowSums (data [, c ("Fam_Aff_Car", "Fam_aff_bed", "Fam_Aff_comp", "Fam_Aff_Holl", "Fam_Aff_Bath",
                                                     "Fam_Aff_Dish")])
  
  return(data)
}


###Setting factor variable labels

##below is a function to set the variable labels for an input dataframe, trim.df

##CAUTION: you need to make sure that if any scales have been reversed above for the composite variables, they are
##also reversed below

Update_Factors<-function(trim.df){
  
  ##stigma
  
  value_mapping <- c("Disagree Completely" = 1, "Disagree" = 2, "Neither" = 3, "Agree" = 4, "Agree Completely" = 5)
  
  # Apply the mapping to all columns in the data frame
  for (col in c("Stigma_scale_1","Stigma_scale_3",  "Stigma_scale_5",  "Stigma_scale_6")) {
    trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping)))
  }
  
  value_mapping <- c("Disagree Completely" = 5, "Disagree" = 4, "Neither" = 3, "Agree" = 2, "Agree Completely" = 1)
  
  # Apply the mapping to all columns in the data frame
  for (col in c("Stigma_scale_2", "Stigma_scale_4")) {
    trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping)))
  }
  
  ###Loneliness
  value_mapping <- c("Hardly ever" = 1, "Some of the time" = 2, "Often" = 3)
  
  # Apply the mapping to all columns in the data frame
  for (col in c("UCLA_loneliness_1", "UCLA_loneliness_2", "UCLA_loneliness_3", "UCLA_loneliness_4")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:3, labels = names(value_mapping))
  }
  ###Gad PHQ
  value_mapping <- c("Not at all" = 1, "Several days" = 2, "More than half the days" = 3, "Nearly every day" = 4)
  # Apply the mapping to all columns in the data frame
  for (col in c("GAD2_1", "GAD2_2", "PHQ2_1", "PHQ2_2")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:4, labels = names(value_mapping))
  }
  
  ###SCI2
  value_mapping <- c("Not at all" = 1, "A little" = 2, "Somewhat" = 3, "Much" = 4, "Very much" = 5)
  # Apply the mapping to all columns in the data frame
  for (col in c("SCI12a")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  ###SCI2b
  value_mapping <- c("None or one" = 1, "Two" = 2, "Three" = 3, "Four" = 4, "Five to seven" = 5)
  # Apply the mapping to all columns in the data frame
  for (col in c("SCI12b")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  ###Stress
  value_mapping <- c("Never" = 1, "Almost never" = 2, "Sometimes" = 3, "Fairly often" = 4, "Very often" = 5)
  # Apply the mapping to all columns in the data frame
  for (col in c("Perceived_Stress_1", "Perceived_Stress_3",
                "Perceived_Stress_5",
                "Eustress_Scale_1",   "Eustress_Scale_2",   "Eustress_Scale_3",
                "Eustress_Scale_4",  "Eustress_Scale_5",  "Eustress_Scale_6")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  value_mapping <- c("Never" = 5, "Almost never" = 4, "Sometimes" = 3, "Fairly often" = 2, "Very often" = 1)
  # Apply the mapping to all columns in the data frame
  for (col in c("Perceived_Stress_2", "Perceived_Stress_4", "Perceived_Stress_6")) {
    trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  }
  
  names(trim.df)
  trim.df$Identity    <- factor(
    trim.df$Identity,
    levels = 1:4,
    labels = c(
      "Young man/ boy",
      "Young woman/ girl",
      "Young trans / non-binary person",
      "Other"
    )
  )
  
  trim.df <- trim.df %>%
    mutate(Identity = dplyr::recode(Identity,
                                    "Young man/ boy" = "Boy",
                                    "Young woman/ girl" = "Girl",
                                    "Young trans / non-binary person" = "Trans/NB",
                                    "Other" = "Trans/NB"))
  
  
  
  trim.df$Disability <- factor(trim.df$Disability, levels = 1:3, labels = c("Yes",
                                                                            "No",
                                                                            "Prefer not to say"))
  
  trim.df$Ethnicity <- factor(as.integer(trim.df$Ethnicity), levels = 1:9, labels = c("White Scot/Brit",
                                                                                      "White other",
                                                                                      "Asian Scot/Brit",
                                                                                      "Asian other",
                                                                                      "Black Scot/Brit",
                                                                                      "Black other",
                                                                                      "Mixed ethnic Scot/Brit",
                                                                                      "Mixed other",
                                                                                      "Other"))
  
  ###Need coded once responses are full
  trim.df$Disability_info[!is.na(trim.df$Disability_info)]
  
  ####Create autism variable
  trim.df$asd <- 2
  trim.df$asd[is.na(trim.df$Disability)] <- NA
  trim.df$asd[grepl("auti",trim.df$Disability_info)]  <- 1
  trim.df$asd[grepl("Auti",trim.df$Disability_info)]  <- 1
  trim.df$asd[grepl("AUSTI",trim.df$Disability_info)] <- 1
  table(trim.df$asd)
  
  trim.df$asd      <- factor(as.integer(trim.df$asd), levels = 1:2, labels = c("Yes","No"))
  
  
  trim.df$Ethnicity_other[!is.na(trim.df$Ethnicity_other)]
  
  trim.df$Ethnicity_other <- NULL
  trim.df$Disability_info <- NULL
  
  
  trim.df$Fam_Aff_Car      <- factor(as.integer(trim.df$Fam_Aff_Car), levels = 1:2, labels = c("Yes","No"))
  trim.df$Fam_aff_bed      <- factor(as.integer(trim.df$Fam_aff_bed), levels = 1:2, labels = c("Yes","No"))
  ###Coded as 1,2,4,5
  trim.df$Fam_Aff_comp     <- factor(as.integer(trim.df$Fam_Aff_comp), levels = c(1,2,4,5), labels = c("None","One","Two","More than two"))
  trim.df$Fam_Aff_Holl     <- factor(as.integer(trim.df$Fam_Aff_Holl), levels = 1:4, labels = c("Not at all","Once","Twice","More than twice"))
  trim.df$Fam_Aff_Bath     <- factor(as.integer(trim.df$Fam_Aff_Bath), levels = 1:4, labels = c("None","One","Two","More than two"))
  trim.df$Fam_Aff_Dish     <- factor(as.integer(trim.df$Fam_Aff_Dish), levels = 1:2, labels = c("Yes","No"))
  
  return(trim.df)
  
}


####################################################################################################

##a function to create a list of columns based on a time input

Time_Based_Vars<-function(base_cols, all_times){
  
  sel_cols<-NULL
  
  for (time in all_times) {
    
    time_cols<-paste0(base_cols, "_time_", time)
    
    sel_cols<-c(sel_cols, time_cols)
    
  }
  
  return(sel_cols)
  
}

# Function to create composite variables for imputed datasets across different time points

create_composite_variable_time <- function(data, all_times) {
  
  #### Create Stigma_total variable###
  
  base_cols<-c("Stigma_scale_1", "Stigma_scale_2", "Stigma_scale_3", "Stigma_scale_4", "Stigma_scale_5", "Stigma_scale_6")

  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    data <- data %>% mutate(Stigma_total=rowSums(data %>% dplyr::select(all_of(sel_cols))))
    
    data<-dplyr::rename(data, !!paste0("Stigma_total_time_",sel_time):=Stigma_total)
  
  }
  
  #### Loneliness_total ####
  
  base_cols<-c("UCLA_loneliness_1", "UCLA_loneliness_2", "UCLA_loneliness_3", 
               "UCLA_loneliness_4")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    data <- data %>% mutate(Loneliness_total=rowSums(data %>% dplyr::select(all_of(sel_cols))))
    
    data<-dplyr::rename(data, !!paste0("Loneliness_total_time_",sel_time):=Loneliness_total)
    
  }
  
  #### GAD total ####
  
  base_cols<-c("GAD2_1", "GAD2_2")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    data <- data %>% mutate(generalised_anxiety_total=rowSums(data %>% dplyr::select(all_of(sel_cols))))
    
    data<-dplyr::rename(data, !!paste0("generalised_anxiety_time_",sel_time):=generalised_anxiety_total)
    
  }
  
  #### PHQ total ####
  
  base_cols<-c("PHQ2_1", "PHQ2_2")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    data <- data %>% mutate(depression_total=rowSums(data %>% dplyr::select(all_of(sel_cols))))
    
    data<-dplyr::rename(data, !!paste0("depression_total_time_",sel_time):=depression_total)
    
  }
  
  #### Create sleep_total variable###
  
  base_cols<-c("SCI12a", "SCI12b")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    data <- data %>% mutate(sense_community_12_total=rowSums(data %>% dplyr::select(all_of(sel_cols))))
    
    data<-dplyr::rename(data, !!paste0("sense_community_12_total_time_",sel_time):=sense_community_12_total)
    
  }
  
  #### Perceived Stress Scale ####
  
  base_cols<-c("Perceived_Stress_1", "Perceived_Stress_2", "Perceived_Stress_3",
               "Perceived_Stress_4", "Perceived_Stress_5", "Perceived_Stress_6")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    data <- data %>% mutate(Perceived_Stress_total=rowSums(data %>% dplyr::select(all_of(sel_cols))))
    
    data<-dplyr::rename(data, !!paste0("Perceived_Stress_total_time_",sel_time):=Perceived_Stress_total)
    
  }
  
  # Eustress Scale
  
  base_cols<-c("Eustress_Scale_1", "Eustress_Scale_2", "Eustress_Scale_3",
               "Eustress_Scale_4", "Eustress_Scale_5", "Eustress_Scale_6")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    data <- data %>% mutate(Eustress_Scale_total=rowSums(data %>% dplyr::select(all_of(sel_cols))))
    
    data<-dplyr::rename(data, !!paste0("Eustress_Scale_total_time_",sel_time):=Eustress_Scale_total)
    
  }
  
  # Family Affluence
  # **check scoring of FAS**

  base_cols<-c("Fam_Aff_Car", "Fam_aff_bed", "Fam_Aff_comp", "Fam_Aff_Holl", "Fam_Aff_Bath",
               "Fam_Aff_Dish")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    data <- data %>% mutate(family_affluence_total=rowSums(data %>% dplyr::select(all_of(sel_cols))))
    
    data<-dplyr::rename(data, !!paste0("family_affluence_total_time_",sel_time):=family_affluence_total)
    
  }
  
  return(data)

}


###################

###Setting factor variable labels

##below is a function to set the variable labels for an input dataframe, trim.df

##CAUTION: you need to make sure that if any scales have been reversed above for the composite variables, they are
##also reversed below

Update_Factors_Multiple_Times<-function(trim.df, all_times){
  
  ##stigma
  
  value_mapping <- c("Disagree Completely" = 1, "Disagree" = 2, "Neither" = 3, "Agree" = 4, "Agree Completely" = 5)
  
  base_cols<-c("Stigma_scale_1","Stigma_scale_3",  "Stigma_scale_5",  "Stigma_scale_6")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
     
       trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
    
    }
    

  }
  
  # Apply the mapping to all columns in the data frame

  value_mapping <- c("Disagree Completely" = 5, "Disagree" = 4, "Neither" = 3, "Agree" = 2, "Agree Completely" = 1)
  
  base_cols<-c("Stigma_scale_2", "Stigma_scale_4")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }

  ###Loneliness
  
  value_mapping <- c("Hardly ever" = 1, "Some of the time" = 2, "Often" = 3)
  
  base_cols<-c("UCLA_loneliness_1", "UCLA_loneliness_2", "UCLA_loneliness_3", "UCLA_loneliness_4")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }
  

  
  ###Gad PHQ
  value_mapping <- c("Not at all" = 1, "Several days" = 2, "More than half the days" = 3, "Nearly every day" = 4)
  
  base_cols<-c("GAD2_1", "GAD2_2", "PHQ2_1", "PHQ2_2")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }
  
  
  ###SCI2
  
  value_mapping <- c("Not at all" = 1, "A little" = 2, "Somewhat" = 3, "Much" = 4, "Very much" = 5)
  
  base_cols<-c("SCI12a")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }
  
  
  ###SCI2b

  value_mapping <- c("None or one" = 1, "Two" = 2, "Three" = 3, "Four" = 4, "Five to seven" = 5)
  
  base_cols<-c("SCI12b")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }

  
  ###Stress
  
  value_mapping <- c("Never" = 1, "Almost never" = 2, "Sometimes" = 3, "Fairly often" = 4, "Very often" = 5)
  
  base_cols<-c("Perceived_Stress_1", "Perceived_Stress_3",
               "Perceived_Stress_5",
               "Eustress_Scale_1",   "Eustress_Scale_2",   "Eustress_Scale_3",
               "Eustress_Scale_4",  "Eustress_Scale_5",  "Eustress_Scale_6")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }
  

  value_mapping <- c("Never" = 5, "Almost never" = 4, "Sometimes" = 3, "Fairly often" = 2, "Very often" = 1)
  
  base_cols<-c("Perceived_Stress_2", "Perceived_Stress_4", "Perceived_Stress_6")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }
  
  ##identity
  
  value_mapping <- c("Trans/NB" = 4, "Trans/NB" = 3, "Girl" = 2, "Boy" = 1)
  
  base_cols<-c("Identity")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }
  
  ##disability
  
  value_mapping <- c("Prefer not to say" = 3, "No" = 2, "Yes" = 1)
  
  base_cols<-c("Disability")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }
  
  ##ethnicity
  
  value_mapping <- c("White Scot/Brit" = 1, "White other" = 2, "Asian Scot/Brit" = 3, "Asian other" = 4, 
                     "Black Scot/Brit" = 5, "Black other" = 6, "Mixed ethnic Scot/Brit" = 7, "Mixed other" = 8, "Other" = 9)
  
  base_cols<-c("Ethnicity")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }
  
  ##autism
  
  value_mapping <- c("No" = 2, "Yes" = 1)
  
  base_cols<-c("asd")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }
  

  ##affluence 1
  
  value_mapping <- c("No" = 2, "Yes" = 1)
  
  base_cols<-c("Fam_Aff_Car", "Fam_aff_bed", "Fam_Aff_Dish")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }
  
  
  
  ##affluence 2
  
  value_mapping <- c("None" = 1,"One" = 2, "Two" = 4, "More than two" = 5)
  
  base_cols<-c("Fam_Aff_comp", "Fam_Aff_Bath")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }
  
  
  ##affluence 3
  
  value_mapping <- c("Not at all" = 1, "Once" = 2, "Twice" = 3, "More than twice" = 4)
  
  base_cols<-c("Fam_Aff_Holl")
  
  for (sel_time in all_times) {
    
    sel_cols<-Time_Based_Vars(base_cols, sel_time)
    
    for (col in sel_cols) {
      
      trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:length(value_mapping), labels = names(value_mapping)))
      
    }
    
  }

  return(trim.df)
  
}














