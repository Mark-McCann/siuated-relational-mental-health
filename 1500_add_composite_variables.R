#########################

##REQUIRED SCRIPTS TO BE RUN

##All scripts smaller than 1400 if only using raw
##1400 needs to be run for imputed data

##PURPOSE

##Take the anonymised raw and imputed data and generate the composite variables for any scales of interest.  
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

##load in the data

##first the raw data

raw.df<-read.csv(paste0(dataframe_loc,"/1300_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))

##and the imputations

# Imputed data files

imp1 <- read.csv(paste0(dataframe_loc,"/1400_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_1.csv"))  
imp2 <- read.csv(paste0(dataframe_loc,"/1400_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_2.csv"))
imp3 <- read.csv(paste0(dataframe_loc,"/1400_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_3.csv"))

############################################


#checks
colnames (imp1)
colnames (imp2)
colnames (imp3)
class (imp1$Stigma_scale_1) # integer
class (imp1$UCLA_loneliness_1) #integer
class (imp1$GAD2_1)#integer
class (imp1$PHQ2_1) #integer
class (imp1$SCI12a) #integer
class (imp1$Perceived_Stress_1) #integer
class (imp1$Eustress_Scale_1) #integer
class (imp1$Fam_Aff_Bath) #integer

print(head(imp1$Stigma_scale_2))

# Function to reverse code specific variables
reverse_code <- function(data, cols) {
  reversed_mapping <- c("1" = "5", "2" = "4", "3" = "3", "4" = "2", "5" = "1")
  for (col in cols) {
    data[[col]] <- as.integer(reversed_mapping[data[[col]]])
  }
  return(data)
}

# Reverse code the relevant variables in each imputed dataset
cols_to_reverse <- c("Perceived_Stress_2", "Perceived_Stress_4", "Perceived_Stress_6", "Stigma_scale_2", "Stigma_scale_4")

raw.df<-reverse_code(raw.df, cols_to_reverse)
imp1 <- reverse_code(imp1, cols_to_reverse)
imp2 <- reverse_code(imp2, cols_to_reverse)
imp3 <- reverse_code(imp3, cols_to_reverse)

head(imp1$Stigma_scale_2)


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

# Apply the function to each dataset using lapply

raw.df <- data.frame(lapply(list(raw.df), create_composite_variable))
imp1 <- data.frame(lapply(list(imp1), create_composite_variable))
imp2 <- data.frame(lapply(list(imp2), create_composite_variable))
imp3 <- data.frame(lapply(list(imp3), create_composite_variable))


########################################################################


###Setting factor variable labels

##below is a function to set the variable labels for an input dataframe, trim.df

##CAUTION: you need to make sure that if any scales have been reversed above for the composite variables, they are
##also reversed below

Update_Factors<-function(trim.df){

  # ##stigma
  # 
  # value_mapping <- c("Disagree Completely" = 1, "Disagree" = 2, "Neither" = 3, "Agree" = 4, "Agree Completely" = 5)
  # 
  # # Apply the mapping to all columns in the data frame
  # for (col in c("Stigma_scale_1","Stigma_scale_3",  "Stigma_scale_5",  "Stigma_scale_6")) {
  #   trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping)))
  # }
  # 
  # value_mapping <- c("Disagree Completely" = 5, "Disagree" = 4, "Neither" = 3, "Agree" = 2, "Agree Completely" = 1)
  # 
  # # Apply the mapping to all columns in the data frame
  # for (col in c("Stigma_scale_2", "Stigma_scale_4")) {
  #   trim.df[[col]] <- factor(factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping)))
  # }
  # 
  # ###Loneliness
  # value_mapping <- c("Hardly ever" = 1, "Some of the time" = 2, "Often" = 3)
  # 
  # # Apply the mapping to all columns in the data frame
  # for (col in c("UCLA_loneliness_1", "UCLA_loneliness_2", "UCLA_loneliness_3", "UCLA_loneliness_4")) {
  #   trim.df[[col]] <- factor(trim.df[[col]], levels = 1:3, labels = names(value_mapping))
  # }
  # ###Gad PHQ
  # value_mapping <- c("Not at all" = 1, "Several days" = 2, "More than half the days" = 3, "Nearly every day" = 4)
  # # Apply the mapping to all columns in the data frame
  # for (col in c("GAD2_1", "GAD2_2", "PHQ2_1", "PHQ2_2")) {
  #   trim.df[[col]] <- factor(trim.df[[col]], levels = 1:4, labels = names(value_mapping))
  # }
  # 
  # ###SCI2
  # value_mapping <- c("Not at all" = 1, "A little" = 2, "Somewhat" = 3, "Much" = 4, "Very much" = 5)
  # # Apply the mapping to all columns in the data frame
  # for (col in c("SCI12a")) {
  #   trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  # }
  # 
  # ###SCI2b
  # value_mapping <- c("None or one" = 1, "Two" = 2, "Three" = 3, "Four" = 4, "Five to seven" = 5)
  # # Apply the mapping to all columns in the data frame
  # for (col in c("SCI12b")) {
  #   trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  # }
  # 
  # ###Stress
  # value_mapping <- c("Never" = 1, "Almost never" = 2, "Sometimes" = 3, "Fairly often" = 4, "Very often" = 5)
  # # Apply the mapping to all columns in the data frame
  # for (col in c("Perceived_Stress_1", "Perceived_Stress_3",
  #               "Perceived_Stress_5",
  #               "Eustress_Scale_1",   "Eustress_Scale_2",   "Eustress_Scale_3",
  #               "Eustress_Scale_4",  "Eustress_Scale_5",  "Eustress_Scale_6")) {
  #   trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  # }
  # 
  # value_mapping <- c("Never" = 5, "Almost never" = 4, "Sometimes" = 3, "Fairly often" = 2, "Very often" = 1)
  # # Apply the mapping to all columns in the data frame
  # for (col in c("Perceived_Stress_2", "Perceived_Stress_4", "Perceived_Stress_6")) {
  #   trim.df[[col]] <- factor(trim.df[[col]], levels = 1:5, labels = names(value_mapping))
  # }
  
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
  
  # 
  # trim.df$Fam_Aff_Car      <- factor(as.integer(trim.df$Fam_Aff_Car), levels = 1:2, labels = c("Yes","No"))
  # trim.df$Fam_aff_bed      <- factor(as.integer(trim.df$Fam_aff_bed), levels = 1:2, labels = c("Yes","No"))
  # ###Coded as 1,2,4,5
  # trim.df$Fam_Aff_comp     <- factor(as.integer(trim.df$Fam_Aff_comp), levels = c(1,2,4,5), labels = c("None","One","Two","More than two"))
  # trim.df$Fam_Aff_Holl     <- factor(as.integer(trim.df$Fam_Aff_Holl), levels = 1:4, labels = c("Not at all","Once","Twice","More than twice"))
  # trim.df$Fam_Aff_Bath     <- factor(as.integer(trim.df$Fam_Aff_Bath), levels = 1:4, labels = c("None","One","Two","More than two"))
  # trim.df$Fam_Aff_Dish     <- factor(as.integer(trim.df$Fam_Aff_Dish), levels = 1:2, labels = c("Yes","No"))
  # 
  return(trim.df)
  
}  

#######

##now we will run this function for each of our data frames

raw.df<-Update_Factors(raw.df)
imp1<-Update_Factors(imp1)
imp2<-Update_Factors(imp2)
imp3<-Update_Factors(imp3)


##########################################################################

# Write modified datasets to files

# write.csv(raw.df, paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"), row.names = FALSE)
# write.csv(imp1, paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_1.csv"), row.names = FALSE)
# write.csv(imp2, paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_2.csv"), row.names = FALSE)
# write.csv(imp3, paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_3.csv"), row.names = FALSE)

write.csv(raw.df, paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_raw.csv"), row.names = FALSE)
write.csv(imp1, paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_imp_1.csv"), row.names = FALSE)
write.csv(imp2, paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_imp_2.csv"), row.names = FALSE)
write.csv(imp3, paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_imp_3.csv"), row.names = FALSE)




