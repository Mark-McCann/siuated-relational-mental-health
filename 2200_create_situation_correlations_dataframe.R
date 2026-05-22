#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##PURPOSE

##Generate a correlation matrix between a selected subset of individuals

##INPUT

##The main data frame

##OUTPUT

##A correlation matrix between a selected subset of individuals

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

##load in the data

sel_imp<-"raw" ##decide which raw or imputed dataset to include

if(is.numeric(sel_imp)){
  
  df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
  
}else{
  
  df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}

##and the situations

situations.df <- df %>% dplyr::select("socits_ID", grep(paste(rating_names$Measure, collapse = ".s|"), names(df)))


############################

##first we need to do a lot of data wrangling to get an array of situations (with abbreviated names) and the measures

situations.df_long<-situations.df %>% gather(key="full_measure", value="Value", !socits_ID) %>% 
  separate(col=full_measure, c("Measure", "Situation"))

situations.df_long$socits_ID<-NULL

mean_sit_responses_long.df <- aggregate(
  as.numeric(Value) ~ Measure + Situation,
  data = situations.df_long,
  FUN = mean,
  na.rm = TRUE
)
# Rename the third column to "mean_measure"
names(mean_sit_responses_long.df)[3] <- "mean_measure"
#mean_sit_responses_long.df<-situations.df_long %>% group_by(Measure, Situation) %>% 
  #summarise(mean_measure=as.numeric(mean(Value,na.rm = T)))

mean_sit_responses.df<-mean_sit_responses_long.df %>% spread(key="Measure", value="mean_measure")

mean_sit_responses.df<-merge(mean_sit_responses.df, situation_names[,c("Situation", "Abbr")])

mean_sit_responses.df$Situation<-NULL

row.names(mean_sit_responses.df)<-mean_sit_responses.df$Abbr

mean_sit_responses.df$Abbr<-NULL

mean_sit_responses.df<-data.frame(t(mean_sit_responses.df))

names(mean_sit_responses.df)<-unique(situation_names$Abbr)

##finally we can calculate and save the correlations

sits_cors <- cor(mean_sit_responses.df, use='pairwise.complete.obs')
#as we getting the correlation for situation 
cors_file<-paste0(dataframe_loc,"/2200_cors_all_students_situations_school_",school_id,"_time_",timepoint,".csv")

#cors_file<-paste0(dataframe_loc,"/2200_cors_all_students_school_",school_id,"_time_",timepoint,".csv")

write.csv(sits_cors, cors_file)
############################################################################################################
##and the individuals means accross the measures 

individual.df <- df %>% dplyr::select("socits_ID", grep(paste(rating_names$Measure, collapse = ".s|"), names(df)))


############################

##first we need to do a lot of data wrangling to get an array of individuals and the measures

individual.df_long<-individual.df %>% gather(key="full_measure", value="Value", !socits_ID) %>% 
  separate(col=full_measure, c("Measure", "Situation"))

#individual.df_long$socits_ID<-NULL

mean_indi_responses_long.df <- aggregate(
  as.numeric(Value) ~ Measure+socits_ID,
  data = individual.df_long,
  FUN = mean,
  na.rm = TRUE
)
# Rename the third column to "indi_mean_measure"
names(mean_indi_responses_long.df)[3] <- "indi_mean_measure"
#mean_sit_responses_long.df<-situations.df_long %>% group_by(Measure, Situation) %>% 
#summarise(mean_measure=as.numeric(mean(Value,na.rm = T)))

mean_indi_responses.df<-mean_indi_responses_long.df %>% spread(key="Measure", value="indi_mean_measure")
row.names(mean_indi_responses.df)<-mean_sit_responses.df$socits_ID
mean_indi_responses.df$socits_ID<-NULL


indi_cors <- cor(mean_indi_responses.df, use='pairwise.complete.obs')
#as we getting the correlation for individuals  
cors_file<-paste0(dataframe_loc,"/2200_cors_all_students_individual_means_school_",school_id,"_time_",timepoint,".csv")

write.csv(indi_cors, cors_file)

##################################################################################################

##we can also run this for a particular subset of individuals.  The below shows this for young men, as an example.

subset_ids.df<-df %>% filter(Identity=="Boy")

subset_ids<-subset_ids.df$socits_ID

situations.df_long<-situations.df %>% filter(socits_ID %in% subset_ids) %>% 
  gather(key="full_measure", value="Value", !socits_ID) %>% 
  separate(col=full_measure, c("Measure", "Situation"))

situations.df_long$socits_ID<-NULL

mean_sit_responses_long.df<-situations.df_long %>% group_by(Measure, Situation) %>% 
  summarise(mean_measure=as.numeric(mean(Value,na.rm = T)))

mean_sit_responses.df<-mean_sit_responses_long.df %>% spread(key="Measure", value="mean_measure")

mean_sit_responses.df<-merge(mean_sit_responses.df, situation_names[,c("Situation", "Abbr")])

mean_sit_responses.df$Situation<-NULL

row.names(mean_sit_responses.df)<-mean_sit_responses.df$Abbr

mean_sit_responses.df$Abbr<-NULL

mean_sit_responses.df<-data.frame(t(mean_sit_responses.df))

names(mean_sit_responses.df)<-unique(situation_names$Abbr)

##finally we can calculate and save the correlations

sits_cors <- cor(mean_sit_responses.df, use='pairwise.complete.obs')

cors_file<-paste0(dataframe_loc,"/2200_cors_young_men_school_",school_id,"_time_",timepoint,".csv")

write.csv(sits_cors, cors_file)












