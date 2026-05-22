#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##PURPOSE

##Calculate the situations where each individual is highly stressed, lonely etc.

##INPUT

##The main data frame

##OUTPUT

##A data frame which identifies which situations individuals are very stressed, lonely etc.

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

##load in the data

sel_imp<-1#"raw" ##decide which raw or imputed dataset to include

if(is.numeric(sel_imp)){
  
  df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
  
}else{
  
  df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}

##and the situations

situations.df <- df %>% dplyr::select("socits_ID", grep(paste(rating_names$Measure, collapse = ".s|"), names(df)))

########################################

##generate the wide dataframe with rows for each situation and columns for each measure

situations.df_long<-situations.df %>% gather(key="full_measure", value="Value", !socits_ID) %>% 
  separate(col=full_measure, c("Measure", "Situation"))

situation_measures.df<-situations.df_long %>% spread(key="Measure", value="Value")

##To calculate the high stress, loneliness, bad valence and frequent mark which of each rating are considered "bad"

##these may need changing depending on the school

situation_measures.df<-situation_measures.df %>% mutate(high_stress=if_else(stress>7.5,1,0),
                                                high_loneliness=if_else(loneliness>7.5,1,0))#,
                                                # high_valence=if_else(feltgb<2.5,1,0),
                                                # high_frequency=if_else(frequent>7.5,1,0))

####

##and then save it

prop_file<-paste0(dataframe_loc,"/2500_prop_high_",school_id,"_time_",timepoint,".csv")

write.csv(situation_measures.df, prop_file)










