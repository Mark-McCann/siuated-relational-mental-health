#########################

##PURPOSE

##Take the large dataframe of responses and generate the unsituated network

##INPUT

##The large data frame of responses

##OUTPUT

##Unsituated network objects

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

#Load in the data

##and the imputed

timepoint<-1

school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_",timepoint) ##where should we save outputs?

dataframe_loc<-paste0(school_time_outputs_loc,"/dataframes") ##where should any data outputs be stored?

##cleaned raw data

tp1.df <- read.xlsx(paste0(dataframe_loc,"/2100_SOCITS_school_3_timepoint_1_raw_c.xlsx"))

if(is.numeric(sel_imp)){
  
  tp1.df_imp <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
  
}else{
  
  tp2.df_imp<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}


##timepoint 2

timepoint<-2

school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_",timepoint) ##where should we save outputs?

dataframe_loc<-paste0(school_time_outputs_loc,"/dataframes") ##where should any data outputs be stored?


if(is.numeric(sel_imp)){
  
  tp2.df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
  
}else{
  
  tp2.df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}

##################

#################################################################
#   Creating the network - positive ties
#################################################################


snadf.tp1 <- tp1.df[,c("school_year2", 
               "socits_ID",
               "Friends_1_hidden_ID",
               "Friends_2_hidden_ID",
               "Friends_3_hidden_ID",
               "Friends_4_hidden_ID",
               "Friends_5_hidden_ID",
               "Friends_6_hidden_ID",
               "Friends_7_hidden_ID",
               "Friends_8_hidden_ID",
               "Friends_9_hidden_ID",
               "Friends_10_hidden_ID"
)]

snadf.tp2 <- tp2.df[,c("school_year", 
                       "socits_ID",
                       "Friends_1_hidden_ID",
                       "Friends_2_hidden_ID",
                       "Friends_3_hidden_ID",
                       "Friends_4_hidden_ID",
                       "Friends_5_hidden_ID",
                       "Friends_6_hidden_ID",
                       "Friends_7_hidden_ID",
                       "Friends_8_hidden_ID",
                       "Friends_9_hidden_ID",
                       "Friends_10_hidden_ID"
)]



for(sel_school_year in c("1", "3", "5")){

  all_ids_tp1<-snadf.tp1 %>% filter(school_year2==sel_school_year) %>% select(-school_year2) %>% 
    gather(key="item", value="alter", -socits_ID)
  
  all_ids_tp1$item<-NULL
  
  all_poss_ids_tp1<-data.frame(socits_ID=unique(c(all_ids_tp1$socits_ID, all_ids_tp1$alter)))
  
  ##and find all the IDs from time 2
  
  sel_snadf.tp2<-snadf.tp2 %>% filter(socits_ID %in% all_poss_ids_tp1$socits_ID)
  
  all_ids_tp2<-sel_snadf.tp2 %>% select(-school_year) %>% 
    gather(key="item", value="alter", -socits_ID)
  
  all_ids_tp2$item<-NULL
  
  all_poss_ids_tp2<-data.frame(socits_ID=unique(c(all_ids_tp2$socits_ID, all_ids_tp2$alter)))
  
  all_poss_ids<-unique(rbind(all_poss_ids_tp1, all_poss_ids_tp2))
  
  complete_network.tp1_long<-unique(merge(all_poss_ids, all_ids_tp1, all = T) %>% filter(!is.na(alter)) %>% mutate(value=1))
  
  ##include the self ids
  
  self_ids<-data.frame(socits_ID=all_poss_ids$socits_ID, alter=all_poss_ids$socits_ID, value=0) %>% 
    filter(!is.na(socits_ID))
  
  complete_network.tp1_long<-rbind(complete_network.tp1_long, self_ids)
  
  complete_network.tp1<-complete_network.tp1_long %>% spread(key="alter", value="value", fill=0)
  
  rownames(complete_network.tp1)<-complete_network.tp1$socits_ID
  
  complete_network.tp1$socits_ID<-NULL
  
  ##########
  
  ##and now for tp2
  
  complete_network.tp2_long<-merge(all_poss_ids, all_ids_tp2, all = T) %>% filter(!is.na(alter)) %>% mutate(value=1)
  
  ##it seems like someone put their own name as a friend.  We need to remove this
  
  complete_network.tp2_long<-complete_network.tp2_long %>% filter(socits_ID!=alter)
  
  complete_network.tp2_long<-rbind(complete_network.tp2_long, self_ids)
  
  complete_network.tp2<-complete_network.tp2_long %>% spread(key="alter", value="value", fill=0)
  
  rownames(complete_network.tp2)<-complete_network.tp2$socits_ID
  
  complete_network.tp2$socits_ID<-NULL
  
  # write.csv(complete_network.tp1, paste0("adjacency_matrix_school_year_",sel_school_year,"_timepoint_1.csv"))
  # 
  # write.csv(complete_network.tp2, paste0("adjacency_matrix_school_year_",sel_school_year,"_timepoint_2.csv"))
  
  ##and select the required data
  
  sel_data_tp1<-tp1.df_imp %>% select("socits_ID", "Identity", "stress_LPA_mod1") %>% mutate(stress_LPA_mod1=ifelse(stress_LPA_mod1==1, 1, 0))
  
  names(sel_data_tp1)<-c("socits_ID", "Identity_tp1", "stress_LPA_mod1_tp1")
  
  sel_data_tp1$answered_tp1<-1
  
  sel_data_tp2<-tp2.df %>% select("socits_ID", "Identity", "stress_LPA_mod1") %>% mutate(stress_LPA_mod1=ifelse(stress_LPA_mod1==1, 1, 0))
  
  names(sel_data_tp2)<-c("socits_ID", "Identity_tp2", "stress_LPA_mod1_tp2")
  
  sel_data_tp2$answered_tp2<-1
  
  year_data_tp1<-merge(all_poss_ids, sel_data_tp1, all.x = T)
  
  year_data<-merge(year_data_tp1, sel_data_tp2, all.x = T)
  
  year_data<-year_data %>% rowwise() %>% mutate(Identity=na.omit(unique(c(Identity_tp1, Identity_tp2)))[1])
  
  year_data$Identity_tp1<-NULL
  year_data$Identity_tp2<-NULL
  
  year_data$answered_tp1<-replace_na(year_data$answered_tp1, 0)
  year_data$answered_tp2<-replace_na(year_data$answered_tp2, 0)
  
  write.csv(year_data, paste0("SAOM_input_data_school_year_",sel_school_year,".csv"))

}
















