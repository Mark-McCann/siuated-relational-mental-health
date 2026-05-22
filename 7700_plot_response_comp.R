#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##All scripts <3000 for all measures

##PURPOSE

##Plot the comparison between each time point for a measure in each situation

##INPUT

##The main data frame from both time points

##OUTPUT

##Plots comparing the responses from each timepoint

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

##inputs

sel_imp<-1 ##decide which raw or imputed dataset to include

sel_measure<-"stress"

############################

##load in the data

timepoint<-1

school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_",timepoint) ##where should we save outputs?

dataframe_loc<-paste0(school_time_outputs_loc,"/dataframes") ##where should any data outputs be stored?

if(is.numeric(sel_imp)){
  
  t1.df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
  
}else{
  
  t1.df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}

rating_names_1 <- read.csv(paste0(code_loc,"/situation_measures_names_sch_",school_id,"_timepoint_",timepoint,".csv"))
names(rating_names)[1] <- "Measure"
no_ratings<-length(rating_names$Measure)

situation_names_1<-read.csv(paste0(code_loc,"/situations_with_full_names_sch_",school_id,"_timepoint_",timepoint,".csv"))

timepoint<-2

school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_",timepoint) ##where should we save outputs?

dataframe_loc<-paste0(school_time_outputs_loc,"/dataframes") ##where should any data outputs be stored?

if(is.numeric(sel_imp)){
  
  t2.df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
  
}else{
  
  t2.df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}

rating_names_2 <- read.csv(paste0(code_loc,"/situation_measures_names_sch_",school_id,"_timepoint_",timepoint,".csv"))
names(rating_names)[1] <- "Measure"
no_ratings<-length(rating_names$Measure)

situation_names_2<-read.csv(paste0(code_loc,"/situations_with_full_names_sch_",school_id,"_timepoint_",timepoint,".csv"))

############################

##get the data for our specific measure

##t1

situations_t1.df <- t1.df %>% dplyr::select("socits_ID", grep(paste(rating_names_1$Measure, collapse = ".s|"), names(t1.df)))

df_ratings_t1<-situations_t1.df %>% gather(key="full_measure", value="Value", !socits_ID) %>% 
  separate(col=full_measure, c("Measure", "Situation")) %>% filter(Measure==sel_measure)# %>% spread(key="Measure", value="Value")

df_ratings_t1$Survey<-"1"

df_ratings_t1<-merge(df_ratings_t1, situation_names_1)

##t2

situations_t2.df <- t2.df %>% dplyr::select("socits_ID", grep(paste(rating_names_2$Measure, collapse = ".s|"), names(t2.df)))

df_ratings_t2<-situations_t2.df %>% gather(key="full_measure", value="Value", !socits_ID) %>% 
  separate(col=full_measure, c("Measure", "Situation")) %>% filter(Measure==sel_measure)# %>% spread(key="Measure", value="Value")

df_ratings_t2$Survey<-"2"

df_ratings_t2<-merge(df_ratings_t2, situation_names_2)

##put the two together

all_ratings<-rbind(df_ratings_t1, df_ratings_t2)

##calculate the mean ratings for putting the situations in an order from most to least on the measure

mean_ratings_t2<-df_ratings_t2 %>% group_by(Description) %>% summarise(mean=mean(Value, na.rm=T)) %>% arrange(mean)

mean_ratings_t2<-mean_ratings_t2 %>% mutate(Order=seq(n(), 1, -1))

all_ratings<-merge(all_ratings, mean_ratings_t2 %>% select("Description", "Order"))

all_ratings$Description<-factor(all_ratings$Description, levels=mean_ratings_t2$Description)

##and plot them

school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_",timepoint) ##where should we save outputs?

plots_loc<-paste0(school_time_outputs_loc,"/figures") ##where should any plots be stored?

if(is.numeric(sel_imp)){
  
  file_name<-paste0(plots_loc,"/7700_survey_response_comp_",sel_measure,"_school_",school_id,"_imp_",sel_imp,".pdf")
  
  
}else{
  
  file_name<-paste0(plots_loc,"/7700_survey_response_comp_",sel_measure,"_school_",school_id,"_raw.pdf")
  
  
}

pdf(file_name)

ggplot(all_ratings %>% filter(Order<10), aes(x=Value, y=Description, fill=Survey, colour=Survey))+
  geom_violin(alpha=0.5)+
  geom_point(alpha=0.4, position = position_jitterdodge(jitter.height=0, jitter.width=0.3))+
  ylab("")+xlab("")


ggplot(all_ratings %>% filter(Order>=10 & Order<19), aes(x=Value, y=Description, fill=Survey, colour=Survey))+
  geom_violin(alpha=0.5)+
  geom_point(alpha=0.4, position = position_jitterdodge(jitter.height=0, jitter.width=0.3))+
  ylab("")+xlab("")

ggplot(all_ratings %>% filter(Order>=19), aes(x=Value, y=Description, fill=Survey, colour=Survey))+
  geom_violin(alpha=0.5)+
  geom_point(alpha=0.4, position = position_jitterdodge(jitter.height=0, jitter.width=0.3))+
  ylab("")+xlab("")

dev.off()

############################################################################

##in this section we want to plot the change between each survey for each individual

##first wrangle the data to give the change

df_ratings_t1_change<-df_ratings_t1 %>% select("socits_ID", "Description", "Value")

names(df_ratings_t1_change)<-c("socits_ID", "Description", "Value_1")

df_ratings_t2_change<-df_ratings_t2 %>% select("socits_ID", "Description", "Value")

names(df_ratings_t2_change)<-c("socits_ID", "Description", "Value_2")

df_ratings_change<-merge(df_ratings_t2_change, df_ratings_t1_change)

df_ratings_change<-df_ratings_change %>% mutate(Change=Value_2-Value_1)

df_ratings_change<-merge(df_ratings_change, mean_ratings_t2 %>% select("Description", "Order"))

df_ratings_change$Description<-factor(df_ratings_change$Description, levels=mean_ratings_t2$Description)

##and plot them

if(is.numeric(sel_imp)){
  
  file_name<-paste0(plots_loc,"/7700_survey_response_change_",sel_measure,"_school_",school_id,"_imp_",sel_imp,".pdf")
  
  
}else{
  
  file_name<-paste0(plots_loc,"/7700_survey_response_change_",sel_measure,"_school_",school_id,"_raw.pdf")
  
  
}

pdf(file_name)

ggplot(df_ratings_change %>% filter(Order<10), aes(x=Change, y=Description))+
  geom_violin(alpha=0.5)+geom_jitter(alpha=0.4, width=0, height=0.3)+ylab("")+xlab("Stress increase between surveys")

ggplot(df_ratings_change %>% filter(Order>=10 & Order<19), aes(x=Change, y=Description))+
  geom_violin(alpha=0.5)+geom_jitter(alpha=0.4, width=0, height=0.3)+ylab("")+xlab("Stress increase between surveys")

ggplot(df_ratings_change %>% filter(Order>19), aes(x=Change, y=Description))+
  geom_violin(alpha=0.5)+geom_jitter(alpha=0.4, width=0, height=0.3)+ylab("")+xlab("Stress increase between surveys")


dev.off()


