#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##PURPOSE

##Plot the distribution of responses for each participant, averaged across all situations

##INPUT

##The main data frame

##OUTPUT

##Violin plots for the distribution of responses for a particular measure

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


############################

##inputs

sel_measure<-"stress"

############################

##first we want to wrangle the data before plotting

##average the measure across individuals

measure_wide.df <- df %>% dplyr::select("socits_ID", grep(paste0(sel_measure,".s"), names(df)))

measure.df<-measure_wide.df %>% gather(key="full_situation", value="Value", !socits_ID) %>% 
  separate(col=full_situation, c("Measure", "Situation"))

ind_means.df<-measure.df %>% group_by(socits_ID, Measure) %>% summarise(ind_mean=mean(Value, na.rm=T))

##and now plot this as a violin plot

p<-ggplot(ind_means.df,aes(x=ind_mean, y=Measure))+geom_violin()+
  geom_jitter(alpha=0.2,height=0.3,width=0)+xlab(paste0("Mean ", sel_measure))+ylab("")

p

##save the plot

if(is.numeric(sel_imp)){
  
  file_name<-paste0(plots_loc,"/3700_mean_responses_dist_",sel_measure,"_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".pdf")
  
  
}else{
  
  file_name<-paste0(plots_loc,"/3700_mean_responses_dist_",sel_measure,"_school_",school_id,"_timepoint_",timepoint,"_raw.pdf")
  
  
}

pdf(file_name)
print(p)
dev.off()









