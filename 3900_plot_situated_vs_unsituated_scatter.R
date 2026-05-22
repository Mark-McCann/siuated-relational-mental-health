#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##PURPOSE

##Plot the average situational responses against the correct unsituated response

##INPUT

##The main data frame

##OUTPUT

##Scatter plots comparing situational and unsituated responses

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

situated_measure<-"stress"

unsituated_measure<-"Perceived_Stress_Total"

############################

##first we want to wrangle the data before plotting

##average the measure across individuals

measure_wide.df <- df %>% dplyr::select("socits_ID", grep(paste0(situated_measure,".s"), names(df)))

measure.df<-measure_wide.df %>% gather(key="full_situation", value="Value", !socits_ID) %>% 
  separate(col=full_situation, c("Measure", "Situation"))

ind_means.df<-measure.df %>% group_by(socits_ID, Measure) %>% summarise(situated_mean=mean(Value, na.rm=T))

ind_means.df$Measure<-NULL

##and now select the unsituated measure

unsit_measure.df<- df %>% dplyr::select("socits_ID", paste0(unsituated_measure))

correlation.df<-merge(ind_means.df, unsit_measure.df)

correlation.df$socits_ID<-NULL

####

##and plot the correlations

names(correlation.df)<-c("x", "y") ##standardise the names for easy plotting

p<-ggplot(correlation.df, aes(x, y))+geom_point()+xlab(paste0(situated_measure))+ylab(paste0(unsituated_measure))

p

##save the plot

if(is.numeric(sel_imp)){
  
  file_name<-paste0(plots_loc,"/3900_situated_vs_unsituated_",situated_measure,"_",unsituated_measure,"_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".pdf")
  
  
}else{
  
  file_name<-paste0(plots_loc,"/3900_situated_vs_unsituated_",situated_measure,"_",unsituated_measure,"_school_",school_id,"_timepoint_",timepoint,"_raw.pdf")
  
  
}

pdf(file_name)
print(p)
dev.off()
















