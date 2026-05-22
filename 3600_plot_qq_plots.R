#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##PURPOSE

##Plot the quantile-quantile plots for a specific measure

##INPUT

##The main data frame

##OUTPUT

##Plots for the quantile-quantile plots for a specific measure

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

sel_measure<-"loneliness"
#sel_measure<-"stress"

############################

##first we want to wrangle the data before plotting

##average the measure across individuals for each situation, and each model assigned group in that situation

measure_wide.df <- df %>% dplyr::select(grep(paste0(sel_measure,".s"), names(df)))

measure.df<-measure_wide.df %>% gather(key="full_situation", value="Value") %>% 
  separate(col=full_situation, c("Measure", "Situation"))

measure.df$Measure<-NULL

measure.df<-merge(measure.df, situation_names)

###############################

##and now plot for all the situations

qq <- ggplot(measure.df, aes(sample = Value)) +
  stat_qq() +  
  stat_qq_line(distribution = qnorm) +  # Add line for uniform distribution
  labs(title = paste0("Q-Q Plot for ",sel_measure," by Situation")) +
  facet_wrap(~ Abbr)

qq

##save the plot

if(is.numeric(sel_imp)){
  
  file_name<-paste0(plots_loc,"/3600_qq_plot_",sel_measure,"_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".pdf")
  
  
}else{
  
  file_name<-paste0(plots_loc,"/3600_qq_plot_",sel_measure,"_school_",school_id,"_timepoint_",timepoint,"_raw.pdf")
  
  
}

pdf(file_name)
print(qq)
dev.off()














