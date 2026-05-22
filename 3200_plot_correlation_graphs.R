#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##script 2200 needs to be run to generate the correlations

##PURPOSE

##Plot the correlations as networks between situations

##INPUT

##The correlation matrix data frame

##OUTPUT

##A plot of the correlation networks

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

##load in the data

cors_file<-paste0(dataframe_loc,"/2200_cors_young_men_school_",school_id,"_time_",timepoint,".csv")

sits_cors<-read.csv(cors_file)

row.names(sits_cors)<-sits_cors$X

sits_cors$X<-NULL

pdf(paste0(plots_loc,"/3200_plot_correlations_young_men_school_",school_id,"_timepoint_",timepoint,".pdf"))
qgraph(sits_cors, minimum=0.97, title="Young men")
dev.off()









