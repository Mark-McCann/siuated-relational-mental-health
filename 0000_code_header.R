#########################

##PURPOSE

##An initial file to go at the top of every piece of code.  This will include all libraries, and the locations of e.g., 
##the raw data, and where figures should go.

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
library(mclustAddons)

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
library(plyr)
library(bayesplot)

##Add networks libs here
library(statnet)
library(igraph)
library(intergraph)
library(network)
library(Rglpk)
library(ergm.multi)

library(netseg)

library(coda)

standard_plot_cols <- c("#000000","#004949","#009292","#FF6DB6","#FFB6DB",
  "#490092","#006DDB","#B66DFF","#6DB6FF","#B6DBFF",
  "#920000","#924900","#DB6D00","#24FF24","#FFFF6D") 

###############################

##school info

school_id <- 3

timepoint <- 1

##data to be used

#sel_imp<-"raw" #1 ##options are a number, which will use that imputed dataset, or "raw", which will use the raw dataset
sel_imp <- 1 ##options are a number, which will use that imputed dataset, or "raw", which will use the raw dataset


##data to be used

#sel_imp<-"raw" #1 ##options are a number, which will use that imputed dataset, or "raw", which will use the raw dataset
#sel_imp<- 1 ##options are a number, which will use that imputed dataset, or "raw", which will use the raw dataset


sel_measure <- ""

###############################

##file destinations

raw_data_loc <- "<INSERT YOUR LOCAL RAW DATA DIRECTORY HERE>"

##and where should any data with participant names be stored?

all_outputs_loc <- "<INSERT YOUR LOCAL OUTPUT DIRECTORY HERE>"

school_time_outputs_loc <- paste0(all_outputs_loc,"/school_",school_id,"_time_",timepoint)

dataframe_loc <- paste0(school_time_outputs_loc,"/dataframes")

plots_loc <- paste0(school_time_outputs_loc,"/figures")

current_path <- rstudioapi::getActiveDocumentContext()$path 

code_loc <- dirname(current_path)


#############################################

##load in other regularly used information

rating_names <- read.csv(paste0(code_loc,"/situation_measures_names_sch_",school_id,"_timepoint_",timepoint,".csv"))
names(rating_names)[1] <- "Measure"
no_ratings <- length(rating_names$Measure)

situation_names <- read.csv(paste0(code_loc,"/situations_with_full_names_sch_",school_id,"_timepoint_",timepoint,".csv"))
# names(situation_names) <- "Situation"
no_situations <- length(situation_names$Situation)
#situation_names$Name[situation_names$Name == "Quad"] <- "Courtyard"

#############################################

##create output folders (if they don't exist)

sel_directory <- file.path(school_time_outputs_loc)

if (!dir.exists(sel_directory)) {dir.create(sel_directory)}

sel_directory <- file.path(dataframe_loc)

if (!dir.exists(sel_directory)) {dir.create(sel_directory)}

sel_directory <- file.path(plots_loc)

if (!dir.exists(sel_directory)) {dir.create(sel_directory)}
