#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##PURPOSE

##Run a Bayesian regression model, and save the output for plotting later 

##INPUT

##The main data frame

##OUTPUT

##An R object containing all the output from a Bayesian linear model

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

##first we need to do some data wrangling to get a dataframe with the mean response to the measure across the situations

df_ratings<-situations.df %>% gather(key="full_measure", value="Value", !socits_ID) %>% 
  separate(col=full_measure, c("Measure", "Situation")) %>% spread(key="Measure", value="Value")



# Prep data
data <- df_ratings %>% select(c("socits_ID", rating_names$Measure))

data<-na.omit(data)

# Define the model
# stress = outcome variable and the rest as predictors
model <- stress ~ loneliness+attention


# Run Bayesian reg model

bayesian_model <- MCMCglmm(fixed = model, data = data, family = "gaussian",
                           random = ~ socits_ID)

x<-summary.MCMCglmm(bayesian_model)

kable(x$solutions, digits = 2)

## Variance Partition Coefficient (Hadfield, p. 51)
vpc <- function(vcv, level) {
  vcv[,level]/(rowSums(vcv) + pi^2/3) 
}

vpc(vcv = bayesian_model$VCV, level = "socits_ID") %>% mean

# Dealing with -  Assess ROPEs
valence_posteriors <- bayesian_model$Sol[, 'attention']

###############

##save the model object

##the following file name should be updated to distinguish each model of interest

model_file<-paste0(dataframe_loc,"/2300_regression_model_school_",school_id,"_time_",timepoint,".RData")

saveRDS(bayesian_model, model_file)















