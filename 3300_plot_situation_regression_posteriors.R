#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##Script 2300 needs to be run to generate the model outputs for the regression 

##PURPOSE

##Take the regression models generated in script 2300 and plot their posteriors

##INPUT

##The R objects generated in script 2300

##OUTPUT

##A plot of the posterior distributions for the regression models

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
  
  model_file<-paste0(dataframe_loc,"/2300_regression_model_school_",school_id,"_time_",timepoint,".RData")
  
}else{
  
  model_file<-paste0(dataframe_loc,"/2300_regression_model_school_",school_id,"_time_",timepoint,".RData")
  
}

bayesian_model<-readRDS(model_file, refhook = NULL)

############################

##select the posterior of interest

possible_posteriors<-names(data.frame(bayesian_model$Sol))

sel_posterior<-2 ##the selected column for the posterior of interest

valence_posteriors <- bayesian_model$Sol[, sel_posterior]

##and plot the selected posterior


p <-
  ggplot(data = data.frame(x = valence_posteriors), aes(x = valence_posteriors)) +
  geom_density(fill = "skyblue", alpha = 0.5) +  # Kernel density plot
  geom_vline(
    xintercept = c(-0.1, 0.1),
    linetype = "dashed",    color = "red"
  ) +  # Vertical lines
  geom_vline(
    xintercept = c(-0.5),
    linetype = "dashed",    color = "blue"
  ) +  # Vertical lines
  annotate(
    "text",
    x = -0.0,y = 40.53,
    label = paste0("ROPE ", round(sum(valence_posteriors > -0.1 &
                                        valence_posteriors < 0.1) / length(valence_posteriors) * 100
    ), "%"),color = "red") +
  annotate(
    "text",
    x = -0.5,y = 30.53,
    label = paste0("Effect ", round(
      sum((valence_posteriors < -0.50) / length(valence_posteriors) * 100)), "%"
    ),
    color = "blue"
  ) +
  xlim(-1, 1) +  # Limit x-axis
  labs(x = "Valence Posteriors", y = "Density", 
       title = paste0("Posterior distribution of ",possible_posteriors[sel_posterior]," on stress with \n regions of practical equivalence & large effect")) +  # Labels
  theme_minimal()  +
  theme(plot.title = element_text(hjust = 0.5))

p  # Display the plot

##save the plot

if(is.numeric(sel_imp)){
  
  file_name<-paste0(plots_loc,"/3300_posterior_distribution_",possible_posteriors[sel_posterior],"_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".pdf")
  
  
}else{
  
  file_name<-paste0(plots_loc,"/3300_posterior_distribution_",possible_posteriors[sel_posterior],"_school_",school_id,"_timepoint_",timepoint,"_raw.pdf")
  
  
}

pdf(file_name)
print(p)
dev.off()






















