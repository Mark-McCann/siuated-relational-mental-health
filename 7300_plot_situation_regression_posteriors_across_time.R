#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##Script 6300 needs to be run to generate the model outputs for the regression 

##PURPOSE

##Take the regression models generated in script 6300 and plot their posteriors

##INPUT

##The R objects generated in script 6300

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

## Define the model (and generate the file names based on the model)

# dv<-"generalised_anxiety_Total_time_2"
dv<-"general_wellbeing_time_2"

# ivs<-c("generalised_anxiety_Total_time_1", "stress_LPA_mod1_time_1", "pos_indegree_time_1", "neg_indegree_time_1")
ivs<-c("general_wellbeing_time_1", "stress_LPA_mod1_time_1", "pos_indegree_time_1", "neg_indegree_time_1")

sec_level<-NULL

#sec_level<-c("socits_ID")

model_file_name<-paste0(dv,"__",ivs[1])

no_ivs<-length(ivs)

for (sel_iv in ivs[2:no_ivs]) {
  
  model_file_name<-paste0(model_file_name,"_",sel_iv)
  
}

no_sec_level<-length(sec_level)

if(no_sec_level>0){
  
  model_file_name<-paste0(model_file_name,"_with_level_",sec_level[1])  
  
}


school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_2") ##where should we save outputs?

dataframe_loc<-paste0(school_time_outputs_loc,"/dataframes") ##where should any data outputs be stored?

model_file<-paste0(dataframe_loc,"/6300_regression_model_",model_file_name,"_school_",school_id,"_time_1_2.RData")

bayesian_model<-readRDS(model_file, refhook = NULL)

############################

# ##select the posterior of interest
# 
# possible_posteriors<-names(data.frame(bayesian_model$Sol))
# 
# possible_posteriors
# 
# sel_posterior<-4 ##the selected column for the posterior of interest
# 
# valence_posteriors <- bayesian_model$Sol[, sel_posterior]

##and plot the selected posterior

# lpa_class_names<-c("Time 1 anxiety", "High gen.", "Low social", "High social", "Med. exam only", "Quad", "Med gen.", "None", "Pos. in-degree", "Neg. in-degree")

# p <-mcmc_plot(bayesian_model, variable=c("b_generalised_anxiety_Total_time_1", 
#                                          "b_stress_LPA_mod1_time_11", "b_stress_LPA_mod1_time_12", "b_stress_LPA_mod1_time_13",
#                                          "b_stress_LPA_mod1_time_15", "b_stress_LPA_mod1_time_16",
#                                          "b_stress_LPA_mod1_time_17", "b_stress_LPA_mod1_time_18",
#                                          "b_pos_indegree_time_1", "b_neg_indegree_time_1"))+
#   scale_y_discrete(labels=lpa_class_names)+geom_vline(xintercept = 0)+xlab("Effect on time 2 anxiety")

lpa_mod_names<-c("High gen.", "High soc.", "Low. gen", "Med ex only", "Quad", "Med gen", "None", "Exams only")

##now include the names without the set level

lpa_mod_names<-lpa_mod_names[-3]

lpa_class_names<-c("Time 1 wellbeing", lpa_mod_names, "Pos. in-degree", "Neg. in-degree", 
                   "Pos. out-degree", "Neg. out-degree")

# p <-mcmc_plot(bayesian_model, variable=c("b_general_wellbeing_time_1", 
#                                      "b_stress_LPA_mod1_time_11", "b_stress_LPA_mod1_time_12", "b_stress_LPA_mod1_time_13",
#                                      "b_stress_LPA_mod1_time_15", "b_stress_LPA_mod1_time_16",
#                                      "b_stress_LPA_mod1_time_17", "b_stress_LPA_mod1_time_18"))+
#   scale_y_discrete(labels=lpa_class_names)+geom_vline(xintercept = 0)+xlab("Effect on time 2 wellbeing")

p <-mcmc_plot(bayesian_model, variable=c("b_generalised_anxiety_Total_time_1",
                                         "b_stress_LPA_mod1_time_11", "b_stress_LPA_mod1_time_12", "b_stress_LPA_mod1_time_14",
                                         "b_stress_LPA_mod1_time_15", "b_stress_LPA_mod1_time_16",
                                         "b_stress_LPA_mod1_time_17", "b_stress_LPA_mod1_time_18",
                                         "b_pos_indegree_time_1", "b_neg_indegree_time_1",
                                         "b_pos_outdegree_time_1", "b_neg_outdegree_time_1"))+
  scale_y_discrete(labels=lpa_class_names)+geom_vline(xintercept = 0)+xlab("Effect on time 2 wellbeing")



p  # Display the plot

##save the plot

plots_loc<-paste0(school_time_outputs_loc,"/figures") ##where should any plots be stored?

file_name<-paste0(plots_loc,"/7300_post_dists_",model_file_name,"_school_",school_id,"_timepoint_",timepoint,".pdf")

pdf(file_name)
print(p)
dev.off()






















