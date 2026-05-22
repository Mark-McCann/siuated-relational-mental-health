#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##All scripts <3000 for all measures

##PURPOSE

##Run a Bayesian regression model, and save the output for plotting later 

##INPUT

##The main data frame from both time points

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

timepoint<-2

school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_",timepoint) ##where should we save outputs?

dataframe_loc<-paste0(school_time_outputs_loc,"/dataframes") ##where should any data outputs be stored?

anon_data_file<-paste0(dataframe_loc,"/1100_all_anon_responses_school_",school_id,"_time_",timepoint,".csv")

t2_inds.df <- read.csv(anon_data_file)

t2.df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))

df <- read.csv(paste0(dataframe_loc,"/2150_SOCITS_school_",school_id,"_timepoint_1_2_imp_",sel_imp,".csv"))

timepoint<-1

school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_",timepoint) ##where should we save outputs?

dataframe_loc<-paste0(school_time_outputs_loc,"/dataframes") ##where should any data outputs be stored?

t1.df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))

rating_names_1 <- read.csv(paste0(code_loc,"/situation_measures_names_sch_",school_id,"_timepoint_",timepoint,".csv"))
names(rating_names)[1] <- "Measure"
no_ratings<-length(rating_names$Measure)

##and the network responses

# all_network_data_1<-read.xlsx(paste0(dataframe_loc,"/4000_SOCITS_school_",school_id,"_timepoint_",timepoint,".xlsx"))
# 
# network_data_1<-all_network_data_1 %>% select("socits_ID", "pos_outdegree", "pos_indegree", "neg_outdegree", "neg_indegree")
# 
# ##remove repeats in the network data
# 
# network_data_1<-network_data_1 %>% group_by(socits_ID) %>% mutate(n_items=1:n()) %>% filter(n_items==1)
# 
# network_data_1$n_items<-NULL

t2_inds<-t2_inds.df$socits_ID

joint_inds<-t1.df %>% filter(socits_ID %in% t2_inds) %>% select(socits_ID)

joint_inds_df<-df %>% filter(socits_ID %in% joint_inds$socits_ID)

##and then merge the network data in

# joint_inds_df<-merge(joint_inds_df, network_data_1, by="socits_ID", all.x = T)

joint_inds_df$pos_indegree[is.na(joint_inds_df$pos_indegree)]<-0
joint_inds_df$neg_indegree[is.na(joint_inds_df$neg_indegree)]<-0

all_imp_data<-list(joint_inds_df)


#######################

##now run the model


# Prep data

# data <- all_times_df %>% select(c("socits_ID", "generalised_anxiety_Total_time_1", "generalised_anxiety_Total_time_2", 
#                                   "stress_mean_time_1", "stress_LPA_mod1_time_1", "general_wellbeing_time_1", 
#                                   "general_wellbeing_time_2", "Perceived_Stress_Total_time_1", "pos_indegree_time_1",
#                                   "neg_indegree_time_1"))





# Run Bayesian reg model

# bayesian_model <- MCMCglmm(fixed = model, data = data, family = "gaussian",
                           # random = ~ socits_ID)

## Define the model (and generate the file names based on the model)

#model <- generalised_anxiety_Total_time_2 ~ generalised_anxiety_Total_time_1+stress_mean_time_1+stress_LPA_mod1_time_1+neg_indegree_time_1+pos_indegree_time_1

x$GAD2_1_time_2<-as.numeric(x$GAD2_1_time_2)
x$GAD2_2_time_2<-as.numeric(x$GAD2_2_time_2)

x$generalised_anxiety_Total_time_2 <- rowSums(x[, c("GAD2_1_time_2", "GAD2_2_time_2")])

dv<-"generalised_anxiety_Total_time_2"
# dv<-"general_wellbeing_time_2"

ivs<-c("generalised_anxiety_Total_time_1", "stress_LPA_mod1_time_1", "pos_indegree", 
       "neg_indegree", "pos_outdegree", "neg_outdegree")


sec_level<-NULL

#sec_level<-c("socits_ID")

model_formula<-paste0(dv," ~ ",ivs[1])

model_file_name<-paste0(dv,"__",ivs[1])

no_ivs<-length(ivs)

for (sel_iv in ivs[2:no_ivs]) {
  
  model_formula<-paste0(model_formula," + ",sel_iv)
  
  model_file_name<-paste0(model_file_name,"_",sel_iv)
  
}

no_sec_level<-length(sec_level)

if(no_sec_level>0){
  
  model_formula<-paste0(model_formula," + (1|",sec_level[1],")")

  model_file_name<-paste0(model_file_name,"_with_level_",sec_level[1])  
  
}

##without priors

bayesian_model <- brm_multiple(formula=model_formula, data=all_imp_data, chains=4)


install.packages("brms", type = "binary")

buffer <- brm(formula = "generalised_anxiety_Total_time_2 ~ generalised_anxiety_Total_time_1 + 
                 stress_LPA_mod1_time_1*pos_indegree + neg_indegree + 
                 pos_outdegree + neg_outdegree",
                 data=all_imp_data[[1]], chains=4)
summary(buffer)


pkgbuild::has_build_tools(debug = TRUE)


amplifier <- brm(formula = "generalised_anxiety_Total_time_2 ~ generalised_anxiety_Total_time_1 + 
                 stress_LPA_mod1_time_1*neg_outdegree + pos_indegree + neg_indegree + 
                 pos_outdegree",
              data=all_imp_data[[1]], chains=4)
summary(amplifier)

##with priors

##set the priors

# model_prior<-prior(normal(0,1), class = b)

# bayesian_model <- brm_multiple(formula=model_formula, data=data, prior=model_prior)

##check the model

model_summ<-summary(bayesian_model)

model_summ

##check the trace plots

p<-plot(bayesian_model)

###############

##save the model object

##the following file name should be updated to distinguish each model of interest

school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_2") ##where should we save outputs?

dataframe_loc<-paste0(school_time_outputs_loc,"/dataframes") ##where should any data outputs be stored?

model_file<-paste0(dataframe_loc,"/6300_regression_model_",model_file_name,"_school_",school_id,"_time_1_2.RData")

saveRDS(bayesian_model, model_file)

##save the model summary

model_summ_df<-data.frame(model_summ$fixed)

model_file<-paste0(dataframe_loc,"/6300_regression_model_summary_",model_file_name,"_school_",school_id,"_time_1_2.csv")

write.csv(model_summ_df, model_file, row.names = F)

##and save all the trace plots

plots_loc<-paste0(school_time_outputs_loc,"/figures") ##where should any plots be stored?

model_file<-paste0(plots_loc,"/6300_regression_model_summary_",model_file_name,"_school_",school_id,"_time_1_2.pdf")

no_plots<-length(p)

pdf(model_file)

for(sel_plot in 1:no_plots){
  
  print(p[sel_plot])  
  
}

dev.off()







