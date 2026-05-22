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

all_imp_data<-list()

for(sel_imp in 1:1){ ##decide which raw or imputed dataset to include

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
  
  ##and the network responses
  
  all_network_data_1<-read.xlsx(paste0(dataframe_loc,"/4000_SOCITS_school_",school_id,"_timepoint_",timepoint,".xlsx"))
  
  network_data_1<-all_network_data_1 %>% select("socits_ID", "pos_outdegree", "pos_indegree", "neg_outdegree", "neg_indegree")
  
  ##and then merge the network data in
  
  t1.df<-merge(t1.df, network_data_1, by="socits_ID")
  
  ####
  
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
  
  ############################
  
  ##first we need to do some data wrangling to get a dataframe with the mean response to the measure 
  ##across the situations, and add this to our main data frame
  
  ##set the LPA mod as a factor in our regressions
  
  t1.df$stress_LPA_mod1<-as.factor(t1.df$stress_LPA_mod1)
  
  t1.df$stress_LPA_mod1<-relevel(t1.df$stress_LPA_mod1, ref = 4)
  
  t1.df$loneliness_LPA_mod1<-as.factor(t1.df$loneliness_LPA_mod1)
  
  t1.df$loneliness_LPA_mod1<-relevel(t1.df$loneliness_LPA_mod1, ref = 4)
  
  ##t1
  
  situations.df <- t1.df %>% dplyr::select("socits_ID", grep(paste(rating_names_1$Measure, collapse = ".s|"), names(t1.df)))
  
  df_ratings<-situations.df %>% gather(key="full_measure", value="Value", !socits_ID) %>% 
    separate(col=full_measure, c("Measure", "Situation"))# %>% spread(key="Measure", value="Value")
  
  mean_ratings<-df_ratings %>% group_by(socits_ID, Measure) %>% summarise(mean=mean(Value, na.rm=T))
  
  mean_ratings$Measure<-paste0(mean_ratings$Measure,"_mean")
  
  mean_ratings_wide<-mean_ratings %>% spread(key="Measure", value="mean")
  
  t1.df<-merge(t1.df, mean_ratings_wide, by="socits_ID")
  
  ##create a general wellbeing measure
  
  t1.df<-t1.df %>% mutate(general_wellbeing=generalised_anxiety_Total+depression_Total+sense_community_12_total)
  
  ##t2
  
  ##set the LPA mod as a factor in our regressions
  
  t2.df$stress_LPA_mod1<-as.factor(t2.df$stress_LPA_mod1)
  
  situations.df <- t2.df %>% dplyr::select("socits_ID", grep(paste(rating_names_2$Measure, collapse = ".s|"), names(t2.df)))
  
  df_ratings<-situations.df %>% gather(key="full_measure", value="Value", !socits_ID) %>% 
    separate(col=full_measure, c("Measure", "Situation"))# %>% spread(key="Measure", value="Value")
  
  mean_ratings<-df_ratings %>% group_by(socits_ID, Measure) %>% summarise(mean=mean(Value, na.rm=T))
  
  mean_ratings$Measure<-paste0(mean_ratings$Measure,"_mean")
  
  mean_ratings_wide<-mean_ratings %>% spread(key="Measure", value="mean")
  
  t2.df<-merge(t2.df, mean_ratings_wide, by="socits_ID")
  
  t2.df<-t2.df %>% mutate(general_wellbeing=generalised_anxiety_Total+depression_Total+sense_community_12_total)
  
  ##########
  
  ##now change the names at each time point and merge together
  
  t1.df$X<-NULL
  
  names(t1.df)<-paste0(names(t1.df),"_time_1")
  
  names(t1.df)[1]<-"socits_ID"
  
  t2.df$X<-NULL
  
  names(t2.df)<-paste0(names(t2.df),"_time_2")
  
  names(t2.df)[1]<-"socits_ID"
  
  all_times_df<-merge(t2.df, t1.df, by="socits_ID")
  
  all_times_df$pos_indegree_time_1[is.na(all_times_df$pos_indegree_time_1)]<-0
  all_times_df$neg_indegree_time_1[is.na(all_times_df$neg_indegree_time_1)]<-0
  
  #all_times_df<-na.omit(all_times_df)
  
  all_imp_data[[length(all_imp_data)+1]]<-all_times_df

}

#######################

##now run the model

##first of all, we want to know what would be a good reference level for the LPA.  To do this, we need to plot it

sel_measure<-"stress"

sel_mod <- 1

sel_imp<-1

df<-all_imp_data[[sel_imp]]

t1_inds<-t1.df$socits_ID

measure_wide_t1.df <- df %>% dplyr::select(c("socits_ID", grep("_time_1", names(df)))) %>% 
  filter(socits_ID %in% t1_inds)

measure_wide.df <- measure_wide_t1.df %>% dplyr::select(c(grep(paste0(sel_measure,".s"), names(measure_wide_t1.df)), paste0(sel_measure,"_LPA_mod",sel_mod,"_time_1")))

measure.df<-measure_wide.df %>% gather(key="full_situation", value="Value", !paste0(sel_measure,"_LPA_mod",sel_mod,"_time_1")) %>% 
  separate(col=full_situation, c("Measure", "Situation", "Time", "t"))

measure.df$Measure<-NULL
measure.df$Time<-NULL
measure.df$t<-NULL

names(measure.df)<-c("Mod","Situation","Value")

measure.df<-measure.df %>% mutate(Mod=paste0("X",Mod))
LPA_means<-measure.df %>% group_by(Mod, Situation) %>% summarise(mean=mean(Value, na.rm=T))
##now we want to know the order of the situations for the measure across the whole order
situation_means<-measure.df %>% group_by(Situation) %>% summarise(situation_mean=mean(Value, na.rm=T))
##finally work out how many are in each group, and give them a name
model_numbers<-measure.df %>% filter(Situation=="s01") %>% group_by(Mod) %>% summarise(number=length(Mod))

model_numbers$Profile <- model_numbers$Mod

model_numbers<-model_numbers %>% mutate(Profile=paste0(Profile, " (",number,")"))
##and merge all the information together
LPA_means<-merge(LPA_means, model_numbers) %>% merge(situation_names) %>% merge(situation_means)
##and using this we can order the measure means across the situation
LPA_means<-LPA_means %>% arrange(situation_mean)
situation_order <- unique(LPA_means$Description)
LPA_means<-LPA_means %>% mutate(Description = factor(LPA_means$Description, levels = situation_order))

###########################################################################

##and now plot the output

ggplot(LPA_means, aes(Description, mean, group = Profile, color = Profile)) +
  geom_point(size = 2.25) +
  geom_line(linewidth = 1.25) +
  labs(x = NULL, y = paste0("Mean ",sel_measure," score")) +
  theme_bw(base_size = 10) +
  theme(axis.text.x = element_text(angle = 0, hjust = 0), legend.position = "top") +
  coord_flip()+scale_color_manual(values = standard_plot_cols)



##and now reset the reference level based on this plot

sel_level<-"3"

df$stress_LPA_mod1_time_1<-relevel(df$stress_LPA_mod1_time_1, ref = sel_level)

all_imp_data[[sel_imp]]<-df

##and give the models some good names

lpa_mod_names<-c("High gen.", "High soc.", "Low. gen", "Med ex only", "Quad", "Med gen", "None", "Exams only")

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

dv<-"generalised_anxiety_Total_time_2"
# dv<-"general_wellbeing_time_2"

ivs<-c("generalised_anxiety_Total_time_1", "stress_LPA_mod1_time_1", "pos_indegree_time_1", 
       "neg_indegree_time_1", "pos_outdegree_time_1", "neg_outdegree_time_1")

# ivs<-c("generalised_anxiety_Total_time_1", "pos_indegree_time_1", "neg_indegree_time_1", 
#        "pos_outdegree_time_1", "neg_outdegree_time_1")
# ivs<-c("general_wellbeing_time_1", "stress_LPA_mod1_time_1", "pos_indegree_time_1", "neg_indegree_time_1")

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

model_file_name<-"full_stress_mod"

model_file<-paste0(dataframe_loc,"/6300_regmod_",model_file_name,"_school_",school_id,"_time_1_2.RData")

saveRDS(bayesian_model, model_file)

##save the model summary

model_summ_df<-data.frame(model_summ$fixed)

model_file<-paste0(dataframe_loc,"/6300_regmodsumm_",model_file_name,"_school_",school_id,"_time_1_2.csv")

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







