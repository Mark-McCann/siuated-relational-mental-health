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
##A step to merge all the situations and rating names for baseline and repeat 
all_imp_data<-list()
school_id <- 3
timepoints <- 1:3

for (i in timepoints) {
  filename <- paste0(code_loc, "/situation_measures_names_sch_", school_id, "_timepoint_", i, ".csv")

  rating_data <- read.csv(filename)
  names(rating_data)[1] <- "Measure"

  assign(paste0("rating_names_", i), rating_data)

  no_ratings <- length(rating_data$Measure)
}

list<- list(rating_names_1,rating_names_2,rating_names_3)
merged_all <- Reduce(function(x, y) merge(x, y, all = TRUE), list)
##load in the data
rating_names_merged <- merged_all %>%
  filter(!Item %in% c(
    "How much stress did you typically experience in this situation during the past month?",
    "How much loneliness did you typically experience in this situation during the past month?"
  ))

all_imp_data<-list()
df<- read.csv("J:/SPHSU/Projects/projects/SOCITS S00606/Data/AnonymisedData/Surveys/school_3/dataframes/2160_SOCITS_school_basline_repeat_imp_1.csv")
library(dplyr)

df <- df %>%
  select(-c(loneliness.s22_baseline, loneliness.s23_baseline, stress.s22_baseline, stress.s23_baseline))   


library(stringr)
# Assign your full dataset


# Convert LPA classes to factors and set reference levels
df <- df %>%
  mutate(
    stress_LPA_mod1_baseline = factor(stress_LPA_mod1_baseline),
    stress_LPA_mod1_baseline = relevel(stress_LPA_mod1_baseline, ref = "4")
  )

situations_b_r.df <- df %>% dplyr::select("socits_ID", grep(paste(merged_all$Measure, collapse = ".s|"), names(df))) 
# Further filter to columns that contain "_baseline" and "_repeat"
baseline_cols <- grep("_baseline", names(situations_b_r.df), value = TRUE)
repeat_cols<-grep("_repeat", names(situations_b_r.df), value = TRUE)

situations_baseline.df <- situations_b_r.df %>%
  dplyr::select(socits_ID, all_of(baseline_cols))

situations_repeat.df <- situations_b_r.df %>%
  dplyr::select(socits_ID, all_of(repeat_cols))
# code
# data wrangling for mean  of basline and repeat 
df_ratings<-situations_baseline.df %>% gather(key="full_measure", value="Value", !socits_ID) %>% 
  separate(col=full_measure, c("Measure", "Situation"))# %>% spread(key="Measure", value="Value")
df_ratings <- situations_baseline.df %>%
  gather(key = "full_measure", value = "Value", -socits_ID) %>%
  separate(full_measure, into = c("Measure", "Situation"), remove = FALSE)

glimpse(df_ratings)  

mean_ratings <- aggregate(Value ~ socits_ID + Measure, data = df_ratings, FUN = mean, na.rm = TRUE)
mean_ratings$Measure <- paste0(mean_ratings$Measure, "_mean_baseline")
mean_ratings_wide <- mean_ratings %>%pivot_wider(names_from = Measure, values_from = Value)
mean_ratings_wide <- mean_ratings_wide %>% select(-c(feltgb_mean_baseline, threat_mean_baseline))
df<-merge(df, mean_ratings_wide, by="socits_ID")



# code
df_ratings<-situations_repeat.df %>% gather(key="full_measure", value="Value", !socits_ID) %>% 
  separate(col=full_measure, c("Measure", "Situation"))# %>% spread(key="Measure", value="Value")
df_ratings <- situations_repeat.df %>%
  gather(key = "full_measure", value = "Value", -socits_ID) %>%
  separate(full_measure, into = c("Measure", "Situation"), remove = FALSE)

glimpse(df_ratings)  

mean_ratings <- aggregate(Value ~ socits_ID + Measure, data = df_ratings, FUN = mean, na.rm = TRUE)
mean_ratings$Measure <- paste0(mean_ratings$Measure, "_mean_repeat")
mean_ratings_wide <- mean_ratings %>%pivot_wider(names_from = Measure, values_from = Value)
df<-merge(df, mean_ratings_wide, by="socits_ID")
all_imp_data[[length(all_imp_data)+1]]<-df


##and now reset the reference level based on this plot
# 
# sel_level<-"4"
# 
# df$stress_LPA_mod1_baseline<-relevel(df$stress_LPA_mod1_baseline, ref = sel_level)
# 
# all_imp_data[[sel_imp]]<-df

##and give the models some good names

lpa_mod_names<-c("High gen.", "Low1. gen.", "High gen", "Ref only", "Low gen", "Quad")

# Set reference level
all_imp_data <- lapply(all_imp_data, function(df) {
  df$stress_LPA_mod1_baseline <- factor(df$stress_LPA_mod1_baseline)
  df$stress_LPA_mod1_baseline <- relevel(df$stress_LPA_mod1_baseline, ref = "4")
  return(df)
})

# Set reference level
all_imp_data <- lapply(all_imp_data, function(df) {
  df$loneliness_LPA_mod1_baseline <- factor(df$loneliness_LPA_mod1_baseline)
  df$loneliness_LPA_mod1_baseline <- relevel(df$loneliness_LPA_mod1_baseline, ref = "6")
  return(df)
})


# Run Bayesian reg model
# Load necessary libraries
library(brms)
library(mice)
library(bayesplot)
dv_anxiety <- "generalised_anxiety_Total_repeat"
key_predictor <-  "stress_LPA_mod1_baseline" #stress profile (key predictor)   
covariates <- c(
  "generalised_anxiety_Total_baseline",  # baseline anxiety 
  "neg_indegree_baseline",                #negative ties
  "neg_outdegree_baseline",
  "pos_indegree_baseline",               # positive ties
  "pos_outdegree_baseline"             # positive ties
)

# # Optional: Define random effect (e.g., participant ID)
# sec_level <- NULL  # Set to NULL if not needed
# 
# 
# # Construct model formula
# fixed_part <- paste(ivs, collapse = " + ")
# if (!is.null(sec_level)) {
#   model_formula <- as.formula(
#     paste(dv, "~", fixed_part, "+ (1 |", sec_level, ")")
#   )
# } else {
#   model_formula <- as.formula(
#     paste(dv, "~", fixed_part)
#   )
# }

formula_anxiety <- as.formula(
  paste(dv_anxiety, "~", paste(c(key_predictor, covariates), collapse = " + "))
)


prior <- prior(normal(0, 1), class = "b")

bayesian_model <- brm_multiple(
  formula = formula_anxiety,
  data = all_imp_data,
  prior = prior,
  chains = 4,
  iter = 2000,
  warmup = 500,
  seed = 123
)


# Summarize model results
model_summ <- summary(bayesian_model)
print(model_summ)

library(emmeans)
em <- emmeans(bayesian_model, ~ stress_LPA_mod1_baseline)
contrast(em, method = "pairwise")
plot(em)
summary(em)


################################
#just for stress_mod
#################################
# Define dependent variable (DV)
dv <- "generalised_anxiety_Total_repeat"

# Define independent variables (IVs)
ivs <- c(
  "stress_LPA_mod1_baseline" ,           # stress profile (key predictor)
  "generalised_anxiety_Total_baseline"  # baseline anxiety

)

# Optional: Define random effect (e.g., participant ID)
sec_level <- NULL  # Set to NULL if not needed


# Construct model formula
fixed_part <- paste(ivs, collapse = " + ")
if (!is.null(sec_level)) {
  model_formula <- as.formula(
    paste(dv, "~", fixed_part, "+ (1 |", sec_level, ")")
  )
} else {
  model_formula <- as.formula(
    paste(dv, "~", fixed_part)
  )
}

# Optional: Define priors
model_prior <- prior(normal(0, 1), class = "b")
# Fit Bayesian model using multiply imputed data
bayesian_model <- brm_multiple(
  formula = model_formula,
  data = all_imp_data,
  prior = model_prior,
  chains = 4,
  iter = 2000,
  warmup = 500,
  seed = 123
)

# Summarize model results
model_summ <- summary(bayesian_model)
print(model_summ)

# Plot trace plots for diagnostics
plot(bayesian_model)

library(emmeans)
em <- emmeans(bayesian_model, ~ stress_LPA_mod1_baseline)
contrast(em, method = "pairwise")
plot(em)
summary(em)
# Has similar results to the main model 

##################################
#for degrees
###################################
# Define dependent variable (DV)
dv <- "generalised_anxiety_Total_repeat"
# Define independent variables (IVs)
ivs <- c(
  "generalised_anxiety_Total_baseline",  # baseline anxiety
  "pos_indegree_baseline",               # confounders
  "neg_indegree_baseline",
  "pos_outdegree_baseline",
  "neg_outdegree_baseline"
)

# Optional: Define random effect (e.g., participant ID)
sec_level <- NULL  # Set to NULL if not needed


# Construct model formula
fixed_part <- paste(ivs, collapse = " + ")
if (!is.null(sec_level)) {
  model_formula <- as.formula(
    paste(dv, "~", fixed_part, "+ (1 |", sec_level, ")")
  )
} else {
  model_formula <- as.formula(
    paste(dv, "~", fixed_part)
  )
}

# Optional: Define priors
model_prior <- prior(normal(0, 1), class = "b")
# Fit Bayesian model using multiply imputed data
bayesian_model <- brm_multiple(
  formula = model_formula,
  data = all_imp_data,
  prior = model_prior,
  chains = 4,
  iter = 2000,
  warmup = 500,
  seed = 123
)

# Summarize model results
model_summ <- summary(bayesian_model)
print(model_summ)
#other than the increased anxiety in time 2 there's not much significant results
# Plot trace plots for diagnostics
plot(bayesian_model)



############################################For depression 
dv_depression  <- "depression_Total_repeat"
key_predictor <-  "stress_LPA_mod1_baseline" #stress profile (key predictor)   
covariates <- c(
  "depression_Total_baseline",  # baseline anxiety 
  "neg_indegree_baseline",                #negative ties
  "neg_outdegree_baseline",
  "pos_indegree_baseline",               # positive ties
  "pos_outdegree_baseline"             # positive ties
)

# # Optional: Define random effect (e.g., participant ID)
# sec_level <- NULL  # Set to NULL if not needed
# 
# 
# # Construct model formula
# fixed_part <- paste(ivs, collapse = " + ")
# if (!is.null(sec_level)) {
#   model_formula <- as.formula(
#     paste(dv, "~", fixed_part, "+ (1 |", sec_level, ")")
#   )
# } else {
#   model_formula <- as.formula(
#     paste(dv, "~", fixed_part)
#   )
# }

formula_depression <- as.formula(
  paste(dv_depression, "~", paste(c(key_predictor, covariates), collapse = " + "))
)


prior <- prior(normal(0, 1), class = "b")

bayesian_model <- brm_multiple(
  formula = formula_depression,
  data = all_imp_data,
  prior = prior,
  chains = 4,
  iter = 2000,
  warmup = 500,
  seed = 123
)


# Summarize model results
model_summ <- summary(bayesian_model)
print(model_summ)

library(emmeans)
em <- emmeans(bayesian_model, ~ stress_LPA_mod1_baseline)
contrast(em, method = "pairwise")
plot(em)
summary(em)


# 
# # Optional: Visualize posterior distributions
# mcmc_plot(bayesian_model, type = "areas", prob = 0.95)
# 
# # bayesian_model <- MCMCglmm(fixed = model, data = data, family = "gaussian",
# # random = ~ socits_ID)
# 
# ## Define the model (and generate the file names based on the model)
# 
# #model <- generalised_anxiety_Total_time_2 ~ generalised_anxiety_Total_baseline+stress_mean_baseline+stress_LPA_mod1_baseline+neg_indegree_baseline+pos_indegree_baseline
# 
# dv<-"generalised_anxiety_Total_time_2"
# # dv<-"general_wellbeing_time_2"
# 
# ivs<-c("generalised_anxiety_Total_baseline", "stress_LPA_mod1_baseline", "pos_indegree_baseline", 
#        "neg_indegree_baseline", "pos_outdegree_baseline", "neg_outdegree_baseline")
# 
# # ivs<-c("generalised_anxiety_Total_baseline", "pos_indegree_baseline", "neg_indegree_baseline", 
# #        "pos_outdegree_baseline", "neg_outdegree_baseline")
# # ivs<-c("general_wellbeing_baseline", "stress_LPA_mod1_baseline", "pos_indegree_baseline", "neg_indegree_baseline")
# 
# sec_level<-NULL
# 
# #sec_level<-c("socits_ID")
# 
# model_formula<-paste0(dv," ~ ",ivs[1])
# 
# model_file_name<-paste0(dv,"__",ivs[1])
# 
# no_ivs<-length(ivs)
# 
# for (sel_iv in ivs[2:no_ivs]) {
#   
#   model_formula<-paste0(model_formula," + ",sel_iv)
#   
#   model_file_name<-paste0(model_file_name,"_",sel_iv)
#   
# }
# 
# no_sec_level<-length(sec_level)
# 
# if(no_sec_level>0){
#   
#   model_formula<-paste0(model_formula," + (1|",sec_level[1],")")
#   
#   model_file_name<-paste0(model_file_name,"_with_level_",sec_level[1])  
#   
# }
# 
# ##without priors
# 
# bayesian_model <- brm_multiple(formula=model_formula, data=all_imp_data, chains=4)
# 
# ##with priors
# 
# ##set the priors
# 
# # model_prior<-prior(normal(0,1), class = b)
# 
# # bayesian_model <- brm_multiple(formula=model_formula, data=data, prior=model_prior)
# 
# ##check the model
# 
# model_summ<-summary(bayesian_model)
# 
# model_summ
# 
# ##check the trace plots
# 
# p<-plot(bayesian_model)
# 
# ###############
# 
# ##save the model object
# 
# ##the following file name should be updated to distinguish each model of interest
# 
# school_time_outputs_loc<-paste0(all_outputs_loc,"/school_",school_id,"_time_2") ##where should we save outputs?
# 
# dataframe_loc<-paste0(school_time_outputs_loc,"/dataframes") ##where should any data outputs be stored?
# 
# model_file_name<-"full_stress_mod"
# 
# model_file<-paste0(dataframe_loc,"/6300_regmod_",model_file_name,"_school_",school_id,"_baseline_2.RData")
# 
# saveRDS(bayesian_model, model_file)
# 
# ##save the model summary
# 
# model_summ_df<-data.frame(model_summ$fixed)
# 
# model_file<-paste0(dataframe_loc,"/6300_regmodsumm_",model_file_name,"_school_",school_id,"_baseline_2.csv")
# 
# write.csv(model_summ_df, model_file, row.names = F)
# 
# ##and save all the trace plots
# 
# plots_loc<-paste0(school_time_outputs_loc,"/figures") ##where should any plots be stored?
# 
# model_file<-paste0(plots_loc,"/6300_regression_model_summary_",model_file_name,"_school_",school_id,"_baseline_2.pdf")
# 
# no_plots<-length(p)
# 
# pdf(model_file)
# 
# for(sel_plot in 1:no_plots){
#   
#   print(p[sel_plot])  
#   
# }
# 
# dev.off()

########################################
#for the H2: Having more negative ties to peers in unsituated networks at Time 1 is associated with worse unsituated anxiety/depression and loneliness scores at time 2, after adjusting for Time 1 anxiety/depression score and confounding factors.   
dv_anxiety <- "generalised_anxiety_Total_repeat"
dv_loneliness <- "Loneliness_total_repeat"
key_predictor <-  "neg_outdegree_baseline" 
key_predictor1 <-  "neg_indegree_baseline"
covariates <- c(
  "generalised_anxiety_Total_baseline",  # baseline anxiety 
  "pos_indegree_baseline",               # positive ties
  "pos_outdegree_baseline",              #   optional
  "stress_LPA_mod1_baseline"             # stress profile
  #"loneliness_LPA_mod1_baseline"        #loneliness profile
)

formula_anxiety <- as.formula(
  paste(dv_anxiety, "~", paste(c(key_predictor,key_predictor1, covariates), collapse = " + "))
)


prior <- prior(normal(0, 1), class = "b")

model_anxiety <- brm_multiple(
  formula = formula_anxiety,
  data = all_imp_data,
  prior = prior,
  chains = 4,
  iter = 2000,
  warmup = 500,
  seed = 123
)


# Summarize model results
model_anxiety <- summary(model_anxiety)
print(model_anxiety)


###############for loneliness
covariates <- c(
  "Loneliness_total_baseline",           # baseline loneliness
  #"loneliness_LPA_mod1_baseline",       #loneliness profile
  "pos_indegree_baseline",               # positive ties
  "pos_outdegree_baseline",              # optional
  "stress_LPA_mod1_baseline"           # stress profile
  
)

formula_loneliness <- as.formula(
  paste(dv_loneliness, "~", paste(c(key_predictor,key_predictor1, covariates), collapse = " + "))
)

model_loneliness <- brm_multiple(
  formula = formula_loneliness,
  data = all_imp_data,
  prior = prior,
  chains = 4,
  iter = 2000,
  warmup = 500,
  seed = 123
)
# Summarize model results
model_loneliness <- summary(model_loneliness)
print(model_loneliness)

########################################################For depression 
dv_depression  <- "depression_Total_repeat"

covariates <- c(
  "depression_Total_baseline",  # baseline anxiety 
  "pos_indegree_baseline",               # positive ties
  "pos_outdegree_baseline",              #   optional
  "stress_LPA_mod1_baseline"             # stress profile
  #"loneliness_LPA_mod1_baseline"        #loneliness profile
)
formula_depression <- as.formula(
  paste(dv_depression, "~", paste(c(key_predictor,key_predictor1, covariates), collapse = " + "))
)



prior <- prior(normal(0, 1), class = "b")

bayesian_model <- brm_multiple(
  formula = formula_depression,
  data = all_imp_data,
  prior = prior,
  chains = 4,
  iter = 2000,
  warmup = 500,
  seed = 123
)


# Summarize model results
model_summ <- summary(bayesian_model)
print(model_summ)

