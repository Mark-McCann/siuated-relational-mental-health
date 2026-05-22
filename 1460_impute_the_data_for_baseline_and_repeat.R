#########################

##PURPOSE

##Take the main dataframe from 1320 and impute it
##INPUT

##The 

##OUTPUT

##A dataframe with imputed data 

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")
source("1560_add_composite_variables_for_baseline_and_repeat.R")

############################

#Load in the data
anon.df <- read.csv(paste0(dataframe_loc, "/1320_anon_numeric_sch3_baseline_repeat_times.csv"))

#Load Network data 
network.df <- read.csv(paste0(dataframe_loc, "/1350_anon_networks_3.csv"))

df <- read.xlsx(paste0(dataframe_loc, "/2100_SOCITS_school_3_baseline_and_repeat_raw_c.xlsx"))


#Loading the baseline and repeat data to filter network data to consist only participants , submitting more than 1 survey
path<-getwd()
baseline_repeat<- readRDS(paste0(path,"/baseline_repeat.rds")) %>% arrange(socits_ID) 

#filtering network dataframe with respect the baseline and repeat for smother integration 
network_br.df<- network.df %>% filter(socits_ID %in% baseline_repeat$socits_ID) %>% arrange(socits_ID)

#changing col names to standerd col names , so that the outdegree and in degree and not calculated wrong 
names(network_br.df) <- names(network_br.df) %>%
  str_replace("Not_friends1_1_", "Not_friends_1_") %>%
  str_replace("Not_Friends2_2_", "Not_friends_2_") %>%
  str_replace("Not_friends3_3_", "Not_friends_3_")

survey_long.df<-network_br.df %>% gather(key="measure", value = "value", !c("socits_ID")) %>% group_by(socits_ID)


library(stringr)

#Join baseline/repeat info to the long format with repest to the socitID
survey_long.df <- left_join(survey_long.df, baseline_repeat, by = "socits_ID")

#Extract timepoint from measure name and measure name , so that they can used later 
survey_long.df <- survey_long.df %>%
  mutate(
    extracted_timepoint =as.numeric(str_extract(measure, "(?<=_time_)\\d+")),#Regex code 
    extracted_measure = as.character(str_extract(measure, ".*(?=_time_)"))# 
  )

#Filter to keep only baseline or repeat timepoints
survey_long.df <- survey_long.df %>%
  filter(extracted_timepoint == baseline_timepoint | extracted_timepoint == repeat_timepoint)

#Label as baseline or repeat with as the socitID have designated timepoint as base and repeat in the baseline_repeat file  
survey_long.df <- survey_long.df %>%
  mutate(
    time_label = case_when(
      extracted_timepoint == baseline_timepoint ~ "baseline",
      extracted_timepoint == repeat_timepoint ~ "repeat"
    ),
    full_measure = paste0(extracted_measure, "_", time_label)
  )

#remove all the extra cols 
survey_long.df$baseline_timepoint<-NULL
survey_long.df$repeat_timepoint<-NULL
survey_long.df$extracted_timepoint<-NULL
survey_long.df$extracted_measure<-NULL
survey_long.df$measure<-NULL


survey_long.df<- survey_long.df %>% select(socits_ID, full_measure, value)
survey_sch_3.df<-survey_long.df %>% spread(key="full_measure", value = "value")

# Reorder columns so baseline and repeat are grouped
baseline_cols <- grep("_baseline$", names(survey_sch_3.df), value = TRUE)
repeat_cols <- grep("_repeat$", names(survey_sch_3.df), value = TRUE)

#Apply the new column order
network_br.df <- survey_sch_3.df %>%
  select(socits_ID, all_of(baseline_cols), all_of(repeat_cols))




#save the dataframe with baseline and repeat timeline
cleaned_df<-paste0("J:/SPHSU/Projects/projects/SOCITS S00606/Data/AnonymisedData/Surveys/school_3/dataframes","/1320_anon_network_sch3_baseline_repeat_times.csv")
write.csv(network_br.df, cleaned_df, row.names = F)

# imp <- mice(anon.df, maxit=0, print=F)
# imp$method # Fix up some missing equations
# imp$loggedEvents
# #imp$formulas


#Change polyreg to polr so it's ordinal rather than unordered categories.
# imp$method[imp$method=="polyreg"] <- "polr"
# #Then change the unordered back to polyreg

pred <- quickpred(
  anon.df,
  mincor = 0.1,
  minpuc = 0.08,
  method = "spearman"
)
#Rowsums is the number of predictors for each var
# Zero for fully observed variables
table(rowSums(pred))

rownames(pred)[rowSums(pred) > 40]
rownames(pred)[rowSums(pred) > 120]

####Having too many predictors for the imputation model can affect the estimation
#   The code below reduces the maximum number of predictors for each variable
#   According to pred.threshold
#   It does this by increasing the minimum correlation to be included as a predictor
#   Variables that are harder to predict retain lower correlated predictors to improve prediction
#   Easier to predict variables only retain the most highly correlated predictors
#       This also improves prediction by preventing overfitting

# Check what the highest number of predictors is
max.preds <- max(rowSums(pred))
###Create a vector holding the minimum correlations to be included as a predictor
mincor.vec <- rep(0.1, ncol(anon.df))
#Set a threshold for what the max number of predictors is
pred.threshold <- 30

while (max.preds > pred.threshold) {
  # Set the min correlation higher for variables that have too many predictors
  mincor.vec[rowSums(pred) > pred.threshold] <-
    mincor.vec[rowSums(pred) > pred.threshold] + 0.05
  pred <- quickpred(
    anon.df,
    mincor = mincor.vec,
    minpuc = 0.02,
    method = "spearman",
    exclude = "Login_ID"
  )
  # Check what the highest number of predictors is
  max.preds <- max(rowSums(pred))
  print(paste0("Max correlation  = ", max(mincor.vec)))
  print(paste0("Max number of predictors = ", max.preds))
}
table(rowSums(pred))
mincor.vec

pred_by_mincor <- cbind(rowSums(pred), mincor.vec)

##Look at predictors for specific variables
#Pick a variable
varname <- colnames(pred)[51]
varname
#Print the predictors for that variable
names(anon.df)[pred[varname, ] == 1]

#Print the predictors for a specific variable
#names(anon.df)[pred["asd", ] == 1]

#   The best imputation models contain predictors of the missing values (what we get from quickpred)
#    and also predictors of whether the value is missing or not
#     duration provides a good predictor of missingness 

####Create imputed datasets

imps  <- 100 #################this should be 100

iters <- 60 ###################this should be 60
imputed_data <- mice(anon.df,
                     m = imps,
                     maxit = iters,
                     predictorMatrix = pred,
                     method = imp$method,
                     printFlag = T,
                     seed= 2530,
)
imputed_data$loggedEvents
school_id <-3

pdf(paste0("J:/SPHSU/Projects/projects/SOCITS S00606/Data/AnonymisedData/Surveys/school_3/figures","/school_",school_id,"_baseline_and_repeat_imputed_data_iteration_plot.pdf"))
plot(imputed_data)
dev.off()

pdf(paste0("J:/SPHSU/Projects/projects/SOCITS S00606/Data/AnonymisedData/Surveys/school_3/figures","/school_",school_id,"_baseline_and_repeat_imputed_data_iterationD_plot.pdf"))
for (var in colnames(imputed_data$data)[c( 2:dim(imputed_data$data)[2])] 
){
  
  print(densityplot(imputed_data, as.formula(paste0("~ ", var,"| .imp"))) ) # blue is observed, red is imputed
}
dev.off()

pdf(paste0("J:/SPHSU/Projects/projects/SOCITS S00606/Data/AnonymisedData/Surveys/school_3/figures","/school_",school_id,"_baseline_and_repeat_imputed_data_iterationDP_plot.pdf"))
for (var in colnames(imputed_data$data)[c( 2:dim(imputed_data$data)[2])] 
){
  
  print(densityplot(imputed_data, as.formula(paste0("~ ", var)) )) # blue is observed, red is imputed
}
dev.off()


###Save imputed datasets
save(
  imputed_data,
  file = paste0("/SOCITS_school_",school_id,"_baseline_and_repeat_imputed_data_",
                Sys.Date(),"_",
                iters,"_iters_",
                imps,"_imputations.rdata"
  )
)


#Can load the object if needs to be 
library(rio)
imputed_data <- import("SOCITS_school_3_baseline_and_repeat_imputed_data_2025-08-08_60_iters_100_imputations.rdata", trust = TRUE)
imps  <- 100 #################this should be 100


##Save individual datasets for developing code on a single imputation
for (i in 1:imps){
  output.df <- complete(imputed_data,i)
  #reversinf the value of few cols 
  output.df <- reverse_code(output.df, cols_to_reverse)
  #Adding composite varible
  output.df <- create_composite_variable_baseline(output.df)
  output.df <- create_composite_variable_repeat(output.df)
  # Reorder columns so baseline and repeat are grouped
  baseline_cols <- grep("_baseline$", names(output.df), value = TRUE)
  repeat_cols <- grep("_repeat$", names(output.df), value = TRUE)
  

  #Apply the new column order
  output.df <- output.df %>%
    select(socits_ID, all_of(baseline_cols), all_of(repeat_cols))
  #Remove the old school_year columns from anon.df
  output.df <- output.df %>%
    select(-school_year_baseline, -school_year_repeat)
  
  #Join school_year2 from df by socits_ID
  output.df <- output.df %>%
    left_join(df %>% select(socits_ID, school_year2), by = "socits_ID")
  
  
  output.df<-merge(output.df, network_br.df, by="socits_ID")
  write.csv(output.df, paste0("/1460_SOCITS_school_",school_id,"_baseline_and_repeat_imp_",i,".csv"),row.names = FALSE
)
}


#Remove the old school_year columns from anon.df
anon.df <- anon.df %>%
  select(-school_year_baseline, -school_year_repeat)

#Join school_year2 from df by socits_ID
anon.df <- anon.df %>%
  left_join(df %>% select(socits_ID, school_year2), by = "socits_ID")
# Reorder columns so baseline and repeat are grouped
baseline_cols <- grep("_baseline$", names(anon.df), value = TRUE)
repeat_cols <- grep("_repeat$", names(anon.df), value = TRUE)


##and add the networks info back in
anon.df<-merge(anon.df, network_br.df, by="socits_ID")

#save file
write.csv(anon.df, paste0("/1460_SOCITS_school_",school_id,"_baseline_and_repeat_raw.csv"), row.names = F)
