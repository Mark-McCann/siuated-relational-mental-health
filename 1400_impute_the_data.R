#########################

##REQUIRED SCRIPTS TO BE RUN

##All scripts smaller than 1400

##PURPOSE

##Take the anonymised data and impute any missing values for the final dataset for analysis

##INPUT

##The anonymised data frame with all responses of included participants

##OUTPUT

##A dataframe with all relevant columns and the participants to be used in all future analysis

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

#Load in the data

anon_data_file<-paste0(dataframe_loc,"/1300_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv")


anon.df<-read.csv(anon_data_file)

############################

####Removed coded scales before imputation
#  This avoids the sum scale being used to predict the missing items

#anon.df <- anon.df[, !(names(anon.df) %in% c("Stigma_total","Loneliness_total","GAD2_total","PHQ2_total",
#                                             "SCI12_total","Perceived_Stress_Total","Eustress_Total","Fam_Aff_Total"))]

anon.df <- anon.df[, !(names(anon.df) %in% c("ResponseId", "Duration..in.seconds.", "Feedback_Survey_1",
                                             "Feedback_Survey_14", "Feedback_Survey_15", "Feedback_Survey_16", 
                                             "Feedback_Survey_17", "Feedback_other_qs", "Feedback_survey_text"))]


##separate out the networks responses, to be added back in after imputation

networks.df<-anon.df %>% select(c(socits_ID, grep("_hidden_ID", names(anon.df), value = T)))

##I've also taken out the raw network responses for the imputation

# anon.df <- anon.df[, -which(names(anon.df) %in% grep("_hidden_ID", names(anon.df), value=T))]



###This is the set for Sch3
anon.df <- anon.df[, -which(names(anon.df) %in% grep("Who_", names(anon.df), value=T))]
anon.df <- anon.df[, -which(names(anon.df) %in% grep("Whoelse_", names(anon.df), value=T))]
anon.df <- anon.df[, -which(names(anon.df) %in% grep("Friends_", names(anon.df), value=T))]
anon.df <- anon.df[, -which(names(anon.df) %in% grep("Not_", names(anon.df), value=T))]
anon.df <- anon.df[, -which(names(anon.df) %in% grep("Network_", names(anon.df), value=T))]

##the next line is only for t1  (should it be done for school 3 time 1, I'm analysing ?)

# anon.df <- anon.df[, -which(names(anon.df) %in% grep("Disability_info", names(anon.df), value=T))] ##already removed


#anon.df <- anon.df[, -which(names(anon.df) %in% grep("Other_", names(anon.df), value=T))]
 
#anon.df <- anon.df[, -which(names(anon.df) %in% grep("qualinput", names(anon.df), value=T))]


#library(mice)
#md.pattern(anon.df)
#library(VIM)
#aggr_plot <- aggr(anon.df, col=c('navyblue','red'), numbers=TRUE, sortVars=TRUE, labels=names(data), cex.axis=.7, gap=3, ylab=c("Histogram of missing data","Pattern"))


####################################

imp <- mice(anon.df, maxit=0, print=F)
imp$method # Fix up some missing equations
imp$loggedEvents
imp$formulas


# set.seed(123)  # Set seed for reproducibility

####Check missingness patterns

# sel_rating<-rating_names$Measure[1]
# 
# current_ratings <- anon.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                             names(anon.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[2]
# 
# current_ratings <- anon.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(anon.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[3]
# 
# current_ratings <- anon.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(anon.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[4]
# 
# current_ratings <- anon.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(anon.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[5]
# 
# current_ratings <- anon.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(anon.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[6]

# current_ratings <- anon.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(anon.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[7]
# 
# current_ratings <- anon.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(anon.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[8]
# 
# current_ratings <- anon.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(anon.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)

imp <- mice(anon.df, maxit=0, print=F)
imp$method # Fix up some missing equations
imp$loggedEvents
#imp$formulas


#Change polyreg to polr so it's ordinal rather than unordered categories.
# imp$method[imp$method=="polyreg"] <- "polr"
# #Then change the unordered back to polyreg
# imp$method["Example"]            <- "polyreg" 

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

imps  <- 3 # This could be much higher for better pooled estimates

iters <- 60 
imputed_data <- mice(anon.df,
                     m = imps,
                     maxit = iters,
                     predictorMatrix = pred,
                     method = imp$method,
                     printFlag = T,
                     seed= 2530,
)
imputed_data$loggedEvents

pdf(paste0(plots_loc,"/school_",school_id,"_timepoint_",timepoint,"_imputed_data_iteration_plot.pdf"))
plot(imputed_data)
dev.off()

pdf(paste0(plots_loc,"/school_",school_id,"_timepoint_",timepoint,"_imputed_data_variable_plot.pdf"))
for (var in colnames(imputed_data$data)[c( 2:dim(imputed_data$data)[2])] 
          ){

print(densityplot(imputed_data, as.formula(paste0("~ ", var,"| .imp"))) ) # blue is observed, red is imputed
}
dev.off()

###Save imputed datasets
save(
  imputed_data,
  file = paste0(dataframe_loc,
    "/SOCITS_school_",school_id,"_timepoint_",timepoint,"_imputed_data_",
    Sys.Date(),"_",
    iters,"_iters_",
    imps,"_imputations.rdata"
  )
)
##Save individual datasets for developing code on a single imputation
for (i in 1:imps){
  output.df <- complete(imputed_data,i)
  output.df<-merge(output.df, networks.df, by="socits_ID")
  write.csv(output.df, paste0(dataframe_loc,"/1400_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",i,".csv"))
}

##and add the networks info back in

anon.df<-merge(anon.df, networks.df, by="socits_ID")

write.csv(anon.df, paste0(dataframe_loc,"/1400_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"), row.names = F)


#Save anonymised data 
# setwd(working_dir)

# save(
#   imputed_data,
#   file = paste0(
#     "SOCITS_school_2_imputed_data_",
#     Sys.Date(),"_",
#     iters,"_iters_",
#     imps,"_imputations.rdata"
#   )
# )
##Save individual datasets for developing code on a single imputation
# for (i in 1:imps){
#   output.df <- complete(imputed_data,i)
#   write.csv(output.df, paste0("SOCITS_school_2_imp_",i,".csv"))
# }

# write.csv(anon.df, "SOCITS_school_2_raw_data.csv")



