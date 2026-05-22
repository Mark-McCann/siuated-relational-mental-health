#########################

##REQUIRED SCRIPTS TO BE RUN

##All scripts smaller than 1400

##PURPOSE

##Take the anonymised data and impute any missing values for the final dataset for analysis, but this time 
##combining the two timepoints

##INPUT

##The anonymised data frame with all responses of included participants from both timepoints

##OUTPUT

##A dataframe with all relevant columns and the participants to be used in all future analysis

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0001_code_header.R")

############################

##which school do we want to impute?

school_id<-3

##across which time points

all_times<-1:3#c("baseline", "repeat")

############################

#Load in the data

school_time_info<-Set_File_Dirs_And_Measures(school_id, 1)

full_school_file<-paste0(school_time_info$dataframe_loc,"/1210_numeric_school_",school_id,"_full_raw.csv")

full.df<-read.csv(full_school_file)

##separate out the networks responses, to be added back in after imputation

networks.df<-full.df %>% select(c(socits_ID, grep("_hidden_ID", names(full.df), value = T)))


###################################

imp <- mice(full.df, maxit=0, print=F)
imp$method # Fix up some missing equations
imp$loggedEvents
imp$formulas


# set.seed(123)  # Set seed for reproducibility

####Check missingness patterns

# sel_rating<-rating_names$Measure[1]
# 
# current_ratings <- full.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                             names(full.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[2]
# 
# current_ratings <- full.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(full.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[3]
# 
# current_ratings <- full.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(full.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[4]
# 
# current_ratings <- full.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(full.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[5]
# 
# current_ratings <- full.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(full.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[6]

# current_ratings <- full.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(full.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[7]
# 
# current_ratings <- full.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(full.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)
# 
# sel_rating<-rating_names$Measure[8]
# 
# current_ratings <- full.df %>% dplyr::select(grep(paste0(sel_rating,".s"), 
#                                                   names(full.df)))
# 
# md.pattern(current_ratings, plot = T, rotate.names = T)

imp <- mice(full.df, maxit=0, print=F)
imp$method # Fix up some missing equations
imp$loggedEvents
#imp$formulas


#Change polyreg to polr so it's ordinal rather than unordered categories.
# imp$method[imp$method=="polyreg"] <- "polr"
# #Then change the unordered back to polyreg
# imp$method["Example"]            <- "polyreg"

pred <- quickpred(
  full.df,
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
mincor.vec <- rep(0.1, ncol(full.df))
#Set a threshold for what the max number of predictors is
pred.threshold <- 30

while (max.preds > pred.threshold) {
  # Set the min correlation higher for variables that have too many predictors
  mincor.vec[rowSums(pred) > pred.threshold] <-
  mincor.vec[rowSums(pred) > pred.threshold] + 0.05
  pred <- quickpred(
    full.df,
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
names(full.df)[pred[varname, ] == 1]

#Print the predictors for a specific variable
#names(full.df)[pred["asd", ] == 1]

#   The best imputation models contain predictors of the missing values (what we get from quickpred)
#    and also predictors of whether the value is missing or not
#     duration provides a good predictor of missingness 

####Create imputed datasets

imps  <- 3 #################this should be 100

iters <- 5 ###################this should be 60
imputed_data <- mice(full.df,
                     m = imps,
                     maxit = iters,
                     predictorMatrix = pred,
                     method = imp$method,
                     printFlag = T,
                     seed= 2530,
)
imputed_data$loggedEvents

pdf(paste0(school_time_info$plots_loc,"/school_",school_id,"_imputed_data_iteration_plot.pdf"))
plot(imputed_data)
dev.off()

pdf(paste0(school_time_info$plots_loc,"/school_",school_id,"_imputed_data_variable_plot.pdf"))
for (var in colnames(imputed_data$data)[c( 2:dim(imputed_data$data)[2])] 
          ){

print(densityplot(imputed_data, as.formula(paste0("~ ", var,"| .imp"))) ) # blue is observed, red is imputed
}
dev.off()

###Save imputed datasets

save(
  imputed_data,
  file = paste0(school_time_info$dataframe_loc,
                "/SOCITS_school_",school_id,"_imputed_data_",
                Sys.Date(),"_",
                iters,"_iters_",
                imps,"_imputations.rdata"
  )
)

###############################################

##finally, reverse code and add in totals, add the networks back in, and save the imputations

for (i in 1:imps) {
  
  # base_cols_to_reverse <- c("Perceived_Stress_2", "Perceived_Stress_4", "Perceived_Stress_6", "Stigma_scale_2", "Stigma_scale_4")
  # 
  # cols_to_reverse<-NULL
  # 
  # for (time in all_times) {
  #   
  #   time_cols<-paste0(base_cols_to_reverse, "_time_", time)
  #   
  #   cols_to_reverse<-c(cols_to_reverse, time_cols)
  #   
  # }
  # 
  # output.df <- complete(imputed_data, i)
  # 
  # output.df<-reverse_code(output.df, cols_to_reverse)
  # 
  # output.df<-create_composite_variable_time(output.df, all_times)
  
  ##########
  
  ##these lines are put in until script 1110 is run again
  
  output.df$asd_time_1<-1
  output.df$asd_time_2<-1
  output.df$asd_time_3<-1
  
  ###########
  
  output.df<-Update_Factors_Multiple_Times(output.df, all_times)
  
  output.df<-merge(output.df, networks.df, by="socits_ID")
  write.csv(output.df, paste0(school_time_info$dataframe_loc,"/1450_SOCITS_school_",school_id,"_imp_",i,".csv"))
  
}



##and add the networks info back in to the raw dataset

full.df<-merge(full.df, networks.df, by="socits_ID")

write.csv(full.df, paste0(school_time_info$dataframe_loc,"/1450_SOCITS_school_",school_id,"_raw.csv"), row.names = F)



