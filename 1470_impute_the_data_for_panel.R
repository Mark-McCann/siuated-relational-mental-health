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

source("0001_code_header.R")

############################

#Load in the data
df<- read.csv(paste0(raw_data_loc,"/SOCITS_panel_survey_final_non_school_ppts.csv"))


library(stringr)

names(df)

#remove all the extra cols 
dim(df)


flist <- c("Friends_1","Friends_2","Friends_3","Friends_4","Friends_5","Friends_6","Friends_7","Friends_8","Friends_9","Friends_10") 
x <-  df[,flist]
df$pos_outdegree <- rowSums(is.na(x) | x != "")
rm(x)  

flist <- c("Not_friends.1_1_1","Not_friends.1_2_1",    
           "Not_friends.1_3_1","Not_friends.1_4_1",    
           "Not_friends.1_5_1","Not_friends.1_6_1",    
           "Not_friends.1_7_1","Not_friends.1_8_1",    
           "Not_friends.1_9_1","Not_friends.1_10_1") 
x <-  df[,flist]
df$neg_outdegree <- rowSums(is.na(x) | x != "")
rm(x)  

hist(df$neg_outdegree)
   

df <- select(df,!c("Feedback_Survey_1","Feedback_Survey_14",   
 "Feedback_Survey_15","Feedback_Survey_16",   
 "Feedback_Survey_17","Feedback_other_qs",    
 "Feedback_survey_text","ID",  
 "Friends_1","Friends_2",            
 "Friends_3","Friends_4",            
 "Friends_5","Friends_6",            
 "Friends_7","Friends_8",            
"Friends_9","Friends_10",           
 "Other_people_1","Other_people_2",       
  "Other_people_3","Other_people_4",       
  "Not_friends.1_1_1","Not_friends.1_2_1",    
  "Not_friends.1_3_1","Not_friends.1_4_1",    
  "Not_friends.1_5_1","Not_friends.1_6_1",    
  "Not_friends.1_7_1","Not_friends.1_8_1",    
  "Not_friends.1_9_1","Not_friends.1_10_1",   
  "Not_friends.2_1_1","Not_friends.2_2_1",   
  "Not_friends.2_3_1","Not_friends.2_4_1",    
  "Not_friends.2_5_1","Not_friends.2_6_1",    
  "Not_friends.2_7_1","Not_friends.2_8_1",    
  "Not_friends.2_9_1","Not_friends.2_10_1",
 "StartDate","EndDate",
  "Status","IPAddress",            
  "Progress","Duration..in.seconds.",
  "Finished","RecordedDate",         
  "ResponseId","RecipientLastName",    
  "RecipientFirstName","RecipientEmail",       
  "ExternalReference","LocationLatitude",     
  "LocationLongitude","DistributionChannel",  
  "UserLanguage","parent_consent",       
  "location","age_check") )
 
dim(df) 
names(df) 

anon.df <- df 

anon.df <- anon.df[which(anon.df$child_age !=7),]
anon.df <- anon.df[which(!is.na(anon.df$child_age)),]

anon.df <- create_composite_variable_panel(anon.df)

anon.df <- select(anon.df,!c("UCLA_loneliness_1",         "UCLA_loneliness_2",        
 "UCLA_loneliness_3",         "UCLA_loneliness_4",        
 "GAD2_1"           ,         "GAD2_2",                   
 "PHQ2_1"           ,         "PHQ2_2",                   
 "SCI12a"           ,         "SCI12b",                   
 "Perceived_Stress_1",        "Perceived_Stress_2",       
 "Perceived_Stress_3",        "Perceived_Stress_4",       
 "Perceived_Stress_5",        "Perceived_Stress_6",       
 "Eustress_Scale_1" ,         "Eustress_Scale_2",         
 "Eustress_Scale_3" ,         "Eustress_Scale_4",         
 "Eustress_Scale_5"  ,        "Eustress_Scale_6" ,
 "Fam_Aff_Car"      ,         "Fam_aff_bed" ,             
  "Fam_Aff_comp"    ,          "Fam_Aff_Holl",             
  "Fam_Aff_Bath"    ,          "Fam_Aff_Dish" ))

# anon.df <- anon.df %>%
#   mutate(Identity = dplyr::recode(Identity,
#                                   `1` = "Boy",
#                                   `2` = "Girl",
#                                   `3` = "Trans"))


anon.df$gender <- factor(anon.df$Identity,
                      levels = c(1, 2, 3),
                      labels = c("Boy", "Girl", "Trans"))
table(anon.df$gender)
anon.df$Identity <- NULL
# anon.df$Disability <- factor(anon.df$Disability, levels = 1:3, labels = c("Yes",
#                                                                           "No",
#                                                                           "Prefer not to say"))
# 
# anon.df$Ethnicity <- factor(as.integer(anon.df$Ethnicity), levels = 1:9, labels = c("White Scot/Brit",
#                                                                                     "White other",
#                                                                                     "Asian Scot/Brit",
#                                                                                     "Asian other",
#                                                                                     "Black Scot/Brit",
#                                                                                     "Black other",
#                                                                                     "Mixed ethnic Scot/Brit",
#                                                                                     "Mixed other",
#                                                                                     "Other"))
# 
# ###Need coded once responses are full
# anon.df$Disability_info[!is.na(anon.df$Disability_info)]

####Create autism variable
anon.df$asd <- 2
#anon.df$asd[is.na(anon.df$Disability)] <- NA
anon.df$asd[grepl("auti",anon.df$Disability_info)]  <- 1
anon.df$asd[grepl("Auti",anon.df$Disability_info)]  <- 1
anon.df$asd[grepl("AUSTI",anon.df$Disability_info)] <- 1
table(anon.df$asd)

anon.df$asd      <- factor(as.integer(anon.df$asd), levels = 1:2, labels = c("Yes","No"))


anon.df$Ethnicity_other[!is.na(anon.df$Ethnicity_other)]

anon.df$Ethnicity_other <- NULL
anon.df$Disability_info <- NULL


names(anon.df)
anon.df$child_consent <- NULL
anon.df$end_date <- NULL
anon.df$end_time <- NULL

table(anon.df$ses_high_earner)
anon.df$ses_high_earner <- as.factor(anon.df$ses_high_earner)

imp <- mice(anon.df, maxit=0, print=F)
imp$method # Fix up some missing equations
imp$loggedEvents

#imp$formulas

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
    method = "spearman"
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

imps  <- 60 #################this should be 100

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

pdf(paste0("<INSERT YOUR LOCAL DIRECTORY HERE>/panel_imputed_data_iteration_plot.pdf"))
plot(imputed_data)
dev.off()

pdf(paste0("<INSERT YOUR LOCAL DIRECTORY HERE>","/panel_imputed_data_variables_plot.pdf"))
for (var in colnames(imputed_data$data)[c( 2:dim(imputed_data$data)[2])] 
){
  
  print(densityplot(imputed_data, as.formula(paste0("~ ", var,"| .imp"))) ) # blue is observed, red is imputed
}
dev.off()

###Save imputed datasets
save(
  imputed_data,
  file = paste0("<INSERT YOUR LOCAL DIRECTORY HERE>",
                Sys.Date(),"_",
                iters,"_iters_",
                imps,"_imputations.rdata"
  )
)


# #Can load the object if needs to be 
# library(rio)
# imputed_data <- import()
# imps  <- 100 #################this should be 100

# # #just checking out for one imp data and seems right 
# output.df <- complete(imputed_data,1)
#

# write.csv(output.df, paste0("<INSERT YOUR LOCAL DIRECTORY HERE>",
#                              Sys.Date(),"_",
#                              iters,"_iters_",
#                              "imputation_1.csv"
#  ))

# 
##Save individual datasets for developing code on a single imputation
for (i in 1:imps){
  output.df <- complete(imputed_data,i)
  write.csv(output.df, paste0("<INSERT YOUR LOCAL DIRECTORY HERE>"/"1470_SOCITS_school_panel_imp_",i,".csv"),row.names = FALSE
)
}
