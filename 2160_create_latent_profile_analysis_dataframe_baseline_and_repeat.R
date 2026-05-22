#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw for baseline and repeat data 
##1400 needs to be run for imputed data

##PURPOSE

##Run the latent profile analysis on the situational data, adding the different group memberships to the main dataframe
##this is run for the two timepoints(for baseline and repeat data )

##INPUT

##The main data frame

##OUTPUT

##An additional column for each LPA group

# This script is based on Will Hipson's LPA blog

#https://willhipson.netlify.app/post/latent-profile/latent-profile/

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

##load in the data

sel_imp<-1#"raw" ##decide which raw or imputed dataset to include
dataframe_loc<-"INSERT YOUR FOLDER LOCATION HERE"
if(is.numeric(sel_imp)){
  
  df <- read.csv(paste0(dataframe_loc,"/1560_SOCITS_school_baseline_repeat_imp_",sel_imp,".csv"))
  
  t1.df<-read.csv(paste0(dataframe_loc,"/1560_SOCITS_school_baseline_repeat_imp_",sel_imp,".csv"))
  
  
}else{
  
  df<-read.csv(paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}

# 
#anon_data_file<-paste0(dataframe_loc,"/1100_all_anon_responses_school_",school_id,"_time_",timepoint,".csv")
# not required for baseline and repeat 
# t2_inds.df <- read.csv(paste0(dataframe_loc,"/1550_SOCITS_school_baseline_repeat_imp_",sel_imp,".csv"))
# 
# t1_inds<-t1.df$socits_ID
# 
# t2_inds<-t2_inds.df$socits_ID

############################

# ##run the LPA for any number of different measures
# 
# ##check if we have a default measure... and the code is working 
# sel_measure<-"stress"
# 
# #sel_measure <- "loneliness"
# 
# measure.df <- df %>% dplyr::select("socits_ID", grep(paste0(sel_measure,".s"), names(df)))
# all_na_cols <- sapply(measure.df, function(x) all(is.na(x)))
# measure.df <- measure.df[, !all_na_cols]
# 
# dim(measure.df)
# measure.df <- na.omit(measure.df)
# dim(measure.df)
# 
# inc_socitsID<-measure.df$socits_ID ##make a record of which individuals are included
# 
# measure.df$socits_ID<-NULL ##and then get rid of the socits_ID column
# 
# measureBIC <- mclustBIC(measure.df, G=1:10)
# 
# #View(df)
# 
# summary(measureBIC)


poss_measures<-c("stress", "loneliness")
sel_measure<-"loneliness"
both_times_measure.df <- df %>% dplyr::select("socits_ID", grep(paste0(sel_measure,".s"), names(df)))

measure.df<-both_times_measure.df %>% dplyr::select("socits_ID", grep("_baseline", names(both_times_measure.df)))

all_na_cols <- sapply(measure.df, function(x) all(is.na(x)))
measure.df <- measure.df[, !all_na_cols]
measure.df <- measure.df %>% select(-which(names(measure.df) == "loneliness.s24_baseline"))

dim(measure.df)
measure.df <- na.omit(measure.df)
dim(measure.df)

inc_socitsID<-measure.df$socits_ID ##make a record of which individuals are included

measure.df$socits_ID<-NULL ##and then get rid of the socits_ID column

measureBIC <- mclustBIC(measure.df, G=1:10)

#View(df)

plot(measureBIC)

# EVI relates to the characteristics of the eigen-decompositions

# Model Distribution Volume Shape Orientation
# EII Spherical Equal Equal -
# VII I Spherical Variable Equal -
# EEI Diagonal Equal Equal Coordinate axes
# VEI Diagonal Variable Equal Coordinate axes
# EVI Diagonal Equal Variable Coordinate axes
# VVI Diagonal Variable Variable Coordinate axes
# EEE Ellipsoidal Equal Equal Equal
# EVE Ellipsoidal Equal Variable Equal
# VEE Ellipsoidal Variable Equal Equal
# VVE Ellipsoidal Variable Variable Equal
# EEV Ellipsoidal Equal Equal Variable
# VEV Ellipsoidal Variable Equal Variable
# EVV Ellipsoidal Equal Variable Variable
# VVV Ellipsoidal Variable Variable Variable

summary(measureBIC)
modname1  <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][1]
numprofs1 <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][2]
modname2  <- strsplit(names(summary(measureBIC)[2]), ",")[[1]][1]
numprofs2 <- strsplit(names(summary(measureBIC)[2]), ",")[[1]][2]
modname3  <- strsplit(names(summary(measureBIC)[3]), ",")[[1]][1]
numprofs3 <- strsplit(names(summary(measureBIC)[3]), ",")[[1]][2]

mod1 <- Mclust(measure.df, modelNames = modname1, G = numprofs1, x = measureBIC)
mod2 <- Mclust(measure.df, modelNames = modname2, G = numprofs2, x = measureBIC)
mod3 <- Mclust(measure.df, modelNames = modname3, G = numprofs3, x = measureBIC)
###Check with other fit stat
measureICL <- mclustICL(measure.df)
plot(measureICL)
summary(measureICL)

# ###Many low cell counts in T2 - fit 5 class model
measureBIC <- mclustBIC(measure.df, G=5)
summary(measureBIC)

modname4  <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][1]
numprofs4 <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][2]
mod3 <- Mclust(measure.df, modelNames = modname4, G = numprofs4, x = measureBIC)
#
summary(mod1)
summary(mod2)
summary(mod3)
#summary(mod4)


# pdf(paste0("Density plot for ",modname1," with ",numprofs1," profiles.pdf"))
# plot(mod1, what  =  "density", type = "persp")
# dev.off()

preds1 <- predict(mod1, measure.df )
preds2 <- predict(mod2, measure.df )
preds3 <- predict(mod3, measure.df )


LPA1.df <- data.frame(socits_ID = inc_socitsID,
                     class_mod1 = preds1$classification,
                     class_mod2 = preds2$classification,
                     class_mod3 = preds3$classification)

names(LPA1.df)<-c("socits_ID", paste0(sel_measure,"_LPA_mod1_baseline"), paste0(sel_measure,"_LPA_mod2_baseline"),
                 paste0(sel_measure,"_LPA_mod3_baseline"))


df<-merge(df, LPA1.df, all.x = T)



# for (sel_measure in poss_measures) {
#   
#   both_times_measure.df <- df %>% dplyr::select("socits_ID", grep(paste0(sel_measure,".s"), names(df)))
#   
#   measure.df<-both_times_measure.df %>% dplyr::select("socits_ID", grep("_baseline", names(both_times_measure.df)))
#   
#   all_na_cols <- sapply(measure.df, function(x) all(is.na(x)))
#   measure.df <- measure.df[, !all_na_cols]
#    
#   dim(measure.df)
#   measure.df <- na.omit(measure.df)
#   dim(measure.df)
#   
#   inc_socitsID<-measure.df$socits_ID ##make a record of which individuals are included
#   
#   measure.df$socits_ID<-NULL ##and then get rid of the socits_ID column
#   
#   measureBIC <- mclustBIC(measure.df, G=1:10)
#   
#   #View(df)
#   
#   plot(measureBIC)
#   
#   # EVI relates to the characteristics of the eigen-decompositions 
#   
#   # Model Distribution Volume Shape Orientation
#   # EII Spherical Equal Equal -
#   # VII I Spherical Variable Equal -
#   # EEI Diagonal Equal Equal Coordinate axes
#   # VEI Diagonal Variable Equal Coordinate axes
#   # EVI Diagonal Equal Variable Coordinate axes
#   # VVI Diagonal Variable Variable Coordinate axes
#   # EEE Ellipsoidal Equal Equal Equal
#   # EVE Ellipsoidal Equal Variable Equal
#   # VEE Ellipsoidal Variable Equal Equal
#   # VVE Ellipsoidal Variable Variable Equal
#   # EEV Ellipsoidal Equal Equal Variable
#   # VEV Ellipsoidal Variable Equal Variable
#   # EVV Ellipsoidal Equal Variable Variable
#   # VVV Ellipsoidal Variable Variable Variable
#   
#   summary(measureBIC)
#   modname1  <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][1]
#   numprofs1 <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][2]
#   modname2  <- strsplit(names(summary(measureBIC)[2]), ",")[[1]][1]
#   numprofs2 <- strsplit(names(summary(measureBIC)[2]), ",")[[1]][2]
#   modname3  <- strsplit(names(summary(measureBIC)[3]), ",")[[1]][1]
#   numprofs3 <- strsplit(names(summary(measureBIC)[3]), ",")[[1]][2]
#   
#   mod1 <- Mclust(measure.df, modelNames = modname1, G = numprofs1, x = measureBIC)
#   mod2 <- Mclust(measure.df, modelNames = modname2, G = numprofs2, x = measureBIC)
#   mod3 <- Mclust(measure.df, modelNames = modname3, G = numprofs3, x = measureBIC)
#   ###Check with other fit stat
#   measureICL <- mclustICL(measure.df)
#   plot(measureICL)
#   summary(measureICL)
#   
#   # ###Many low cell counts in T2 - fit 5 class model
#   measureBIC <- mclustBIC(measure.df, G=5)
#   
#   
#   modname4  <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][1]
#   numprofs4 <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][2]
#   mod3 <- Mclust(measure.df, modelNames = modname4, G = numprofs4, x = measureBIC)
#   # 
#   summary(mod1)
#   summary(mod2)
#   summary(mod3)
#   #summary(mod4)
#   
#   
#   # pdf(paste0("Density plot for ",modname1," with ",numprofs1," profiles.pdf"))
#   # plot(mod1, what  =  "density", type = "persp")
#   # dev.off()
#   
#   preds1 <- predict(mod1, measure.df )
#   preds2 <- predict(mod2, measure.df )
#   preds3 <- predict(mod3, measure.df )
#   
#   
#   LPA.df <- data.frame(socits_ID = inc_socitsID, 
#                        class_mod1 = preds1$classification,
#                        class_mod2 = preds2$classification,
#                        class_mod3 = preds3$classification)
#   
#   names(LPA.df)<-c("socits_ID", paste0(sel_measure,"_LPA_mod1_time_1"), paste0(sel_measure,"_LPA_mod2_time_1"), 
#                    paste0(sel_measure,"_LPA_mod3_time_1"))
#   
#   
#   df<-merge(df, LPA.df, all.x = T)
#   
#   
# }


# for (sel_measure in poss_measures) {
#   
#   both_times_measure.df <- df %>% dplyr::select("socits_ID", grep(paste0(sel_measure,".s"), names(df)))
#   
#   measure.df<-both_times_measure.df %>% dplyr::select("socits_ID", grep("_repeat", names(both_times_measure.df))) %>% 
#     filter(socits_ID %in% t2_inds)
#   
#   dim(measure.df)
#   measure.df <- na.omit(measure.df)
#   dim(measure.df)
#   
#   inc_socitsID<-measure.df$socits_ID ##make a record of which individuals are included
#   
#   measure.df$socits_ID<-NULL ##and then get rid of the socits_ID column
#   
#   measureBIC <- mclustBIC(measure.df, G=1:10)
#   
#   #View(df)
#   
#   plot(measureBIC)
#   
#   # EVI relates to the characteristics of the eigen-decompositions 
#   
#   # Model Distribution Volume Shape Orientation
#   # EII Spherical Equal Equal -
#   # VII I Spherical Variable Equal -
#   # EEI Diagonal Equal Equal Coordinate axes
#   # VEI Diagonal Variable Equal Coordinate axes
#   # EVI Diagonal Equal Variable Coordinate axes
#   # VVI Diagonal Variable Variable Coordinate axes
#   # EEE Ellipsoidal Equal Equal Equal
#   # EVE Ellipsoidal Equal Variable Equal
#   # VEE Ellipsoidal Variable Equal Equal
#   # VVE Ellipsoidal Variable Variable Equal
#   # EEV Ellipsoidal Equal Equal Variable
#   # VEV Ellipsoidal Variable Equal Variable
#   # EVV Ellipsoidal Equal Variable Variable
#   # VVV Ellipsoidal Variable Variable Variable
#   
#   summary(measureBIC)
#   modname1  <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][1]
#   numprofs1 <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][2]
#   modname2  <- strsplit(names(summary(measureBIC)[2]), ",")[[1]][1]
#   numprofs2 <- strsplit(names(summary(measureBIC)[2]), ",")[[1]][2]
#   modname3  <- strsplit(names(summary(measureBIC)[3]), ",")[[1]][1]
#   numprofs3 <- strsplit(names(summary(measureBIC)[3]), ",")[[1]][2]
#   
#   mod1 <- Mclust(measure.df, modelNames = modname1, G = numprofs1, x = measureBIC)
#   mod2 <- Mclust(measure.df, modelNames = modname2, G = numprofs2, x = measureBIC)
#   mod3 <- Mclust(measure.df, modelNames = modname3, G = numprofs3, x = measureBIC)
#   ###Check with other fit stat
#   measureICL <- mclustICL(measure.df)
#   plot(measureICL)
#   summary(measureICL)
#   
#   # ###Many low cell counts in T2 - fit 5 class model
#   measureBIC <- mclustBIC(measure.df, G=5)
#   
#   
#   modname4  <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][1]
#   numprofs4 <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][2]
#   mod3 <- Mclust(measure.df, modelNames = modname4, G = numprofs4, x = measureBIC)
#   # 
#   summary(mod1)
#   summary(mod2)
#   summary(mod3)
#   #summary(mod4)
#   
#   
#   # pdf(paste0("Density plot for ",modname1," with ",numprofs1," profiles.pdf"))
#   # plot(mod1, what  =  "density", type = "persp")
#   # dev.off()
#   
#   preds1 <- predict(mod1, measure.df )
#   preds2 <- predict(mod2, measure.df )
#   preds3 <- predict(mod3, measure.df )
#   
#   
#   LPA.df <- data.frame(socits_ID = inc_socitsID, 
#                        class_mod1 = preds1$classification,
#                        class_mod2 = preds2$classification,
#                        class_mod3 = preds3$classification)
#   
#   names(LPA.df)<-c("socits_ID", paste0(sel_measure,"_LPA_mod1_time_2"), paste0(sel_measure,"_LPA_mod2_time_2"), 
#                    paste0(sel_measure,"_LPA_mod3_time_2"))
#   
#   
#   df<-merge(df, LPA.df, all.x = T)
#   
#   
# }

aggregate(df, by = list(class = df$stress_LPA_mod1_time_1), FUN = mean, na.rm = TRUE)


############################

##save the data

file_name<-paste0(dataframe_loc,"/2160_SOCITS_school_basline_repeat_imp_",sel_imp,".csv")

write.csv(df, file_name, row.names = F)




