#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##PURPOSE

##Run the latent profile analysis on the situational data, adding the different group memberships to the main dataframe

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

if(is.numeric(sel_imp)){
  
  df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
  
}else{
  
  df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}


############################

##run the LPA for any number of different measures

##check if we have a default measure...

sel_measure_1<-"stress"
sel_measure_2<-"frequent"

###########################################################

##add a measure of frequency x stress

both_measure.df <- df %>% dplyr::select("socits_ID", grep(paste0(sel_measure_1,".s"), names(df)), 
                                        grep(paste0(sel_measure_2,".s"), names(df)))


both_measure_long<-both_measure.df %>% gather(key="measure", value="value", !socits_ID)

both_measure_long[,4:5]<-str_split_fixed(both_measure_long$measure, fixed("."), 2)#fixed = T)

both_measure_long$measure<-NULL

both_measure.df<-both_measure_long %>% spread(key="V4", value="value") %>% 
  mutate(stress_frequent=stress*frequent) %>% filter(!is.na(stress_frequent)) %>% mutate(V5=paste0("stress_frequent.",V5))

both_measure.df$frequent<-NULL
both_measure.df$stress<-NULL

measure.df<-both_measure.df %>% spread(key="V5", value="stress_frequent")

###########################################################

df <- merge(df, measure.df, by="socits_ID")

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


LPA.df <- data.frame(socits_ID = inc_socitsID, 
                     class_mod1 = preds1$classification,
                     class_mod2 = preds2$classification,
                     class_mod3 = preds3$classification)

names(LPA.df)<-c("socits_ID", paste0(sel_measure_1,"_",sel_measure_2,"_LPA_mod1"), paste0(sel_measure_1,"_",sel_measure_2,"_LPA_mod2"), 
                 paste0(sel_measure_1,"_",sel_measure_2,"_LPA_mod3"))


df<-merge(df, LPA.df, all.x = T)


############################

##save the data

if(is.numeric(sel_imp)){
  
  file_name<-paste0(dataframe_loc,"/2110_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv")
  
  write.csv(df, file_name, row.names = F)
  
}else{
  
  file_name<-paste0(dataframe_loc,"/2110_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv")
  
  write.csv(df, file_name, row.names = F)
  
}



