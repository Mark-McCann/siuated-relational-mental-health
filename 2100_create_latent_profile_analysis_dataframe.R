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

sel_imp<-1 # ##decide which raw or imputed dataset to include
#sel_imp<-"raw"

if(is.numeric(sel_imp)){

  df <- read.csv(paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_imp_",sel_imp,".csv"))

}else{

  df<-read.csv(paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_raw.csv"))

}

############################

##run the LPA for any number of different measures

##check if we have a default measure...

if(sel_measure==""){

  sel_measure<-"stress"
  #sel_measure <- "loneliness"  
  
}

#sel_measure<-"stress"

#sel_measure <- "loneliness"

measure.df <- df %>% dplyr::select("socits_ID", grep(paste0(sel_measure,".s"), names(df)))

dim(measure.df)
measure.df <- na.omit(measure.df)
dim(measure.df)

inc_socitsID<-measure.df$socits_ID ##make a record of which individuals are included

measure.df$socits_ID<-NULL ##and then get rid of the socits_ID column

measureBIC <- mclustBIC(measure.df, G=1:10)

#View(df)

summary(measureBIC)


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
#jay:just checking the modelsummary 
summary(measureBIC)

 modname4  <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][1]
 numprofs4 <- strsplit(names(summary(measureBIC)[1]), ",")[[1]][2]
 mod3 <- Mclust(measure.df, modelNames = modname4, G = numprofs4, x = measureBIC)
# 
summary(mod1)
summary(mod2)
summary(mod3)
#summary(mod4)
##Some diagnostics recommended in paper below
#  https://link.springer.com/chapter/10.1007/978-3-031-54464-4_9
# boot <- MclustBootstrap(mod1, type = "bs",nboot = 5)
# 
# pdf("bootstrap estimates check for LPA.pdf")
# plot(boot, what = "mean", conf.level = 0.95)
# dev.off()
# 
# boot.summ <- summary(boot, what = "ci")
# 
# means <- means |>
#   add_column(lower = as.vector(boot.summ$mean[1,,]),
#              upper = as.vector(boot.summ$mean[2,,]))


EntropyGMM(mod1)
EntropyGMM(mod2)
EntropyGMM(mod3)

#####Gives the normalised entropy ranging from 0-1
norm_entropy <- function(model, data) {
  raw_entropy <- EntropyGMM(model)
  n <- nrow(data)
  k <- length(unique(model$classification))
  1 - (raw_entropy / (n * log(k)))
}

norm_entropy(mod1, measure.df) 
norm_entropy(mod2, measure.df) 
norm_entropy(mod3, measure.df) 



# ent.check.run <- mclustBIC(measure.df, G=2)
# ecmodname  <- strsplit(names(summary(ent.check)[1]), ",")[[1]][1]
# ent.check  <- Mclust(measure.df, modelNames = ecmodname, G = 2, x = ent.check.run)
# 
# EntropyGMM(ent.check)


#pdf(paste0("Density plot for ",modname1," with ",numprofs1," profiles.pdf"))
#plot(mod1, what  =  "density", type = "persp")
#dev.off()

preds1 <- predict(mod1, measure.df )
preds2 <- predict(mod2, measure.df )
preds3 <- predict(mod3, measure.df )


LPA.df <- data.frame(socits_ID = inc_socitsID, 
                     class_mod1 = preds1$classification,
                     class_mod2 = preds2$classification,
                     class_mod3 = preds3$classification)

names(LPA.df)<-c("socits_ID", paste0(sel_measure,"_LPA_mod1"), paste0(sel_measure,"_LPA_mod2"), 
                 paste0(sel_measure,"_LPA_mod3"))


df<-merge(df, LPA.df, all.x = T)


############################

# ##save the data
# 
# if(is.numeric(sel_imp)){
#   
#   file_name<-paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv")
#   
#   write.csv(df, file_name, row.names = F)
#   
# }else{
#   
#   file_name<-paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv")
#   
#   write.csv(df, file_name, row.names = F)
#   
# }

##save the data

if(is.numeric(sel_imp)){
  
  file_name<-paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_imp_",sel_imp,".csv")
  
  write.csv(df, file_name, row.names = F)
  
}else{
  
  file_name<-paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_raw.csv")
  
  write.csv(df, file_name, row.names = F)
  
}


# to get the network data set for ERGM model
library(openxlsx)
path <- "Add your location"
file <- paste0(path, "/2100_SOCITS_school_3_time_1_raw_cbounded.xlsx")
network.df <- read.xlsx(file)
network.df<- network.df %>% select(socits_ID,school_year2 , matches(".*hidden_ID$"))
names(network.df)
table(network.df$school_year2)
sel_imp<-1 # ##decide which raw or imputed dataset to include
#sel_imp<-"raw"

if(is.numeric(sel_imp)){
  
  df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_imp_",sel_imp,".csv"))
  
}else{
  
  df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_raw.csv"))
}
names(df)
df<- df%>% select(-matches(".*hidden_ID$"))
names(df)

df<- left_join(df, network.df, by= "socits_ID")


if(is.numeric(sel_imp)){
  
  file_name<-paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_bounded_imp_",sel_imp,".csv")
  
  write.csv(df, file_name, row.names = F)
  
}else{
  
  file_name<-paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_bounded_raw.csv")
  
  write.csv(df, file_name, row.names = F)
  
}