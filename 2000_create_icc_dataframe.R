#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##PURPOSE

##Generate the intra-class correlation matrices for the situational responses

##INPUT

##The main data frame

##OUTPUT

##A dataframe of the intra-class correlation matrix for the selected data

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

#source("0000_code_header.R")
source("0001_code_header.R") # for panel data 
############################

##load in the data

##first the raw data

# if(is.numeric(sel_imp)){
#   
#   df <- read.csv(paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
#   
# }else{
# 
#   df<-read.csv(paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
# 
# }

#sel_imp <-"raw"
# sel_imp <- 1
# 
# if(is.numeric(sel_imp)){
#   
#   df <- read.csv(paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_imp_",sel_imp,".csv"))
#   
# }else{
#   
#   df<-read.csv(paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_raw.csv"))
#   
# }
df<- read.csv(paste0(dataframe_loc,"/1470_SOCITS_school_panel_timepoint_1_num_imp_1.csv"))
##and the situations

#sel_measure <- "stress"
#situations.df <- df %>% dplyr::select("socits_ID", grep(paste0(sel_measure,".s"), names(df))) # to get only ICC of Stress 
situations.df <- df %>% dplyr::select("socits_ID", grep(paste(rating_names$Measure, collapse = "_s|"), names(df))) # to get the ICC situtaions 

############################
# Initialize a data frame for the intraclass correlations (nrow = # ratings)
# Extract situation names (from column names)



  



# Initialize a data frame for the intraclass correlations (nrow = # ratings)
icc <- data.frame(matrix(ncol = 3, nrow = length(rating_names$Measure)))
names(icc) <- c("rating", "ICC2", "ICC2k")
icc$rating <- rating_names$Measure

n_partic<-length(situations.df$socits_ID)

situations.df$socits_ID<-NULL ##remove the participant IDs to avoid messing up separating out each rating in the following loop

for (rating in 1:no_ratings) {
  
  sel_rating<-rating_names$Measure[rating]
  
  # Create a temporary data frame that contains the data for the current rating, so that participants are in the columns.  
  current_ratings <- situations.df %>% dplyr::select(grep(paste(sel_rating,collapse = "_s|"), 
                                                              names(situations.df)))
  
  print(names(current_ratings)) ##a sense check that the loop's working
  
  no_situations_per_rating<-ncol(current_ratings)
  
  # Now transpose the temporary data frame, so that it is appropriate for ICC() from the psych package.
  #    ICC requires that the data frame containing ratings be transposed, with participants as the columns.
  #    The t() function in r won't work because it produces a matrix of factors in the columns, which ICC() won't accept.
  #    So the transposed data frame must be created column by column using the for loop below.
  #    First, initialize an empty data frame to contain the transposed data, t_df_ratings.
  #    Second, in the for loop, create the new column name for each participant and write in the numeric data.
  #    Note the importance of using as.numeric() in the transposition.
  
  t_current_ratings <- data.frame(matrix(ncol = n_partic, nrow = no_situations_per_rating))
  
  for (i1 in 1:n_partic) {
    t_current_ratings[, i1] <- as.numeric(current_ratings[i1,])
  }
  
  # Compute the intraclass correlation using ICC() from the psych package (participants judging situations)
  #    Note that the one relevant to us is ICC2, with a random sample of k judges rating all item.
  #    Also relevant is ICC2k, which gives the reliability of the means, bearing on how the unreliability of the mean ratings
  #       attenuates oprediction.
  
  ##Note: there is a possible error here, where the Matrix package needs to take a certain form.  I found that uninstalling, and then reinstalling the package seemed to solve this
  
  icc_results <- ICC(t_current_ratings)
  
  # Store ICC2 and ICC2k in the icc() data frame
  icc[rating,2] <- round(icc_results$results[2,2], 2)
  icc[rating,3] <- round(icc_results$results[5,2], 2)
  
  # End of the main rating loop
  
}


#########

##save the icc

#icc_file<-paste0(dataframe_loc,"/2000_icc_school_",school_id,"_time_",timepoint,".csv")
#icc_file<-paste0(dataframe_loc,"/2000_icc_school_",school_id,"_time_",timepoint,"_raw_num",".csv")
icc_file<-("/2000_icc_school_panel_num.csv")
write.csv(icc, icc_file)













