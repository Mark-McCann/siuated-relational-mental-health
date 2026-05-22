#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
## needs to be run for imputed data

##PURPOSE
#To get a matrix of negative aggregates of ties in all situations included 
##

##INPUT

##The main data frame from 2160 code file
##OUTPUT
#Matrix of negative aggregates of ties in all situations included 

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

##load in the data

sel_imp<-1#"raw" ##decide which raw or imputed dataset to include
dataframe_loc<-"INSERT FOLDER LOCATION HERE"
if(is.numeric(sel_imp)){
  
  df <- read.csv(paste0(dataframe_loc,"/2160_SOCITS_school_basline_repeat_imp_",sel_imp,".csv"))
  
}else{
  
  df<-read.csv(paste0(dataframe_loc,"/1500_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}

# Define patterns you want to match in column names
prefixes <- c( "Not_friends_", "Whoelse_")
patterns <- paste0(prefixes, ".*_baseline")
# Collapse into a regex string
regex_pattern <- paste(patterns, collapse = "|")

# Select all matching columns
network_dataframe <- df %>% select(socits_ID, matches(regex_pattern))
negative_ties<- network_dataframe%>% select(socits_ID, matches("Not_friends_")) %>% arrange(socits_ID)
situated_network<- network_dataframe%>% select(socits_ID, matches("Whoelse_")) %>% arrange(socits_ID)

# Create the new column
situated_network$negative_aggregated_ties <- sapply(1:nrow(situated_network), function(i) {
  # Extract values from row i
  neg_row <- as.character(unlist(negative_ties[i, -1]))
  sit_row <- as.character(unlist(situated_network[i, -c(1, ncol(situated_network))]))
  
  # Explicitly drop NA or blank strings
  neg_row <- neg_row[!is.na(neg_row) & neg_row != ""]
  sit_row <- sit_row[!is.na(sit_row) & sit_row != ""]
  
  # Count how many situated people are in the not friends list
  sum(sit_row %in% neg_row)
})

#To check the matrix 
situated_network

#Only 1 person with aggregated ties found 
