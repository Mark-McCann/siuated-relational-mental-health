#########################

##REQUIRED SCRIPTS TO BE RUN

##All scripts smaller than 1400 if only using raw
##1450 needs to be run for imputed data

##PURPOSE

##Take the anonymised raw and imputed data and generate the composite variables for any scales of interest
##across two timepoints.  
##We then also update the factors of any unsituated responses to give them text labels.

##INPUT

##The anonymised raw and imputed data frames

##OUTPUT

##The anonymised raw and imputed data frames with the additional composite variables and updated unsituated scale factors

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################


# Function to reverse code specific variables
reverse_code <- function(data, cols) {
  reversed_mapping <- c("1" = "5", "2" = "4", "3" = "3", "4" = "2", "5" = "1")
  for (col in cols) {
    data[[col]] <- as.integer(reversed_mapping[data[[col]]])
  }
  return(data)
}

# Reverse code the relevant variables in each imputed dataset
base_cols_to_reverse <- c("Perceived_Stress_2", "Perceived_Stress_4", "Perceived_Stress_6", "Stigma_scale_2", "Stigma_scale_4")

cols_to_reverse<-c(paste0(base_cols_to_reverse, "_baseline"), paste0(base_cols_to_reverse, "_repeat"))

#imp1 <- reverse_code(imp1, cols_to_reverse)
# imp2 <- reverse_code(imp2, cols_to_reverse)
# imp3 <- reverse_code(imp3, cols_to_reverse)
# 
# head(imp1$Stigma_scale_2_baseline)


# Function to create composite variables for imputed datasets

create_composite_variable_baseline <- function(data) {
  #### Create Stigma_total variable###
  data$Stigma_total_baseline <- rowSums(data[, c("Stigma_scale_1_baseline", "Stigma_scale_2_baseline", "Stigma_scale_3_baseline", 
                                               "Stigma_scale_4_baseline", "Stigma_scale_5_baseline", "Stigma_scale_6_baseline")])
  
  
  #### Loneliness_total ####
  data$Loneliness_total_baseline <- rowSums(data[, c("UCLA_loneliness_1_baseline", "UCLA_loneliness_2_baseline", "UCLA_loneliness_3_baseline", 
                                                   "UCLA_loneliness_4_baseline")])
  #### GAD total ####
  data$generalised_anxiety_Total_baseline <- rowSums(data[, c("GAD2_1_baseline", "GAD2_2_baseline")])
  #### PHQ total ####
  data$depression_Total_baseline <- rowSums (data[, c("PHQ2_1_baseline", "PHQ2_2_baseline")])
  
  # SCI12 / sleep total
  data$sleep_12_total_baseline <- rowSums (data[, c("SCI12a_baseline", "SCI12b_baseline")])
  
  ##General wellbeing total
  
  data$general_mental_health_baseline<-rowSums (data[, c("generalised_anxiety_Total_baseline", "depression_Total_baseline", 
                                                       "sleep_12_total_baseline")])
  
  #### Perceived Stress Scale ####
  data$Perceived_Stress_Total_baseline <- rowSums(data [, c("Perceived_Stress_1_baseline", "Perceived_Stress_2_baseline", "Perceived_Stress_3_baseline",
                                                          "Perceived_Stress_4_baseline", "Perceived_Stress_5_baseline", "Perceived_Stress_6_baseline")])
  
  # Eustress Scale
  data$Eustress_total_baseline <- rowSums (data [, c("Eustress_Scale_1_baseline", "Eustress_Scale_2_baseline", "Eustress_Scale_3_baseline",
                                                   "Eustress_Scale_4_baseline", "Eustress_Scale_5_baseline", "Eustress_Scale_6_baseline")])
  
  # Family Affluence
  # **check scoring of FAS**
  data$family_affluence_total_baseline <- rowSums (data [, c ("Fam_Aff_Car_baseline", "Fam_aff_bed_baseline", "Fam_Aff_comp_baseline", "Fam_Aff_Holl_baseline", "Fam_Aff_Bath_baseline",
                                                            "Fam_Aff_Dish_baseline")])
  
  return(data)
}

########################

create_composite_variable_repeat <- function(data) {
  #### Create Stigma_total variable###
  data$Stigma_total_repeat <- rowSums(data[, c("Stigma_scale_1_repeat", "Stigma_scale_2_repeat", "Stigma_scale_3_repeat", 
                                               "Stigma_scale_4_repeat", "Stigma_scale_5_repeat", "Stigma_scale_6_repeat")])
  
  
  #### Loneliness_total ####
  data$Loneliness_total_repeat <- rowSums(data[, c("UCLA_loneliness_1_repeat", "UCLA_loneliness_2_repeat", "UCLA_loneliness_3_repeat", 
                                                   "UCLA_loneliness_4_repeat")])
  #### GAD total ####
  data$generalised_anxiety_Total_repeat <- rowSums(data[, c("GAD2_1_repeat", "GAD2_2_repeat")])
  #### PHQ total ####
  data$depression_Total_repeat <- rowSums (data[, c("PHQ2_1_repeat", "PHQ2_2_repeat")])
  
  # SCI12 / sleep total
  data$sleep_12_total_repeat <- rowSums (data[, c("SCI12a_repeat", "SCI12b_repeat")])
  
  ##General wellbeing total
  
  data$general_mental_health_repeat<-rowSums (data[, c("generalised_anxiety_Total_repeat", "depression_Total_repeat", 
                                                       "sleep_12_total_repeat")])
  
  #### Perceived Stress Scale ####
  data$Perceived_Stress_Total_repeat <- rowSums(data [, c("Perceived_Stress_1_repeat", "Perceived_Stress_2_repeat", "Perceived_Stress_3_repeat",
                                                          "Perceived_Stress_4_repeat", "Perceived_Stress_5_repeat", "Perceived_Stress_6_repeat")])
  
  # Eustress Scale
  data$Eustress_total_repeat <- rowSums (data [, c("Eustress_Scale_1_repeat", "Eustress_Scale_2_repeat", "Eustress_Scale_3_repeat",
                                                   "Eustress_Scale_4_repeat", "Eustress_Scale_5_repeat", "Eustress_Scale_6_repeat")])
  
  # Family Affluence
  # **check scoring of FAS**
  data$family_affluence_total_repeat <- rowSums (data [, c ("Fam_Aff_Car_repeat", "Fam_aff_bed_repeat", "Fam_Aff_comp_repeat", "Fam_Aff_Holl_repeat", "Fam_Aff_Bath_repeat",
                                                            "Fam_Aff_Dish_repeat")])
  
  return(data)
}

######################

# Apply the function to each dataset using lapply

# imp1 <- data.frame(lapply(list(imp1), create_composite_variable_baseline))
# imp2 <- data.frame(lapply(list(imp2), create_composite_variable_baseline))
# imp3 <- data.frame(lapply(list(imp3), create_composite_variable_baseline))
# 
# imp1 <- data.frame(lapply(list(imp1), create_composite_variable_repeat))
# imp2 <- data.frame(lapply(list(imp2), create_composite_variable_repeat))
# imp3 <- data.frame(lapply(list(imp3), create_composite_variable_repeat))


########################################################################


##########################################################################

##finally, add in the networks stuff that Srebrenka put together
imp <- 1:3  # range of imputations

for (i in imp) {
  file_path <- paste0(
   "/1460_SOCITS_school_3_baseline_and_repeat_imp_",
    i,
    ".csv"
  )
  
  # Create separate data frames named imp1, imp2, etc.
  assign(paste0("imp", i), read.csv(file_path))
}

network_br.df<-read.csv("/1320_anon_network_sch3_baseline_repeat_times.csv")
##############################################
#for postivie ties
################################################
#long format of the dataframe to get 2 col with from to whom they selected as friend 
network_baslineF.df<- network_br.df%>% ungroup()%>% select(socits_ID, matches("Friends_") & !matches("_repeat")& !matches("Not_f")) 
edge_list<- network_baslineF.df %>% pivot_longer(
  cols = matches("Friends_"),
  names_to = "friend_slot",
  values_to = "to"
) %>%
  select(from = socits_ID,to)

# Get all unique names (respondents + receivers)
all_ids <- unique(c(edge_list$from, edge_list$to)) %>% na.omit()

# Create empty matrix
adj_matrix <- matrix(0,
                     nrow = length(unique(edge_list$from)),
                     ncol = length(all_ids),
                     dimnames = list(unique(edge_list$from), all_ids))

# Fill in the matrix
for (i in seq_len(nrow(edge_list))) {
  from <- as.character(edge_list$from[i]) # as the names in teh dimnames are taken as char and the edgelist being integer gives error 
  to <- as.character(edge_list$to[i])
  
  if (!is.na(to)) {
    adj_matrix[from, to] <- 1
  }
}

#to get the outdegree with the socits_ID 
outdegree <- data.frame(
  socits_ID = rownames(adj_matrix),
  pos_outdegree = as.numeric(rowSums(adj_matrix))
)

#indegree with socits_ID
indegree<- data.frame(
  ID = colnames(adj_matrix),
  pos_indegree = colSums(adj_matrix)
)
Network_in_outdegree <- left_join(outdegree, indegree, by = c("socits_ID" = "ID")) # keeping only the indegree of the participants

network_baslineF.df<- network_br.df%>% ungroup()%>% select(socits_ID, matches("Friends_") & !matches("_repeat")& !matches("Not_f")) 
edge_list<- network_baslineF.df %>% pivot_longer(
  cols = matches("Friends_"),
  names_to = "friend_slot",
  values_to = "to"
) %>%
  select(from = socits_ID,to)

# Get all unique names (respondents + receivers)
all_ids <- unique(c(edge_list$from, edge_list$to)) %>% na.omit()

# Create empty matrix
adj_matrix <- matrix(0,
                     nrow = length(unique(edge_list$from)),
                     ncol = length(all_ids),
                     dimnames = list(unique(edge_list$from), all_ids))

# Fill in the matrix
for (i in seq_len(nrow(edge_list))) {
  from <- as.character(edge_list$from[i]) # as the names in teh dimnames are taken as char and the edgelist being integer gives error 
  to <- as.character(edge_list$to[i])
  
  if (!is.na(to)) {
    adj_matrix[from, to] <- 1
  }
}

#to get the outdegree with the socits_ID 
outdegree <- data.frame(
  socits_ID = rownames(adj_matrix),
  pos_outdegree_baseline = as.numeric(rowSums(adj_matrix))
)

#indegree with socits_ID
indegree<- data.frame(
  ID = colnames(adj_matrix),
  pos_indegree_baseline = colSums(adj_matrix)
)
Network_in_outdegree_P <- left_join(outdegree, indegree, by = c("socits_ID" = "ID")) # keeping only the indegree of the participants

##############################################
#for negative ties
################################################
#long format of the dataframe to get 2 col with from to whom they selected as friend 
network_baslineNf.df<- network_br.df%>% ungroup()%>% select(socits_ID, matches("Not_f") & !matches("Friends_",ignore.case = FALSE ) & !matches("_repeat")) 
network_baslineNf.df$Not_friends_2_baseline[
  network_baslineNf.df$Not_friends_2_baseline == ",mia cross"
] <- NA
network_baslineNf.df<- as.data.frame(lapply(network_baslineNf.df, function(x) as.numeric(as.character(x))))

#creating from and to dataframe 
edge_list_n<- network_baslineNf.df %>% pivot_longer(
  cols = matches("Not_f"),
  names_to = "Non_friend_slot",
  values_to = "to"
) %>%
  select(from = socits_ID,to)

# Get all unique names (respondents + receivers)
all_ids_n <- unique(c(edge_list_n$from, edge_list_n$to)) %>% na.omit()

# Create empty matrix
adj_matrix_n <- matrix(0,
                       nrow = length(unique(edge_list_n$from)),
                       ncol = length(all_ids_n),
                       dimnames = list(unique(edge_list_n$from), all_ids_n))

# Fill in the matrix
for (i in seq_len(nrow(edge_list_n))) {
  from <- as.character(edge_list_n$from[i]) # as the names in teh dimnames are taken as char and the edgelist being integer gives error 
  to <- as.character(edge_list_n$to[i])
  
  if (!is.na(to)) {
    adj_matrix_n[from, to] <- 1
  }
}

#to get the outdegree with the socits_ID 
outdegree_n <- data.frame(
  socits_ID = rownames(adj_matrix_n),
  neg_outdegree_baseline = as.numeric(rowSums(adj_matrix_n))
)

#indegree with socits_ID
indegree_n<- data.frame(
  ID = colnames(adj_matrix_n),
  neg_indegree_baseline = colSums(adj_matrix_n)
)
Network_in_outdegree_N <-left_join(outdegree_n, indegree_n, by = c("socits_ID" = "ID")) # keeping only the indegree of the participants
Network_in_outdegree<- left_join(Network_in_outdegree_P,Network_in_outdegree_N,by= "socits_ID")


##find the unique ids in the network data

network_data_1<-Network_in_outdegree %>% group_by(socits_ID) %>% dplyr::mutate(n_items=1:n()) %>% filter(n_items==1)
 
network_data_1$n_items<-NULL

##and then merge the network data in

imp1<-merge(imp1, network_data_1, by="socits_ID", all.x=T)
imp2<-merge(imp2, network_data_1, by="socits_ID", all.x=T)
imp3<-merge(imp3, network_data_1, by="socits_ID", all.x=T)

dataframe_loc<-"INSERT YOUR FOLDER LOCATION HERE"
write.csv(imp1, paste0(dataframe_loc,"/1560_SOCITS_school_baseline_repeat_imp_1.csv"), row.names = FALSE)
write.csv(imp2, paste0(dataframe_loc,"/1560_SOCITS_school_baseline_repeat_imp_2.csv"), row.names = FALSE)
write.csv(imp3, paste0(dataframe_loc,"/1560_SOCITS_school_baseline_repeat_imp_3.csv"), row.names = FALSE)



# 
# 
