#########################

##PURPOSE

##Take the raw network data, and then create inputs across all times for the network matching tool

##INPUT

##The network names files, and also all the socits IDs 

##OUTPUT

##A dataframe with names across all times, along with an output of their ids.

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0001_code_header.R")

##################################################################################################################

##select the school we want to put all this together for

school_id<-3

timepoint<-1

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

##################################################################################################################

##first, we need to create a file that can be read in with all the socits IDs

IDs_data_file<-paste0(raw_data_loc,"/1010_all_socits_IDs.csv")

all_IDs<-read.csv(IDs_data_file)

##split these into first names and last names

all_IDs_split<-separate(all_IDs, "full_name", into=c("first_name", "last_name"), sep=" ")

##remove the NAs

all_IDs_split<-all_IDs_split %>% drop_na()

split_IDs_data_file<-paste0(raw_data_loc,"/1350_all_socits_IDs.csv")

write.csv(all_IDs_split, split_IDs_data_file, row.names = F)

###################

##now combine the dataframes from all timepoints

##tp1

timepoint<-1

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

networks_file<-paste0(raw_data_loc,"/1110_network_names_sch_",school_id,"_time_",timepoint,".csv")

networks.df<-read.csv(networks_file)

networks.df$timepoint<-timepoint

networks_long.df<-networks.df %>% gather(key="measure", value = "value", !c("socits_ID", "full_name", "school_year", "timepoint"))

networks_long.df<-networks_long.df %>% mutate(full_measure=paste0(measure,"_time_", timepoint))

networks_long.df$measure<-NULL
networks_long.df$timepoint<-NULL

networks_sch_3_t_1.df<-networks_long.df %>% spread(key="full_measure", value = "value")

##tp2

timepoint<-2

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

networks_file<-paste0(raw_data_loc,"/1110_network_names_sch_",school_id,"_time_",timepoint,".csv")

networks.df<-read.csv(networks_file)

networks.df$timepoint<-timepoint

networks_long.df<-networks.df %>% gather(key="measure", value = "value", !c("socits_ID", "full_name", "school_year", "timepoint"))

networks_long.df<-networks_long.df %>% mutate(full_measure=paste0(measure,"_time_", timepoint))

networks_long.df$measure<-NULL
networks_long.df$timepoint<-NULL

networks_sch_3_t_2.df<-networks_long.df %>% spread(key="full_measure", value = "value")

##tp3

timepoint<-3

school_time_info<-Set_File_Dirs_And_Measures(school_id, timepoint)

networks_file<-paste0(raw_data_loc,"/1110_network_names_sch_",school_id,"_time_",timepoint,".csv")

networks.df<-read.csv(networks_file)

networks.df$timepoint<-timepoint

networks_long.df<-networks.df %>% gather(key="measure", value = "value", !c("socits_ID", "full_name", "school_year", "timepoint"))

networks_long.df<-networks_long.df %>% mutate(full_measure=paste0(measure,"_time_", timepoint))

networks_long.df$measure<-NULL
networks_long.df$timepoint<-NULL

networks_sch_3_t_3.df<-networks_long.df %>% spread(key="full_measure", value = "value")


###########

##and combine them all

networks_sch3_t_1_2.df<-merge(networks_sch_3_t_1.df, networks_sch_3_t_2.df, by="socits_ID", all = T)
networks_sch3.df<-merge(networks_sch3_t_1_2.df, networks_sch_3_t_3.df, by="socits_ID", all = T)

##find all the full names, and assign the best one

full_names.df<-networks_sch3.df %>% select("socits_ID", "full_name.x", "full_name.y", "full_name", 
                                           "school_year.x", "school_year.y", "school_year")


full_names.df<-full_names.df %>% mutate(final_full_name=full_name.x, final_school_year=school_year.x)
  
full_names.df<-full_names.df %>% mutate(final_full_name=coalesce(final_full_name, full_name.y))

full_names.df<-full_names.df %>% mutate(final_full_name=coalesce(final_full_name, full_name))

full_names.df<-full_names.df %>% mutate(final_school_year=coalesce(final_school_year, school_year.y))

full_names.df<-full_names.df %>% mutate(final_school_year=coalesce(final_school_year, school_year))

full_names.df<-full_names.df %>% select("socits_ID", "final_full_name", "final_school_year")

names(full_names.df)<-c("socits_ID", "full_name", "school_year")

##

networks_sch3.df$full_name.x<-NULL
networks_sch3.df$full_name.y<-NULL
networks_sch3.df$full_name<-NULL

networks_sch3.df$school_year.x<-NULL
networks_sch3.df$school_year.y<-NULL
networks_sch3.df$school_year<-NULL

networks_sch3.df<-merge(full_names.df, networks_sch3.df, by="socits_ID")

####

##and save it

networks_file<-paste0(raw_data_loc,"/1350_network_names_sch_",school_id,"_all_times.csv")

write.csv(networks_sch3.df, networks_file, row.names = F)
library(dplyr)
library(stringr)

# Ensure socits_ID columns are character and trimmed
networks_sch_3_t_3.df$socits_ID <- as.character(str_trim(networks_sch_3_t_3.df$socits_ID))
networks_sch3.df$socits_ID <- as.character(str_trim(networks_sch3.df$socits_ID))

#Filter only socits_IDs present in df
network_br.df <- networks_sch3.df %>%
  filter(socits_ID %in% networks_sch_3_t_3.df$socits_ID) %>%
  arrange(socits_ID)

  
##################################################################################################################

##now run the algorithm in python outside this script

##and also edit the spreadsheet so that the correct name is matched

##################################################################################################################

##load in the best solutions

#new_names_match_file<-paste0(raw_data_loc,"/1350_network_closest_names_sch_",school_id,"_time_",timepoint,".csv")

new_names_match_file<-paste0(raw_data_loc,"/1350_network_closest_names_sch_",school_id,"_all_times.csv")

new_names_matches<-read.csv(new_names_match_file)

#######

##now separate out the different levels of closeness

terrible_closeness<-new_names_matches %>% filter(Closeness<60) %>% filter(Closeness!="100%")

mixed_closeness<-new_names_matches %>% filter(Closeness>60) %>% filter(Closeness<96)

exact_closeness<-new_names_matches %>% filter(Closeness>96 | Closeness=="100%") %>% arrange(Year) %>% arrange(Closeness)

##and save them

exact_closeness_file<-paste0(raw_data_loc,"/1350_exact_closeness_sch_",school_id,"_all_times.csv")

write.csv(exact_closeness, exact_closeness_file, row.names = F)

mixed_closeness_file<-paste0(raw_data_loc,"/1350_mixed_closeness_sch_",school_id,"_all_times.csv")

write.csv(mixed_closeness, mixed_closeness_file, row.names = F)

terrible_closeness_file<-paste0(raw_data_loc,"/1350_terrible_closeness_sch_",school_id,"_all_times.csv")

write.csv(terrible_closeness, terrible_closeness_file, row.names = F)

#####

##and save some unique ids of individuals we already know

seen_names_match_file<-paste0(raw_data_loc,"/1350_network_friend_id_sch_",school_id,"_all_times.csv")

seen_names_matches<-read.csv(seen_names_match_file)

unique_seen_names<-unique(seen_names_matches %>% select("FriendName", "socits_ID"))

##now also add the years to them for verification

full_school_file<-paste0(school_time_info$dataframe_loc,"/1210_numeric_school_",school_id,"_full_raw.csv")

survey_sch_3_all_t.df<-read.csv(full_school_file)

school_year<-survey_sch_3_all_t.df %>% select("socits_ID", "school_year_time_1")

unique_seen_names_w_year<-merge(unique_seen_names, school_year, by="socits_ID", all.x=T)

unique_seen_names_file<-paste0(raw_data_loc,"/1350_unique_seen_names_sch_",school_id,"_all_times.csv")

write.csv(unique_seen_names_w_year, unique_seen_names_file, row.names = F)


############################################################################################

##now work on these files to get all the socits IDs right

############################################################################################

##and load them in, combining them back together

exact_closeness_file<-paste0(raw_data_loc,"/1350_exact_closeness_sch_",school_id,"_all_times.csv")

exact_closeness<-read.csv(exact_closeness_file)

mixed_closeness_file<-paste0(raw_data_loc,"/1350_mixed_closeness_sch_",school_id,"_all_times.csv")

mixed_closeness<-read.csv(mixed_closeness_file)

terrible_closeness_file<-paste0(raw_data_loc,"/1350_terrible_closeness_sch_",school_id,"_all_times.csv")

terrible_closeness<-read.csv(terrible_closeness_file)

##now combine them all

new_names_matches<-rbind(exact_closeness, mixed_closeness)

new_names_matches<-rbind(new_names_matches, terrible_closeness)

checked_names_file<-paste0(raw_data_loc,"/1350_checked_network_friend_id_sch_",school_id,"_all_times.csv")

write.csv(new_names_matches, checked_names_file, row.names = F)

############################################################################################

##

new_names_matches<-new_names_matches %>% select("FriendName", "socits_ID", "Row", "Column")

#seen_names_match_file<-paste0(raw_data_loc,"/1350_network_friend_id_sch_",school_id,"_time_",timepoint,".csv")

seen_names_match_file<-paste0(raw_data_loc,"/1350_network_friend_id_sch_",school_id,"_all_times.csv")

seen_names_matches<-read.csv(seen_names_match_file)

seen_names_matches<-seen_names_matches %>% select("FriendName", "socits_ID", "Row", "Column")

all_names<-rbind(new_names_matches, seen_names_matches)# %>% select("FriendName", "socits_ID") %>% arrange(FriendName)

##remove one from the row to match the proper ID

all_names$Row<-all_names$Row-1

anon_networks<-networks_sch3.df

for (sel_row in 1:nrow(all_names)) {
  
  anon_id<-all_names$socits_ID[sel_row]
  
  row_id<-all_names$Row[sel_row]
  
  column_id<-all_names$Column[sel_row]
  
  anon_networks[row_id, column_id]<-anon_id
  
}

##remove the names of the individuals

anon_networks$full_name<-NULL
anon_networks$school_year<-NULL

##update the names

hidden_names<-paste0(names(anon_networks),"_hidden_id")

hidden_names<-c("socits_ID", hidden_names[-1])

names(anon_networks)<-hidden_names

##and save it

full_school_file<-paste0(school_time_info$dataframe_loc,"/1350_anon_networks_",school_id,".csv")

write.csv(anon_networks, full_school_file, row.names = F)














