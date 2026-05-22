#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##script 2100 needs to be run to generate the LPA for each measure of interest

##PURPOSE

##Plot the mean measure in different situations across the latent profile analysis groups

##INPUT

##The main data frame (after running script 2100....R)

##OUTPUT

##Plots for the mean measure in different situations across the latent profile analysis groups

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

  df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_imp_",sel_imp,".csv"))

}else{

  df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_raw.csv"))

}


############################

##inputs

if(sel_measure==""){
  
  #sel_measure<-"stress"
  sel_measure <- "loneliness"  
  
}

# sel_measure <-"stress"
# sel_mod <- 1 ##which LPA model would you like to include?

sel_measure <- "loneliness"
sel_mod <- 2 ##which LPA model would you like to include?

############################

##first we want to wrangle the data before plotting

##average the measure across individuals for each situation, and each model assigned group in that situation
#made changes for the baseline
#measure_wide.df <- df %>% dplyr::select(c(grep(paste0("^", sel_measure, "\\.s.*_baseline$"), names(df)), paste0(sel_measure,"_LPA_mod",sel_mod,"_baseline")))
measure_wide.df <- df %>% dplyr::select(c(grep(paste0("^", sel_measure, "\\.s"), names(df)), paste0(sel_measure,"_LPA_mod",sel_mod)))
#removed col with just NA's
all_na_cols <- sapply(measure_wide.df, function(x) all(is.na(x)))
measure_wide.df <- measure_wide.df[, !all_na_cols]
#measure_wide.df <- measure_wide.df %>% select(-which(names(measure_wide.df) == "loneliness.s24_baseline")) # used for baseline dataframe for loneliness


dim(measure_wide.df)
measure_wide.df <- na.omit(measure_wide.df)
dim(measure_wide.df)

#measure.df<-measure_wide.df %>% gather(key="full_situation", value="Value", !paste0(sel_measure,"_LPA_mod",sel_mod,"_baseline")) %>% 
#  separate(col=full_situation, c("Measure", "Situation"))
measure.df<-measure_wide.df %>% gather(key="full_situation", value="Value", !paste0(sel_measure,"_LPA_mod",sel_mod)) %>% 
  separate(col=full_situation, c("Measure", "Situation"))
measure.df$Measure<-NULL

names(measure.df)<-c("Mod","Situation","Value")

measure.df<-measure.df %>% mutate(Mod=paste0("X",Mod))
#Used aggregate as group by was not working 
LPA_means<-aggregate(Value ~ Mod + Situation, data = measure.df, FUN = mean, na.rm = TRUE)

#LPA_means<-measure.df %>% group_by(Mod, Situation) %>% summarise(mean=mean(Value, na.rm=T))
##now we want to know the order of the situations for the measure across the whole order
#Used aggregate as group by was not working 
situation_means<-aggregate(Value ~ Situation, data = measure.df, FUN = mean, na.rm = TRUE)
#situation_means<-measure.df %>% group_by(Situation) %>% summarise(situation_mean=mean(Value, na.rm=T))
##finally work out how many are in each group, and give them a name
#model_numbers<-measure.df %>% filter(Situation=="s01") %>% group_by(Mod) %>% summarise(number=length(Mod))
model_numbers <- aggregate(Value ~ Mod, data = measure.df[measure.df$Situation == "s01", ], FUN = length)
#just checking can remove model_numbers1 <- aggregate(Value ~ Mod, data = measure.df[measure.df$Situation == "s02", ], FUN = length)




##Give the groups more identifiable names
#model_numbers$Profile<-c("Late", "Stinky", "Hates interactions", "Always stressed","early bird", "night owl","lonely","less lonely","Aaaaggghh", "Royalty")#, "Don't like Mondays",
# , "Taylor Swift")

model_numbers$Profile <- model_numbers$Mod

model_numbers<-model_numbers %>% mutate(Profile=paste0(Profile, " (",Value,")"))

 #Used aggregate as group by was not working, thus renaming the any overlapping cols necessary 
names(LPA_means)
names(model_numbers)
names(situation_names)
names(situation_means)
model_numbers <- model_numbers %>% dplyr::rename(number = Value)
situation_means <- situation_means %>% dplyr::rename(situation_means = Value)
LPA_means <- LPA_means %>% dplyr::rename(mean = Value)


##and merge all the information together
LPA_means<-merge(LPA_means, model_numbers) %>% merge(situation_names) %>% merge(situation_means)
##and using this we can order the measure means across the situation
LPA_means<-LPA_means %>% arrange(situation_means)
situation_order <- unique(LPA_means$Description)
LPA_means<-LPA_means %>% mutate(Description = factor(LPA_means$Description, levels = situation_order))

###########################################################################

##and now plot the output
# 
# lpa_colors <- c(
#   "#e31a1c",
#   "#b2df8a",
#   "#6a3d9a",
#   "#1f78b4",
#   "#ff7f00",
#   "#33a02c"
# 
# )
lpa_colors <- c(
  "#e31a1c",  # Red
  "#1f78b4",  # Blue
  "#33a02c",  # Green
  "#ff7f00"#,  # Orange
  # "#6a3d9a",  # Purple
  # "#b15928",  # Brown
  # "#f781bf",  # Bright Pink
  # "#fdbf6f",  # Peach
  # "#cab2d6",  # Lavender
  # "#fb9a99"   # Coral
)


p<-ggplot(LPA_means, aes(Description, mean, group = Profile, color = Profile)) +
  geom_point(size = 2.25) +
  geom_line(linewidth = 1.25) +
  labs(x = NULL, y = paste0("Mean ",sel_measure," score")) +
  theme_bw(base_size = 10) +
  theme(axis.text.x = element_text(angle = 0, hjust = 0), legend.position = "top") +
  coord_flip()+scale_color_manual(values = lpa_colors)
  
p
#from the graph change the following code according to the number of groups and their features 
# Create a named vector of profile sizes
profile_sizes <- model_numbers$number
names(profile_sizes) <- model_numbers$Mod

# # Now reassign meaningful labels to the profile names for stress
# LPA_means <- LPA_means %>% mutate(Profile = case_when(
#   Mod == "X1" ~ paste0("Moderate (", profile_sizes["X1"], ")"),
#   Mod == "X2" ~ paste0("Academics (", profile_sizes["X2"], ")"),
#   Mod == "X3" ~ paste0("Social_Interactions (", profile_sizes["X3"], ")"),
#   Mod == "X4" ~ paste0("Below_Moderate (", profile_sizes["X4"], ")"),
#   Mod == "X5" ~ paste0("High (", profile_sizes["X5"], ")"),
#   Mod == "X6" ~ paste0("Quad (", profile_sizes["X6"], ")"),
#   Mod == "X7" ~ paste0("Often (", profile_sizes["X7"], ")"),
#   Mod == "X8" ~ paste0("Interaction (", profile_sizes["X8"], ")"),
#   Mod == "X9" ~ paste0("Low (", profile_sizes["X9"], ")"),
#   Mod == "X10" ~ paste0("PE (", profile_sizes["X10"], ")"),
#   TRUE ~ Mod  # fallback in case of mismatch
# ))

# Now reassign meaningful labels to the profile names for loneliness
LPA_means <- LPA_means %>% mutate(Profile = case_when(
  Mod == "X1" ~ paste0("Often lonely (", profile_sizes["X1"], ")"),
  Mod == "X2" ~ paste0("Rarely  (", profile_sizes["X2"], ")"),
  Mod == "X3" ~ paste0("Never lonely (", profile_sizes["X3"], ")"),
  Mod == "X4" ~ paste0("Academically_related (", profile_sizes["X4"], ")"),
  TRUE ~ Mod  # fallback in case of mismatch
))

p<-ggplot(LPA_means, aes(Description, mean, group = Profile, color = Profile)) +
  geom_point(size = 2.25) +
  geom_line(linewidth = 1.25) +
  labs(x = NULL, y = paste0("Mean ",sel_measure," score")) +
  theme_bw(base_size = 10) +
  theme(axis.text.x = element_text(angle = 0, hjust = 0), legend.position = "top") +
  coord_flip()+scale_color_manual(values = lpa_colors)

p

##save the plot for school3 hypothesis 


if(is.numeric(sel_imp)){
  
  file_name<-paste0(plots_loc,"/3100_LPA_",sel_measure,"_school_",school_id,"_timepoint_",timepoint,"_num_imp_",sel_imp,".pdf")
  

}else{
  
  file_name<-paste0(plots_loc,"/3100_LPA_",sel_measure,"_school_",school_id,"_timepoint_",timepoint,"_num_raw.pdf")
  
}
# ##save the plot
# 
# 
# if(is.numeric(sel_imp)){
#   
#   file_name<-paste0(plots_loc,"/3100_LPA_",sel_measure,"_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".pdf")
#   
#   
# }else{
#   
#   file_name<-paste0(plots_loc,"/3100_LPA_",sel_measure,"_school_",school_id,"_timepoint_",timepoint,"_raw.pdf")
#   
#   
# }

#added teh loc for school
file_name<- "/3100_LPA_loneliness_school_3_Baseline_imp_1.pdf"
pdf(file_name,width = 10, height = 7)
par(mar = c(5, 2, 4, 8))  # Increase margin size, Bottom,Left,Top,Right
print(p)
dev.off()


###Interactive plot so you can hover over and explore values
plotly::ggplotly(p, tooltip = c("Situation", "Mean")) %>%
  layout(legend = list(orientation = "h", y = 1.2))





#####################################################################
#####################################################################

