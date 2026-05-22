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

source("0001_code_header.R")

############################

##load in the data

sel_imp <- 1 #"raw" ##decide which raw or imputed dataset to include
# 
# if(is.numeric(sel_imp)){
#   
   df <- read.csv(paste0(raw_data_loc,"/2170_SOCITS_panel_LPA.csv"))
#)
#   
# }else{
#   
#   df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
#   
# }
##save the data


file_name<-paste0(raw_data_loc,"/2170_SOCITS_panel_raw.csv")

#df<-read.csv( file_name)


############################

##inputs

if(sel_measure==""){
  
  #sel_measure<-"stress"
  sel_measure <- "loneliness"  
  
}

sel_measure <-"stress"
#sel_measure <- "frequent"

sel_mod <- 3 ##which LPA model would you like to include?

############################

##first we want to wrangle the data before plotting

##average the measure across individuals for each situation, and each model assigned group in that situation
#made changes for the baseline
measure_wide.df <- df %>% dplyr::select(c(
  grep(paste0("^", sel_measure), names(df)),
  paste0(sel_measure, "_LPA_mod", sel_mod)
))

#removed col with just NA's
all_na_cols <- sapply(measure_wide.df, function(x) all(is.na(x)))
measure_wide.df <- measure_wide.df[, !all_na_cols]

dim(measure_wide.df)
measure_wide.df <- na.omit(measure_wide.df)
dim(measure_wide.df)

measure.df <- measure_wide.df %>% gather(
  key = "full_situation",
  value = "Value",
  !paste0(sel_measure, "_LPA_mod", sel_mod)
) %>%
  separate(col = full_situation, c("Measure", "Situation"))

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
model_numbers<-measure.df %>% filter(Situation=="s01") %>% group_by(Mod) %>% summarise(number=length(Mod))
model_numbers <- aggregate(Value ~ Mod, data = measure.df[measure.df$Situation == "s1", ], FUN = length)
#just checking can remove model_numbers1 <- aggregate(Value ~ Mod, data = measure.df[measure.df$Situation == "s02", ], FUN = length)



##Give the groups more identifiable names

model_numbers$Profile <- model_numbers$Mod

model_numbers<-model_numbers %>% mutate(Profile=paste0(Profile, " (",Value,")"))

 #Used aggregate as group by was not working, thus renaming the any overlapping cols necessary 
names(LPA_means)
names(model_numbers)

sitname.df <- read.csv("/situations_with_full_names_sch_panel_timepoint_1.csv")
sitname.df$Name
LPA_means <- merge(LPA_means, sitname.df)
LPA_means$Abbr <- NULL
LPA_means$ï..School <- NULL
head(LPA_means)
model_numbers <- model_numbers %>% dplyr::rename(number = Value)
situation_means <- situation_means %>% dplyr::rename(situation_means = Value)
LPA_means <- LPA_means %>% dplyr::rename(mean = Value)


##and merge all the information together
#LPA_means<-merge(LPA_means, model_numbers) %>% merge(situation_names) %>% merge(situation_means)

###situation names missing, try this
LPA_means<-merge(LPA_means, model_numbers) %>%  merge(situation_means)
##and using this we can order the measure means across the situation
LPA_means<-LPA_means %>% arrange(situation_means)
situation_order <- unique(LPA_means$Description)
LPA_means<-LPA_means %>% mutate(Description = factor(LPA_means$Description, levels = situation_order))

###########################################################################

##and now plot the output

# lpa_colors <- c(
#   "#e31a1c",
#   "#b2df8a",
#   "#6a3d9a",
#   "#1f78b4",
#   "#ff7f00",
#   "#33a02c"
#   
# )

p<-ggplot(LPA_means, aes(Situation, mean, group = Profile, color = Profile)) +
  geom_point(size = 2.25) +
  geom_line(linewidth = 1.25) +
  labs(x = NULL, y = paste0("Mean ",sel_measure," score")) +
  theme_bw(base_size = 10) +
  theme(axis.text.x = element_text(angle = 0, hjust = 0), legend.position = "top") +
  coord_flip()#+scale_color_manual(values = lpa_colors)
  
plot(p)

p<-ggplot(LPA_means, aes(Description, mean, group = Profile, color = Profile)) +
  geom_point(size = 2.25) +
  geom_line(linewidth = 1.25) +
  labs(x = NULL, y = paste0("Mean ",sel_measure," score")) +
  theme_bw(base_size = 10) +
  theme(axis.text.x = element_text(angle = 0, hjust = 0), legend.position = "top") +
  coord_flip()#+scale_color_manual(values = lpa_colors)

plot(p)


##save the plot
plots_loc <- "INSERT LOCATION HERE"
if(is.numeric(sel_imp)){
  
  file_name<-paste0(plots_loc,"/3170_LPA_",sel_measure,"_panel_imp_",sel_imp,"_lpa_solution_",sel_mod,".pdf")
}else{
  
  file_name<-paste0(plots_loc,"/3170_LPA_",sel_measure,"_panel_","_raw_data_lpa_solution_",sel_mod,".pdf")

}

pdf(file_name,width = 10, height = 7)
par(mar = c(5, 2, 4, 8))  # Increase margin size, Bottom,Left,Top,Right
print(p)
dev.off()



# ###Interactive plot so you can hover over and explore values
# plotly::ggplotly(p, tooltip = c("Situation", "Mean")) %>%
#   layout(legend = list(orientation = "h", y = 1.2))
# 
# 




