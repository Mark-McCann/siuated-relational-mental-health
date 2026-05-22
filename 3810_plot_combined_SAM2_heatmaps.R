#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##PURPOSE

##Plot the heat map of a measure across participants and the different situations

##INPUT

##The main data frame

##OUTPUT

##The heat map of a measure across participants and the different situations

# Written by L. Barsalou, Feb 2022 (adapted from previous scripts written by LB)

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

##inputs

sel_measure_1<-"stress"
sel_measure_2<-"frequent"


############################

##first we want to wrangle the data before plotting

##average the first measure across individuals

measure_wide.df <- df %>% dplyr::select("socits_ID", grep(paste0(sel_measure_1,".s"), names(df)))

measure.df<-measure_wide.df %>% gather(key="full_situation", value="Value", !socits_ID) %>% 
  separate(col=full_situation, c("Measure", "Situation"))

measure.df$Measure<-NULL

##add the names of the situations so we can plot more informative names

full_measure.df<-measure.df %>% merge(situation_names)

measure_ratings.df<-full_measure.df %>% select(c("socits_ID", "Description", "Value")) %>% 
  spread(key="Description", value="Value")

measure_ratings.df$socits_ID<-NULL

measure_ratings.df[is.na(measure_ratings.df)]<-0 ##set any NAs to zero for plotting

measure_ratings.df_1<-measure_ratings.df#as.matrix(measure_ratings.df)

##average then the second one

measure_wide.df <- df %>% dplyr::select("socits_ID", grep(paste0(sel_measure_2,".s"), names(df)))

measure.df<-measure_wide.df %>% gather(key="full_situation", value="Value", !socits_ID) %>% 
  separate(col=full_situation, c("Measure", "Situation"))

measure.df$Measure<-NULL

##add the names of the situations so we can plot more informative names

full_measure.df<-measure.df %>% merge(situation_names)

measure_ratings.df<-full_measure.df %>% select(c("socits_ID", "Description", "Value")) %>% 
  spread(key="Description", value="Value")

measure_ratings.df$socits_ID<-NULL

measure_ratings.df[is.na(measure_ratings.df)]<-0 ##set any NAs to zero for plotting

measure_ratings.df_2<-measure_ratings.df#as.matrix(measure_ratings.df)

##now generate the measure ratings by multiplying them together

##the next bit of code makes sure that the matrices are the same size

ncol_1<-ncol(measure_ratings.df_1)

ncol_2<-ncol(measure_ratings.df_2)

if(ncol_1<ncol_2){
  
  measure_ratings.df_2<-measure_ratings.df_2 %>% select(names(measure_ratings.df_1))
  
  
}

if(ncol_2<ncol_1){
  
  measure_ratings.df_1<-measure_ratings.df_1 %>% select(names(measure_ratings.df_2))
  
  
}

measure_ratings.df_1<-as.matrix(measure_ratings.df_1)

measure_ratings.df_2<-as.matrix(measure_ratings.df_2)

measure_ratings.df<-measure_ratings.df_1*measure_ratings.df_2

##and now plot the heatmap

##save the plot

if(is.numeric(sel_imp)){
  
  file_name<-paste0(plots_loc,"/3810_SAM2_heatmap_",sel_measure_1,"_",sel_measure_2,"_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".pdf")
  
  
}else{
  
  file_name<-paste0(plots_loc,"/3810_SAM2_heatmap_",sel_measure_1,"_",sel_measure_2,"_school_",school_id,"_timepoint_",timepoint,"_raw.pdf")
  
  
}

pdf(file_name)


gplots::heatmap.2(
  t(measure_ratings.df_1),
  hclustfun = function(x)
    hclust(dist(x), method = "ward.D"),
  dendrogram = 'both',
  col = bluered(100),
  symkey = F,
  mar = c(5,7),
  cexRow = .8,
  cexCol = .1,
  key = T,
  trace = "none",
  sepcolor = "gray",
  main = paste0("Situation (Row) \n and individual (column) \n ", sel_measure," ratings"),
  #  cex.main = 0.5
)

gplots::heatmap.2(
  t(measure_ratings.df_2),
  hclustfun = function(x)
    hclust(dist(x), method = "ward.D"),
  dendrogram = 'both',
  col = bluered(100),
  symkey = F,
  mar = c(5,7),
  cexRow = .8,
  cexCol = .1,
  key = T,
  trace = "none",
  sepcolor = "gray",
  main = paste0("Situation (Row) \n and individual (column) \n ", sel_measure," ratings"),
  #  cex.main = 0.5
)

gplots::heatmap.2(
  t(measure_ratings.df),
  hclustfun = function(x)
    hclust(dist(x), method = "ward.D"),
  dendrogram = 'both',
  col = bluered(100),
  symkey = F,
  mar = c(5,7),
  cexRow = .8,
  cexCol = .1,
  key = T,
  trace = "none",
  sepcolor = "gray",
  main = paste0("Situation (Row) \n and individual (column) \n ", sel_measure," ratings"),
  #  cex.main = 0.5
)

dev.off()





