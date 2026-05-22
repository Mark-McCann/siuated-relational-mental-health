#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##PURPOSE

##Run some exploratory factor analysis across the measures, averaged across all situations

##INPUT

##The main data frame

##OUTPUT

##A set of output tables describing which measures are present in each factor

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

##load in the data

sel_imp<-"raw" ##decide which raw or imputed dataset to include

if(is.numeric(sel_imp)){
  
  df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
  
}else{
  
  df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}

##and the situations

situations.df <- df %>% dplyr::select("socits_ID", grep(paste(rating_names$Measure, collapse = ".s|"), names(df)))


############################

##first we need to do some data wrangling to get a dataframe with the mean response to the measure across the situations

situations.df_long<-situations.df %>% gather(key="full_measure", value="Value", !socits_ID) %>% 
  separate(col=full_measure, c("Measure", "Situation"))

mean_sit_responses_long.df<-situations.df_long %>% group_by(Measure, socits_ID) %>% 
  summarise(mean_measure=as.numeric(mean(Value,na.rm = T)))

mean_sit_responses.df<-mean_sit_responses_long.df %>% spread(key="Measure", value="mean_measure")

mean_sit_responses.df$socits_ID<-NULL

df_fa_3 <- fa(mean_sit_responses.df, nfactors = 3, rotate = "varimax", fm = "minres", scores=TRUE)
# print(unclass(df_fa_3$loadings), cut=0.4)

stargazer(unclass(df_fa_3$loadings), type = "text", 
          title = "Three factor model results", 
          align = TRUE, 
          style = "ajps",
          digits = 2,
          omit.table.layout = "n",
          header = FALSE)

df_fa_4 <- fa(mean_sit_responses.df, nfactors = 4, rotate = "varimax", fm = "minres", scores=TRUE)
# print(unclass(df_fa_3$loadings), cut=0.4)

stargazer(unclass(df_fa_4$loadings), type = "text", 
          title = "Three factor model results", 
          align = TRUE, 
          style = "ajps",
          digits = 2,
          omit.table.layout = "n",
          header = FALSE)


##save the factor analysis R object

model_file<-paste0(dataframe_loc,"/2400_factor_analysis_school_",school_id,"_time_",timepoint,".RData")

saveRDS(df_fa_4, model_file)







