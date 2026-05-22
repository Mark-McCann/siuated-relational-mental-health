#########################

##REQUIRED SCRIPTS TO BE RUN

##All 1xxx scripts except 1400 if only using raw
##1400 needs to be run for imputed data

##script 2500 needs to be run to generate the number of "highly" stressed and lonely individuals

##PURPOSE

##To plot the proportion of individuals that are highly stressed, lonely etc.

##INPUT

##The output dataframe from running script 2500

##OUTPUT

##Bar charts with the proportion of stressed etc. participants in each situation

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

##plotting colours

cbPalette <- c("#000000", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")

############################

##load in the data

sel_imp<-"raw" ##decide which raw or imputed dataset to include

if(is.numeric(sel_imp)){
  
  df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
  
}else{
  
  df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}

prop_file<-paste0(dataframe_loc,"/2500_prop_high_",school_id,"_time_",timepoint,".csv")

situation_measures.df<-read.csv(prop_file)

############################

##which measure are we interested in?  Options are based on those generated in script 2500, but currently can be...

# high_stress
# high_loneliness
# high_valence
# high_frequency

if(sel_measure==""){
  
  #sel_measure<-"stress"
  sel_measure <- "loneliness"  
  
}

sel_high_measure<-paste0("high_", sel_measure)

##and then if we group individuals, how should we?  Any demographic column names can be used here

second_split<-"Identity"

##and then define some plotting options

x_label_text<-"Percentage of students" ##the label for the plot's x axis  

if(sel_high_measure=="high_stress"){
  x_label_text<-"Percentage of stressed students" ##the label for the plot's x axis  
  
}

if(sel_high_measure=="high_loneliness"){
  x_label_text<-"Percentage of lonely students" ##the label for the plot's x axis  
  
}

legend_label<-"Split"

if(second_split=="Identity"){
  
  legend_label<-"Gender" ##set the title for the legend
  
}

if(second_split=="school_year"){
  
  legend_label<-"Year" ##set the title for the legend
  
}

#############################

##define the calculation we want to do on the data in each situation (e.g., mean, percent high responses)

Summary_Outcome_Function<-function(x){
  output<-round(100*sum(x,na.rm = T)/length(!is.na(x))) ##for the percent high responses
  #output<-mean(x,na.rm = T) ##for the mean response
}

#############################

##the following script is divided into two halves.  The first plots the proportions for all individuals, whilst the
##second splits it so that participants are divided into gender or age.

###########################

##1) All participants

sel_situations_to_plot <-c(1:8)#c(10, 12, 14, 20, 21, 23)#first_situation:last_situation ##which situations on the graph

text_shift_value<-20 ##how far should the text labels be shifted?

####

##initial data wrangling

selected_measure.df<-situation_measures.df %>% select("Situation", paste0(sel_high_measure))

names(selected_measure.df)<-c("Situation", "Measure")

high_rating_by_situation<-selected_measure.df %>% group_by(Situation) %>% 
  summarise(high_measure=Summary_Outcome_Function(Measure)) %>% merge(situation_names)

####

##and now the plotting

#find the correct rating order based on the measure without splitting by factors (taking out situations which don't include that measure)
plot_rating_order<-high_rating_by_situation %>% filter(high_measure!="NaN") %>% arrange(high_measure) %>% 
  mutate(Order=seq(length(Situation),1,-1))%>% 
  filter(Order %in% sel_situations_to_plot)
##and take the top number of situations for plotting
plot_high_rating_situation<-high_rating_by_situation %>% filter(Situation %in% plot_rating_order$Situation)
##and set the correct plotting order
plot_high_rating_situation$Situation<-factor(plot_high_rating_situation$Situation, levels = plot_rating_order$Situation)


##now plot the data...
##first extend the x-axis so that the situation identifier can fit
x_max<-max(plot_high_rating_situation$high_measure)+45 
##create a vector which shifts the situation text right by a constant amount
text_shift_right<-rep(text_shift_value,length(sel_situations_to_plot))
##and then alter this for aesthetic reasons (moving the text a bit left or right depending on the length)  
##from the bottom to the top

#text_shift_right[c(2)]<-20
# text_shift_right[c(1,2,10)]<-30

##plot the data
#dev.off()
ggplot(plot_high_rating_situation,aes(x=high_measure,y=Situation)) +
  geom_bar(stat="identity")+geom_text(aes(label=Description), size=15,nudge_x=text_shift_right)+xlim(0,x_max)+
  theme(axis.ticks.y = element_blank(),axis.text.y = element_blank(),
        axis.text.x = element_text(size=30),axis.title=element_text(size=40), legend.text = element_text(size=30), 
        legend.title = element_text(size=30))+
  xlab(x_label_text)#+scale_fill_manual(values=cbPalette)+labs(fill=legend_label)

##and save it

##save the plot

if(is.numeric(sel_imp)){
  
  file_name<-paste0(plots_loc,"/3500_prop_",sel_measure,"_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".pdf")
  
  
}else{
  
  file_name<-paste0(plots_loc,"/3500_prop_",sel_measure,"_school_",school_id,"_timepoint_",timepoint,"_raw.pdf")
  
  
}

ggsave(file_name,device = "pdf", scale = 3)





###############################################################################################

##2) Divided by a factor (such as gender)

sel_situations_to_plot <-c(10, 12, 14, 20, 21, 23)#first_situation:last_situation ##which situations on the graph

text_shift_value<-20 ##how far should the text labels be shifted?

####

##initial data wrangling

second_split.df<-df %>% select("socits_ID", paste0(second_split))

selected_measure.df<-situation_measures.df %>% select("socits_ID", "Situation", paste0(sel_high_measure)) %>% 
  merge(second_split.df)

names(selected_measure.df)<-c("socits_ID", "Situation", "Measure", "split_measure")

high_rating_by_situation<-selected_measure.df %>% group_by(Situation, split_measure) %>% 
  summarise(high_measure=Summary_Outcome_Function(Measure)) %>% merge(situation_names)

####

##and now the plotting

#find the correct rating order based on the measure without splitting by factors (taking out situations which don't include that measure)
plot_rating_order<-high_rating_by_situation %>% filter(high_measure!="NaN") %>% arrange(high_measure) %>% 
  mutate(Order=seq(length(Situation),1,-1))%>% 
  filter(Order %in% sel_situations_to_plot)
##and take the top number of situations for plotting
plot_high_rating_situation<-high_rating_by_situation %>% filter(Situation %in% plot_rating_order$Situation)
##and set the correct plotting order
plot_high_rating_situation$Situation<-factor(plot_high_rating_situation$Situation, levels = plot_rating_order$Situation)


##now plot the data...
##first extend the x-axis so that the situation identifier can fit
x_max<-max(plot_high_rating_situation$high_measure)+45 
##create a vector which shifts the situation text right by a constant amount
text_shift_right<-rep(text_shift_value,length(sel_situations_to_plot))
##and then alter this for aesthetic reasons (moving the text a bit left or right depending on the length)  
##from the bottom to the top

#text_shift_right[c(2)]<-20
# text_shift_right[c(1,2,10)]<-30

##plot the data
#dev.off()
ggplot(plot_high_rating_situation,aes(x=high_measure,y=Situation, fill=as.factor(split_measure))) +
  geom_bar(stat="identity", position = position_dodge())+geom_text(aes(label=Description), size=15,nudge_x=text_shift_right)+xlim(0,x_max)+
  theme(axis.ticks.y = element_blank(),axis.text.y = element_blank(),
        axis.text.x = element_text(size=30),axis.title=element_text(size=40), legend.text = element_text(size=30), 
        legend.title = element_text(size=30))+
  xlab(x_label_text)+scale_fill_manual(values=cbPalette)+labs(fill=legend_label)

##and save it

##save the plot

if(is.numeric(sel_imp)){
  
  file_name<-paste0(plots_loc,"/3500_prop_",sel_measure,"_split_by_",legend_label,"_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".pdf")
  
  
}else{
  
  file_name<-paste0(plots_loc,"/3500_prop_",sel_measure,"_split_by_",legend_label,"_school_",school_id,"_timepoint_",timepoint,"_raw.pdf")
  
  
}

ggsave(file_name,device = "pdf", scale = 3)


























