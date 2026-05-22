#########################

##PURPOSE

##Plot the network with different node colours and shapes depending on input such as gender identity, or which latent profile
##individuals belong to, or high stress

##INPUT

##The anonymised data frame with all responses of included participants, and the network object

##OUTPUT

##Plots of the networks with different coloured and shaped nodes

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

#Load in the data

##load in the data

if(is.numeric(sel_imp)){
  
  df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
  
}else{
  
  df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw.csv"))
  
}

##and the situations

situations.df <- df %>% dplyr::select("socits_ID", grep(paste(rating_names$Measure, collapse = ".s|"), names(df)))



##load in the network object...

soc_net <- readRDS("4000_Pos_nets.rds")
df <- openxlsx::read.xlsx(paste0(dataframe_loc,"/2100_SOCITS_school_3_timepoint_1_raw_c.xlsx"))
################################################################
##################

colnames(df)
unique(df$Identity)

# Plotting for positive networks

for(i in 1:length(soc_net)){
  df$name <- df$socits_ID
  matchgen1 <- df[df$name %in% V(soc_net[[i]])$name,]
  matchgen1 <- matchgen1[match(V(soc_net[[i]])$name, matchgen1$name), ]
  
  V(soc_net[[i]])$Stress <- matchgen1$Eustress_total
  V(soc_net[[i]])$Loneliness <- matchgen1$Loneliness_total
  V(soc_net[[i]])$Anxiety <- matchgen1$generalised_anxiety_Total
  V(soc_net[[i]])$Depression <- matchgen1$depression_Total
  V(soc_net[[i]])$Gender <- matchgen1$Identity
  
  # add any other attribute you want
}

V(soc_net[[1]])$Stress # many NA values

range(matchgen1$Eustress_total, na.rm = T)
8


# Plot example

# Stress

NET <- soc_net[[1]]

set.seed(1457777)

lay <- layout_nicely(NET)


vertex_sizes <- ifelse(is.na(V(NET)$Stress), 6, scales::rescale(V(NET)$Stress, to = c(2, 10)))
Vertex_colors <- ifelse(is.na(V(NET)$Stress), "grey", "red")

# Set vertex shapes based on "Gender"
vertex_shapes <- ifelse(V(NET)$Gender == "Boy", "square",
                        ifelse(V(NET)$Gender == "Girl", "circle",
                               ifelse(V(NET)$Gender == "Trans/NB", "rectangle", "none")))  # NA values get "diamond"

vertex_shapes <- ifelse(is.na(vertex_shapes), "none", vertex_shapes)

plot(NET, 
     vertex.size = vertex_sizes, 
     vertex.label = NA, 
     edge.arrow.size = 0.005,
     vertex.frame.color = "white",
     arrow.mode = "-",
     edge.color = "darkgrey",
     vertex.color = Vertex_colors,
     vertex.shape = vertex_shapes,
     layout = lay)


NET <- soc_net[[2]]

set.seed(1457777)

lay <- layout_nicely(NET)


vertex_sizes <- ifelse(is.na(V(NET)$Stress), 6, scales::rescale(V(NET)$Stress, to = c(2, 10)))
Vertex_colors <- ifelse(is.na(V(NET)$Stress), "grey", "darkgreen")

# Set vertex shapes based on "Gender"
vertex_shapes <- ifelse(V(NET)$Gender == "Boy", "square",
                        ifelse(V(NET)$Gender == "Girl", "circle",
                               ifelse(V(NET)$Gender == "Trans/NB", "rectangle", "none")))  # NA values get "diamond"

vertex_shapes <- ifelse(is.na(vertex_shapes), "none", vertex_shapes)

plot(NET, 
     vertex.size = vertex_sizes, 
     vertex.label = NA, 
     edge.arrow.size = 0.005,
     vertex.frame.color = "white",
     arrow.mode = "-",
     edge.color = "darkgrey",
     vertex.color = Vertex_colors,
     vertex.shape = vertex_shapes,
     layout = lay)

NET <- soc_net[[3]]

set.seed(1457777)

lay <- layout_nicely(NET)


vertex_sizes <- ifelse(is.na(V(NET)$Stress), 6, scales::rescale(V(NET)$Stress, to = c(2, 10)))
Vertex_colors <- ifelse(is.na(V(NET)$Stress), "grey", "blue")

# Set vertex shapes based on "Gender"
vertex_shapes <- ifelse(V(NET)$Gender == "Boy", "square",
                        ifelse(V(NET)$Gender == "Girl", "circle",
                               ifelse(V(NET)$Gender == "Trans/NB", "rectangle", "none")))  # NA values get "diamond"

vertex_shapes <- ifelse(is.na(vertex_shapes), "none", vertex_shapes)

plot(NET, 
     vertex.size = vertex_sizes, 
     vertex.label = NA, 
     edge.arrow.size = 0.005,
     vertex.frame.color = "white",
     arrow.mode = "-",
     edge.color = "darkgrey",
     vertex.color = Vertex_colors,
     vertex.shape = vertex_shapes,
     layout = lay)














