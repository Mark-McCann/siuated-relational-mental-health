#########################

##PURPOSE

##Take the unsituated network object, and calculate descriptives and measures (including homophily)

##INPUT

##The unsituated network object

##OUTPUT

##A dataframe documenting the different measures

############################

##load in the header file

library(rstudioapi)
library(netseg)
current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

#Load in the data


getwd()

##################
soc_net_baseline <- readRDS("soc_net_baseline.rds")
socn_net_baseline <- readRDS("socn_net_baseline.rds")

#df <- read.xlsx("4000_SOCITS_school_3_timepoint_1.xlsx")
df <- openxlsx::read.xlsx(paste0("/4000_SOCITS_school_3_baseline_repeat.xlsx"))

scsy <- c(1,3,5)

###################################################################
#                 Basic network info + walktrap 
###################################################################  

# function
Properties <- function(NET, NAME){
  Nnodes <- gorder(NET)
  NallT <- gsize(NET)
  Den <- round(edge_density(NET),2)
  TranL <- round(transitivity(NET,
                              type = "localaverage", isolates = "NaN"),2)
  TranG <- round(transitivity(NET,
                              type = "global", isolates = "NaN"),2)
  cent <- centr_degree(
    NET,
    mode = "all",
    loops = FALSE,
    normalized = TRUE)
  Cent <- round(cent$centralization, 3)
  #ImpN <- gorder(all_networks[[i]]) - gorder(networks_no_imp[[i]]) - for later
  isolates <- which(igraph::degree(NET) == 0)
  Niso <- length(isolates)
  # Identify the connected components of the graph
  components_info <- igraph::components(NET)
  NCOMwi <- components_info$no # number of components
  # Find the component with the maximum number of vertices
  largest_component_id <- which.max(components_info$csize)
  # Extract the subgraph for the largest component
  largest_component <- induced_subgraph(NET, which(components_info$membership == largest_component_id))
  
  LCsize <- gorder(largest_component)
  Prct_lg <- round((LCsize/NallT)*100, 2)
  N_comp <- max(components_info$no) - Niso # minus isolates
  Prop_iso <- round((Niso/Nnodes),2)
  
  cl1 <-cluster_walktrap(NET) 
  mod <-max(cl1$modularity)
  Mod<-round(mod,3)
  Ng <- max(cl1$membership)
  
  Net_basic_info1 <- c(Nnodes, NallT, Den, TranL, TranG,
                       Cent, Niso, NCOMwi, N_comp, Prct_lg, Prop_iso, Mod, Ng)
  
  
  dfdes1 <- as.data.frame(Net_basic_info1)
  dim(dfdes1)
  class(dfdes1)
  colnames(dfdes1)<- c(NAME)
  
  dfdes1$Properties <- c("Nnodes", "NallT", "Den", "Tran", 
                         "TranG","Cent","Niso", "NCOMwi", "N_comp", "Prct_lg" ,"Prop_iso", "Mod", "Ng") 
  return(dfdes1)
}

bdpn <- list()

for(i in 1:length(soc_net_baseline)){
  bdpn[[i]] <- Properties(soc_net_baseline[[i]], paste( "SY_", scsy[i], sep = ""))
}

bdpn[[1]]$order <- c(seq(1, nrow(bdpn[[1]])))

# Merge all dataframes in the list 'bdpn' by the column "Properties"
mbdpn <- Reduce(function(x, y) merge(x, y, by = "Properties", all = TRUE), bdpn)

mbdpn <- mbdpn[order(mbdpn$order), ]
mbdpn$order <- NULL

bdnn <- list()

for(i in 1:length(socn_net_baseline)){
  bdnn[[i]] <- Properties(socn_net_baseline[[i]], paste( "SY_", scsy[i], sep = ""))
}

bdnn[[1]]$order <- c(seq(1, nrow(bdnn[[1]])))

mbdnn <- Reduce(function(x, y) merge(x, y, by = "Properties", all = TRUE), bdnn)

mbdnn <- mbdnn[order(mbdnn$order), ]
mbdnn$order <- NULL


# save
path <- getwd()  # Reset 'path' to the correct string
write.xlsx(mbdpn, paste(path, "/Basic_properties_pos_nets_baseline.xlsx", sep=""))
write.xlsx(mbdnn, paste(path, "/Basic_properties_neg_nets_baseline.xlsx", sep=""))
# changed the pathway of the file to save it jfolder
#write.xlsx(mbdpn, paste0(dataframe_loc, "/4100_Basic_properties_pos_nets_school",school_id,"_timepoint_",timepoint,"_raw.xlsx"))
#write.xlsx(mbdnn, paste0(dataframe_loc, "/4100_Basic_properties_neg_nets_school",school_id,"_timepoint_",timepoint,"_raw.xlsx"))

# HOMOPHILY

# Homophily in gender

# # Homophily in positive networks
# 
# for(i in 1:length(soc_net_baseline)){
#   df$name <- df$socits_ID
#   matchgen1 <- df[df$name %in% V(soc_net_baseline[[i]])$name,]
#   matchgen1 <- matchgen1[match(V(soc_net_baseline[[i]])$name, matchgen1$name), ]
#   
#   V(soc_net_baseline[[i]])$Stress <- matchgen1$Eustress_total
#   V(soc_net_baseline[[i]])$Loneliness <- matchgen1$Loneliness_total
#   V(soc_net_baseline[[i]])$Anxiety <- matchgen1$generalised_anxiety_Total
#   V(soc_net_baseline[[i]])$Depression <- matchgen1$depression_Total
#   #V(soc_net_baseline[[i]])$Gender <- matchgen1$Identity
#   V(soc_net_baseline[[i]])$Gender <- matchgen1$Gender
#   # add any other attribute you want
# }
# 
# # for categorical values: EI
# HomG <- c()
# 
# for(i in 1:length(scsy)){
#   HomG[i] <- round(ei(soc_net_baseline[[i]], "Gender"), 2)
# }
# 
# HomG # extremely high...[1] -0.77 -0.90 -0.86 for not binary classification of gender 
# #HomG [1] -0.81 -0.92 -0.89 for binary classification, Higher than non binary one 
# 
# # for continues values - assortativity 
# # careful: opposite logic for interpretation !!
# 
# HomD <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- soc_net_baseline[[i]]
#   nodes_to_remove <- is.na(V(net)$Depression)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomD[i] <- round(assortativity(g, types1 = V(g)$Depression, types2 = NULL, directed = TRUE),2)
# }
# 
# HomD ##[1]  0.08 -0.05  0.08: Weakly positive assortativity with 1 5 year and Slight disassortativity with 3rd year
# 
# HomS <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- soc_net_baseline[[i]]
#   nodes_to_remove <- is.na(V(net)$Stress)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomS[i] <- round(assortativity(g, types1 = V(g)$Stress, types2 = NULL, directed = TRUE),2)
# }
# 
# HomS ##  0.00  0.05 -0.07 : 1 year has random connection , 3rd year has Weakly positive assortativity and 5th year has Slight disassortativity
# 
# HomA <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- soc_net_baseline[[i]]
#   nodes_to_remove <- is.na(V(net)$Anxiety)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomA[i] <- round(assortativity(g, types1 = V(g)$Anxiety, types2 = NULL, directed = TRUE),2)
# }
# 
# HomA#[1] 0.14 0.03 0.16 : all the years have weak Weakly positive assortativity
# 
# 
# HomL <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- soc_net_baseline[[i]]
#   nodes_to_remove <- is.na(V(net)$Loneliness)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomL[i] <- round(assortativity(g, types1 = V(g)$Loneliness, types2 = NULL, directed = TRUE),2)
# }
# 
# HomL##[1] 0.06 0.23 0.18 : year 3 and 5 have better positive assortativity than year 1 

#########################

#for repeat
############################

#Load in the data

path<-getwd()

##################
#changed the loc as wasn't able to load the file 
#soc_net_repeat<- readRDS(paste0(dataframe_loc,"/4000_Pos_nets.rds"))
#socn_net_repeat<- readRDS(paste0(dataframe_loc,"/4000_Neg_nets.rds"))
soc_net_repeat <- readRDS("soc_net_repeat.rds")
socn_net_repeat <- readRDS("socn_net_repeat.rds")

scsy <- c(1,3,5)

###################################################################
#                 Basic network info + walktrap 
###################################################################  

# function
Properties <- function(NET, NAME){
  Nnodes <- gorder(NET)
  NallT <- gsize(NET)
  Den <- round(edge_density(NET),2)
  TranL <- round(transitivity(NET,
                              type = "localaverage", isolates = "NaN"),2)
  TranG <- round(transitivity(NET,
                              type = "global", isolates = "NaN"),2)
  cent <- centr_degree(
    NET,
    mode = "all",
    loops = FALSE,
    normalized = TRUE)
  Cent <- round(cent$centralization, 3)
  #ImpN <- gorder(all_networks[[i]]) - gorder(networks_no_imp[[i]]) - for later
  isolates <- which(igraph::degree(NET) == 0)
  Niso <- length(isolates)
  # Identify the connected components of the graph
  components_info <- igraph::components(NET)
  NCOMwi <- components_info$no # number of components
  # Find the component with the maximum number of vertices
  largest_component_id <- which.max(components_info$csize)
  # Extract the subgraph for the largest component
  largest_component <- induced_subgraph(NET, which(components_info$membership == largest_component_id))
  
  LCsize <- gorder(largest_component)
  Prct_lg <- round((LCsize/NallT)*100, 2)
  N_comp <- max(components_info$no) - Niso # minus isolates
  Prop_iso <- round((Niso/Nnodes),2)
  
  cl1 <-cluster_walktrap(NET) 
  mod <-max(cl1$modularity)
  Mod<-round(mod,3)
  Ng <- max(cl1$membership)
  
  Net_basic_info1 <- c(Nnodes, NallT, Den, TranL, TranG,
                       Cent, Niso, NCOMwi, N_comp, Prct_lg, Prop_iso, Mod, Ng)
  
  
  dfdes1 <- as.data.frame(Net_basic_info1)
  dim(dfdes1)
  class(dfdes1)
  colnames(dfdes1)<- c(NAME)
  
  dfdes1$Properties <- c("Nnodes", "NallT", "Den", "Tran", 
                         "TranG","Cent","Niso", "NCOMwi", "N_comp", "Prct_lg" ,"Prop_iso", "Mod", "Ng") 
  return(dfdes1)
}

bdpn <- list()

for(i in 1:length(soc_net_repeat)){
  bdpn[[i]] <- Properties(soc_net_repeat[[i]], paste( "SY_", scsy[i], sep = ""))
}

bdpn[[1]]$order <- c(seq(1, nrow(bdpn[[1]])))

# Merge all dataframes in the list 'bdpn' by the column "Properties"
mbdpn <- Reduce(function(x, y) merge(x, y, by = "Properties", all = TRUE), bdpn)

mbdpn <- mbdpn[order(mbdpn$order), ]
mbdpn$order <- NULL

bdnn <- list()

for(i in 1:length(socn_net_repeat)){
  bdnn[[i]] <- Properties(socn_net_repeat[[i]], paste( "SY_", scsy[i], sep = ""))
}

bdnn[[1]]$order <- c(seq(1, nrow(bdnn[[1]])))

mbdnn <- Reduce(function(x, y) merge(x, y, by = "Properties", all = TRUE), bdnn)

mbdnn <- mbdnn[order(mbdnn$order), ]
mbdnn$order <- NULL


# save
path <- getwd()  # Reset 'path' to the correct string
write.xlsx(mbdpn, paste(path, "/Basic_properties_pos_nets_repeat.xlsx", sep=""))
write.xlsx(mbdnn, paste(path, "/Basic_properties_neg_nets_repeat.xlsx", sep=""))
# changed the pathway of the file to save it jfolder
#write.xlsx(mbdpn, paste0(dataframe_loc, "/4100_Basic_properties_pos_nets_school",school_id,"_timepoint_",timepoint,"_raw.xlsx"))
#write.xlsx(mbdnn, paste0(dataframe_loc, "/4100_Basic_properties_neg_nets_school",school_id,"_timepoint_",timepoint,"_raw.xlsx"))

# HOMOPHILY

# Homophily in gender

# Homophily in positive networks

for(i in 1:length(soc_net_repeat)){
  df$name <- df$socits_ID
  matchgen1 <- df[df$name %in% V(soc_net_repeat[[i]])$name,]
  matchgen1 <- matchgen1[match(V(soc_net_repeat[[i]])$name, matchgen1$name), ]
  
  V(soc_net_repeat[[i]])$Stress <- matchgen1$Eustress_total
  V(soc_net_repeat[[i]])$Loneliness <- matchgen1$Loneliness_total
  V(soc_net_repeat[[i]])$Anxiety <- matchgen1$generalised_anxiety_Total
  V(soc_net_repeat[[i]])$Depression <- matchgen1$depression_Total
  #V(soc_net_repeat[[i]])$Gender <- matchgen1$Identity
  V(soc_net_repeat[[i]])$Gender <- matchgen1$Gender
  # add any other attribute you want
}

# for categorical values: EI
HomG <- c()

for(i in 1:length(scsy)){
  HomG[i] <- round(ei(soc_net_repeat[[i]], "Gender"), 2)
}

HomG # extremely high...[1] -0.77 -0.90 -0.86 for not binary classification of gender 
#HomG [1] -0.81 -0.92 -0.89 for binary classification, Higher than non binary one 

# for continues values - assortativity 
# careful: opposite logic for interpretation !!

HomD <- c()

for(i in 1:length(scsy)){
  
  net <- soc_net_repeat[[i]]
  nodes_to_remove <- is.na(V(net)$Depression)
  
  # Remove nodes with NA values
  g <- delete_vertices(net, nodes_to_remove)
  HomD[i] <- round(assortativity(g, types1 = V(g)$Depression, types2 = NULL, directed = TRUE),2)
}

HomD ##[1]  0.08 -0.05  0.08: Weakly positive assortativity with 1 5 year and Slight disassortativity with 3rd year

HomS <- c()

for(i in 1:length(scsy)){
  
  net <- soc_net_repeat[[i]]
  nodes_to_remove <- is.na(V(net)$Stress)
  
  # Remove nodes with NA values
  g <- delete_vertices(net, nodes_to_remove)
  HomS[i] <- round(assortativity(g, types1 = V(g)$Stress, types2 = NULL, directed = TRUE),2)
}

HomS ##  0.00  0.05 -0.07 : 1 year has random connection , 3rd year has Weakly positive assortativity and 5th year has Slight disassortativity

HomA <- c()

for(i in 1:length(scsy)){
  
  net <- soc_net_repeat[[i]]
  nodes_to_remove <- is.na(V(net)$Anxiety)
  
  # Remove nodes with NA values
  g <- delete_vertices(net, nodes_to_remove)
  HomA[i] <- round(assortativity(g, types1 = V(g)$Anxiety, types2 = NULL, directed = TRUE),2)
}

HomA#[1] 0.14 0.03 0.16 : all the years have weak Weakly positive assortativity


HomL <- c()

for(i in 1:length(scsy)){
  
  net <- soc_net_repeat[[i]]
  nodes_to_remove <- is.na(V(net)$Loneliness)
  
  # Remove nodes with NA values
  g <- delete_vertices(net, nodes_to_remove)
  HomL[i] <- round(assortativity(g, types1 = V(g)$Loneliness, types2 = NULL, directed = TRUE),2)
}

HomL##[1] 0.06 0.23 0.18 : year 3 and 5 have better positive assortativity than year 1 

















