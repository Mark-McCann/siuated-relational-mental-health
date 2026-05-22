#########################

##PURPOSE

##Take the situated network objects, and output any descriptives and measures of homophily

##INPUT

##The network object

##OUTPUT

##A dataframe for documenting the different measures for each situated network

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

#Load in the data




##################

library(netseg)

# Read in situated networks :
soc_net <- readRDS("4000_Pos_nets_time1.rds")
socn_net <- readRDS("4000_Neg_nets_time1.rds")
can_nets <- readRDS("can_nets_time1.rds")
ncan_nets <- readRDS("ncan_nets_time1.rds")
lib_nets <- readRDS("lib_nets_time1.rds")
out_nets <- readRDS("out_nets_time1.rds")

scsy <- c(1,5)

###################################################################
#                 Basic network info + walktrap 
###################################################################  

# Function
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

cn <- list()
for(i in 1:length(can_nets)){
  cn[[i]] <- Properties(can_nets[[i]], paste( "SY_", scsy[i], sep = ""))
}

cn[[1]]$order <- c(seq(1, nrow(cn[[1]])))

mcn <- Reduce(function(x, y) merge(x, y, by = "Properties", all = TRUE), cn)

mcn <- mcn[order(mcn$order), ]
mcn$order <- NULL


ncn <- list()
for(i in 1:length(ncan_nets)){
  ncn[[i]] <- Properties(ncan_nets[[i]], paste( "SY_", scsy[i], sep = ""))
}

ncn[[1]]$order <- c(seq(1, nrow(ncn[[1]])))


mncn <- Reduce(function(x, y) merge(x, y, by = "Properties", all = TRUE), ncn)

mncn <- mncn[order(mncn$order), ]
mncn$order <- NULL


ln <- list()
for(i in 1:length(lib_nets)){
  ln[[i]] <- Properties(lib_nets[[i]], paste( "SY_", scsy[i], sep = ""))
}

ln[[1]]$order <- c(seq(1, nrow(ln[[1]])))


mln <- Reduce(function(x, y) merge(x, y, by = "Properties", all = TRUE), ln)

mln <- mln[order(mln$order), ]
mln$order <- NULL


on <- list()
for(i in 1:length(out_nets)){
  on[[i]] <- Properties(out_nets[[i]], paste( "SY_", scsy[i], sep = ""))
}

on[[1]]$order <- c(seq(1, nrow(on[[1]])))

mon <- Reduce(function(x, y) merge(x, y, by = "Properties", all = TRUE), on)

mon <- mon[order(mon$order), ]
mon$order <- NULL

path<- getwd()
# save
write.xlsx(mcn, paste(path, "/Basic_properties_can_nets_time1.xlsx", sep=""))
write.xlsx(mncn, paste(path,"/Basic_properties_ncan_nets_time1.xlsx", sep=""))
write.xlsx(mln, paste(path,"/Basic_properties_lib_nets_time1.xlsx", sep=""))
write.xlsx(mon, paste(path,"/Basic_properties_out_nets_time1.xlsx", sep=""))

path<-"J:/SPHSU/Projects/projects/SOCITS S00606/Data/AnonymisedData/Surveys/school_3_time_1/dataframes"

# save
write.xlsx(mcn, paste(path, "/Basic_properties_can_nets_time1.xlsx", sep=""))
write.xlsx(mncn, paste(path,"/Basic_properties_ncan_nets_time1.xlsx", sep=""))
write.xlsx(mln, paste(path,"/Basic_properties_lib_nets_time1.xlsx", sep=""))
write.xlsx(mon, paste(path,"/Basic_properties_out_nets_time1.xlsx", sep=""))

########################################################
#Homophilly 
#######################################################



path <- "J:/SPHSU/Projects/projects/SOCITS S00606/Data/AnonymisedData/Surveys/school_3_time_1/dataframes"
file <- paste0(path, "/2100_SOCITS_school_3_time_1_raw_cbounded_t1_2.xlsx")
df <- read.xlsx(file)
# Define the school years you have
scsy <- c(1, 5)

# Apply attributes to each situated network type
assign_attributes <- function(network_list, df) {
  for (i in seq_along(network_list)) {
    df$name <- df$socits_ID
    match_df <- df[df$name %in% V(network_list[[i]])$name,]
    match_df <- match_df[match(V(network_list[[i]])$name, match_df$name), ]
    
    V(network_list[[i]])$Stress     <- match_df$Eustress_total
    V(network_list[[i]])$Loneliness <- match_df$Loneliness_total
    V(network_list[[i]])$Anxiety    <- match_df$generalised_anxiety_Total
    V(network_list[[i]])$Depression <- match_df$depression_Total
    V(network_list[[i]])$Gender     <- match_df$Identity
    #V(network_list[[i]])$Genderb    <- match_df$Gender
  }
}

# Assign attributes
assign_attributes(can_nets, df)
assign_attributes(lib_nets, df)
assign_attributes(out_nets, df)

# Function for EI homophily
ei_homophily <- function(nets, attr) {
  sapply(nets, function(net) round(ei(net, attr), 2))
}

# Function for assortativity (continuous variables)
cont_homophily <- function(nets, attr) {
  sapply(nets, function(net) {
    nodes_to_remove <- is.na(V(net)[[attr]])
    g <- delete_vertices(net, nodes_to_remove)
    round(assortativity(g, types1 = V(g)[[attr]], directed = TRUE), 2)
  })
}

# Compute EI homophily
HomGC  <- ei_homophily(can_nets, "Gender")
HomGBC <- ei_homophily(can_nets, "Genderb")
HomGL  <- ei_homophily(lib_nets, "Gender")
HomGBL <- ei_homophily(lib_nets, "Genderb")
HomGO  <- ei_homophily(out_nets, "Gender")
HomGBO <- ei_homophily(out_nets, "Genderb")

# Compute assortativity (continuous homophily)
HomDC <- cont_homophily(can_nets, "Depression")
HomSC <- cont_homophily(can_nets, "Stress")
HomAC <- cont_homophily(can_nets, "Anxiety")
HomLC <- cont_homophily(can_nets, "Loneliness")

HomDL <- cont_homophily(lib_nets, "Depression")
HomSL <- cont_homophily(lib_nets, "Stress")
HomAL <- cont_homophily(lib_nets, "Anxiety")
HomLL <- cont_homophily(lib_nets, "Loneliness")

HomDO <- cont_homophily(out_nets, "Depression")
HomSO <- cont_homophily(out_nets, "Stress")
HomAO <- cont_homophily(out_nets, "Anxiety")
HomLO <- cont_homophily(out_nets, "Loneliness")

cat("EI Homophily - Canteen (Gender):\n"); print(HomGC); cat("\n")
cat("EI Homophily - Canteen (Genderb):\n"); print(HomGBC); cat("\n")

cat("EI Homophily - Library (Gender):\n"); print(HomGL); cat("\n")
cat("EI Homophily - Library (Genderb):\n"); print(HomGBL); cat("\n")

cat("EI Homophily - Outside (Gender):\n"); print(HomGO); cat("\n")
cat("EI Homophily - Outside (Genderb):\n"); print(HomGBO); cat("\n")

# Canteen
cat("Assortativity - Canteen (Depression):\n"); print(HomDC); cat("\n")
cat("Assortativity - Canteen (Stress):\n"); print(HomSC); cat("\n")
cat("Assortativity - Canteen (Anxiety):\n"); print(HomAC); cat("\n")
cat("Assortativity - Canteen (Loneliness):\n"); print(HomLC); cat("\n")

# Library
cat("Assortativity - Library (Depression):\n"); print(HomDL); cat("\n")
cat("Assortativity - Library (Stress):\n"); print(HomSL); cat("\n")
cat("Assortativity - Library (Anxiety):\n"); print(HomAL); cat("\n")
cat("Assortativity - Library (Loneliness):\n"); print(HomLL); cat("\n")

# Outside
cat("Assortativity - Outside (Depression):\n"); print(HomDO); cat("\n")
cat("Assortativity - Outside (Stress):\n"); print(HomSO); cat("\n")
cat("Assortativity - Outside (Anxiety):\n"); print(HomAO); cat("\n")
cat("Assortativity - Outside (Loneliness):\n"); print(HomLO); cat("\n")




#################################
# Homophily in Canteen
##################################

# for(i in 1:length(can_nets)){
#   df$name <- df$socits_ID
#   matchgen1 <- df[df$name %in% V(can_nets[[i]])$name,]
#   matchgen1 <- matchgen1[match(V(can_nets[[i]])$name, matchgen1$name), ]
#   
#   V(can_nets[[i]])$Stress <- matchgen1$Eustress_total
#   V(can_nets[[i]])$Loneliness <- matchgen1$Loneliness_total
#   V(can_nets[[i]])$Anxiety <- matchgen1$generalised_anxiety_Total
#   V(can_nets[[i]])$Depression <- matchgen1$depression_Total
#   V(can_nets[[i]])$Gender <- matchgen1$Identity
#   V(can_nets[[i]])$Genderb <- matchgen1$Gender
#   # add any other attribute you want
# }
# 
# # for categorical values: EI
# # Homophily in gender
# HomGC <- c()# non binary classifiation 
# 
# for(i in 1:length(scsy)){
#   HomGC[i] <- round(ei(can_nets[[i]], "Gender"), 2)
# }
# HomGC #[1] -0.76 -0.85 -0.88 extremely high
# 
# # for categorical values: EI
# HomGBC <- c()# binary classifiation 
# 
# for(i in 1:length(scsy)){
#   HomGBC[i] <- round(ei(can_nets[[i]], "Genderb"), 2)
# }
# HomGBC #[1] -0.80 -0.93 -0.89 Higher than 
# #[1] -0.81 -0.92 -0.89 for unsituated 
# 
# # 
# # Homophily for canteen wrt depression 
# 
# HomDC <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- can_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Depression)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomDC[i] <- round(assortativity(g, types1 = V(g)$Depression, types2 = NULL, directed = TRUE),2)
# }
# 
# HomDC ##[1] 0.09 0.00 0.14 : Weakly positive assortativity with 1 5 year and randomly scattered with 3rd year
# ## but the values are higher than the unsituated network 
# 
# 
# # Homophily for canteen wrt Stress 
# 
# HomSC <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- can_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Stress)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomSC[i] <- round(assortativity(g, types1 = V(g)$Stress, types2 = NULL, directed = TRUE),2)
# }
# 
# HomSC #[1]  0.01  0.06 -0.02 
# #unsituated has  0.00  0.05 -0.07 
# 
# 
# # Homophily for canteen wrt Anxiety  
# 
# HomAC <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- can_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Anxiety)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomAC[i] <- round(assortativity(g, types1 = V(g)$Anxiety, types2 = NULL, directed = TRUE),2)
# }
# 
# HomAC #[1] 0.14 0.08 0.14
# #unsituated has [1] 0.14 0.03 0.16
# 
# 
# # Homophily for canteen wrt Loneliness  
# 
# HomLC <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- can_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Loneliness)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomLC[i] <- round(assortativity(g, types1 = V(g)$Loneliness, types2 = NULL, directed = TRUE),2)
# }
# 
# HomLC #[1] 0.09 0.12 0.30 
# ##unsituated has [1] 0.06 0.23 0.18 
# 
# #################################
# # Homophily in Library
# #################################
# 
# for(i in 1:length(lib_nets)){
#   df$name <- df$socits_ID
#   matchgen1 <- df[df$name %in% V(lib_nets[[i]])$name,]
#   matchgen1 <- matchgen1[match(V(lib_nets[[i]])$name, matchgen1$name), ]
#   
#   V(lib_nets[[i]])$Stress <- matchgen1$Eustress_total
#   V(lib_nets[[i]])$Loneliness <- matchgen1$Loneliness_total
#   V(lib_nets[[i]])$Anxiety <- matchgen1$generalised_anxiety_Total
#   V(lib_nets[[i]])$Depression <- matchgen1$depression_Total
#   V(lib_nets[[i]])$Gender <- matchgen1$Identity
#   V(lib_nets[[i]])$Genderb <- matchgen1$Gender
#   # add any other attribute you want
# }
# 
# # for categorical values: EI
# # Homophily in gender
# HomGL <- c()# non binary classifiation 
# 
# for(i in 1:length(scsy)){
#   HomGL[i] <- round(ei(lib_nets[[i]], "Gender"), 2)
# }
# HomGL #[1] -0.72 -1.00 -0.85
# 
# # for categorical values: EI
# HomGBL <- c()# binary classifiation 
# 
# for(i in 1:length(scsy)){
#   HomGBL[i] <- round(ei(lib_nets[[i]], "Genderb"), 2)
# }
# HomGBL #[1] -0.76 -1.00 -0.94 is different from unsituated 
# #for unsituated [1] -0.81 -0.92 -0.89
# 
# 
# # 
# # Homophily for Library wrt depression 
# 
# HomDL <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- lib_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Depression)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomDL[i] <- round(assortativity(g, types1 = V(g)$Depression, types2 = NULL, directed = TRUE),2)
# }
# 
# HomDL##[1]  0.08 -0.29  0.13 Different than unsituated for year 3, 5 but same for year 1
# ## unsituated has  [1]  0.08 -0.05  0.08 
# 
# # Homophily for Library wrt Stress 
# 
# HomSL <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- lib_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Stress)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomSL[i] <- round(assortativity(g, types1 = V(g)$Stress, types2 = NULL, directed = TRUE),2)
# }
# 
# HomSL #[1]  0.17  0.03 -0.05 Different than unsituated 
# #unsituated has  0.00  0.05 -0.07 
# 
# 
# # Homophily for Library wrt Anxiety  
# 
# HomAL <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- lib_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Anxiety)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomAL[i] <- round(assortativity(g, types1 = V(g)$Anxiety, types2 = NULL, directed = TRUE),2)
# }
# 
# HomAL #[1] 0.02 0.20 0.16 Different than unsituated  with 1,3 and 5 was same 
# #unsituated has [1] 0.14 0.03 0.16
# 
# 
# # Homophily for Library wrt Loneliness  
# 
# HomLL <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- lib_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Loneliness)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomLL[i] <- round(assortativity(g, types1 = V(g)$Loneliness, types2 = NULL, directed = TRUE),2)
# }
# 
# HomLL #[1]  0.01 -0.28  0.07 Different than unsituated 
# ##unsituated has [1] 0.06 0.23 0.18 
# 
# 
# 
# #################################
# # Homophily in Outside
# #################################
# 
# for(i in 1:length(out_nets)){
#   df$name <- df$socits_ID
#   matchgen1 <- df[df$name %in% V(out_nets[[i]])$name,]
#   matchgen1 <- matchgen1[match(V(out_nets[[i]])$name, matchgen1$name), ]
#   
#   V(out_nets[[i]])$Stress <- matchgen1$Eustress_total
#   V(out_nets[[i]])$Loneliness <- matchgen1$Loneliness_total
#   V(out_nets[[i]])$Anxiety <- matchgen1$generalised_anxiety_Total
#   V(out_nets[[i]])$Depression <- matchgen1$depression_Total
#   V(out_nets[[i]])$Gender <- matchgen1$Identity
#   V(out_nets[[i]])$Genderb <- matchgen1$Gender
#   # add any other attribute you want
# }
# 
# # for categorical values: EI
# # Homophily in gender
# HomGO <- c()# non binary classifiation 
# 
# for(i in 1:length(scsy)){
#   HomGO[i] <- round(ei(out_nets[[i]], "Gender"), 2)
# }
# HomGO #[1] -0.72 -1.00 -0.85
# 
# # for categorical values: EI
# HomGBO <- c()# binary classifiation 
# 
# for(i in 1:length(scsy)){
#   HomGBO[i] <- round(ei(out_nets[[i]], "Genderb"), 2)
# }
# HomGBO #[1] -0.81 -1.00 -0.86 is different from unsituated year 3,5 but year 1 is same 
# #for unsituated [1] -0.81 -0.92 -0.89
# 
# 
# # 
# # Homophily for Library wrt depression 
# 
# HomDO <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- out_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Depression)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomDO[i] <- round(assortativity(g, types1 = V(g)$Depression, types2 = NULL, directed = TRUE),2)
# }
# 
# HomDO##[1]  0.11 -0.05  0.05 Different than unsituated for year 1,5 but year 3 are same 
# ## unsituated has  [1]  0.08 -0.05  0.08 
# 
# # Homophily for outside wrt Stress 
# 
# HomSO <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- out_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Stress)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomSO[i] <- round(assortativity(g, types1 = V(g)$Stress, types2 = NULL, directed = TRUE),2)
# }
# 
# HomSO #[1] -0.05  0.06  0.02 Different than unsituated 
# #unsituated has  0.00  0.05 -0.07 
# 
# 
# # Homophily for outside wrt Anxiety  
# 
# HomAO <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- out_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Anxiety)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomAO[i] <- round(assortativity(g, types1 = V(g)$Anxiety, types2 = NULL, directed = TRUE),2)
# }
# 
# HomAO #[1] 0.15 0.01 0.18 Different than unsituated 
# #unsituated has [1] 0.14 0.03 0.16
# 
# 
# # Homophily for Library wrt Loneliness  
# 
# HomLO <- c()
# 
# for(i in 1:length(scsy)){
#   
#   net <- out_nets[[i]]
#   nodes_to_remove <- is.na(V(net)$Loneliness)
#   
#   # Remove nodes with NA values
#   g <- delete_vertices(net, nodes_to_remove)
#   HomLO[i] <- round(assortativity(g, types1 = V(g)$Loneliness, types2 = NULL, directed = TRUE),2)
# }
# 
# HomLO #[1] 0.13 0.06 0.10 Different than unsituated 
# ##unsituated has [1] 0.06 0.23 0.18 
# 


