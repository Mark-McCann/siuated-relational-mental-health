#########################

##PURPOSE

##Take any network objects and calculate the Jaccard index

##INPUT

##The network object

##OUTPUT

##A Jaccard index value

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################
path <- getwd()

##load in the network object...



##################


# read in all networks

soc_net_time1 <- readRDS("soc_net_time1.rds")
socn_net_time1 <- readRDS("socn_net_time1.rds")
can_net_time1 <- readRDS("can_nets_time1.rds")
ncan_net_time1 <- readRDS("ncan_nets_time1.rds")
lib_net_time1 <- readRDS("lib_nets_time1.rds")
#out_net <- readRDS("out_nets.rds")

soc_net_time2 <- readRDS("soc_net_time_2.rds")
socn_net_time2 <- readRDS("socn_net_time_2.rds")
can_net_time2 <- readRDS("can_nets_time2.rds")
ncan_net_time2 <- readRDS("ncan_nets_time2.rds")
lib_net_time2 <- readRDS("lib_nets_time2.rds")
################################################################

# get the list of all nodes

scsy <- c(1,5)

# Ensure the network lists have enough elements for indexing by scsy
stopifnot(
  length(soc_net_time1) >= length(scsy),
  length(soc_net_time2) >= length(scsy),
  length(socn_net_time1) >= length(scsy),
  length(socn_net_time2) >= length(scsy),
  length(can_net_time1) >= length(scsy),
  length(can_net_time2) >= length(scsy),
  length(ncan_net_time1) >= length(scsy),
  length(ncan_net_time2) >= length(scsy),
  length(lib_net_time1) >= length(scsy),
  length(lib_net_time2) >= length(scsy)
)


All_Nodes <- list()

for(i in 1:length(scsy)){
  Nodes_soc_time1 <- V(soc_net_time1[[i]])$name
  Nodes_socn_time1 <- V(socn_net_time1[[i]])$name
  Nodes_can_time1 <- V(can_net_time1[[i]])$name
  Nodes_ncan_time1 <- V(ncan_net_time1[[i]])$name
  Nodes_lib_time1 <- V(lib_net_time1[[i]])$name
  #Nodes_out <- V(out_net[[i]])$name
  Nodes_soc_time2 <- V(soc_net_time2[[i]])$name
  Nodes_socn_time2 <- V(socn_net_time2[[i]])$name
  Nodes_can_time2 <- V(can_net_time2[[i]])$name
  Nodes_ncan_time2 <- V(ncan_net_time2[[i]])$name
  Nodes_lib_time2 <- V(lib_net_time2[[i]])$name
  
  All_Nodes[[i]] <- unique(c(Nodes_soc_time1, Nodes_socn_time1, Nodes_can_time1, Nodes_ncan_time1,
                             Nodes_lib_time1, Nodes_soc_time2, Nodes_socn_time2, Nodes_can_time2, Nodes_ncan_time2,
                             Nodes_lib_time2 ))
}




# Function that adds all the nodes so that later Jaccard can be calculated 
add_nodes<-function(NET1, Names){
  # NET1 - network to add vertices
  # Names - All_nodes (all possible nodes)
  
  net1nodes <- V(NET1)$name
  
  
  to_add_net1 <- setdiff(Names, net1nodes)

  
  net1 <- add_vertices(NET1, length(to_add_net1), name = to_add_net1)

  return(net1)
  
}



#setdiff(a, b)

# Create new graphs
soc_net_t_time1 <- list()
socn_net_t_time1 <- list()
can_nets_t_time1 <- list()
ncan_nets_t_time1 <- list()
lib_nets_t_time1 <- list()
#out_nets_t_time1 <- list()

soc_net_t_time2 <- list()
socn_net_t_time2 <- list()
can_nets_t_time2 <- list()
ncan_nets_t_time2 <- list()
lib_nets_t_time2 <- list()
#out_nets_t_time2 <- list()

for(i in 1:length(scsy)){
  soc_net_t_time1[[i]] <- add_nodes(soc_net_time1[[i]], All_Nodes[[i]])
  socn_net_t_time1[[i]] <- add_nodes(socn_net_time1[[i]], All_Nodes[[i]])
  can_nets_t_time1[[i]] <- add_nodes(can_net_time1[[i]], All_Nodes[[i]])
  ncan_nets_t_time1[[i]] <- add_nodes(ncan_net_time1[[i]], All_Nodes[[i]])
  lib_nets_t_time1[[i]] <- add_nodes(lib_net_time1[[i]], All_Nodes[[i]])
  #out_nets_t_time1[[i]] <- add_nodes(out_net_time1[[i]], All_Nodes[[i]])
  
  soc_net_t_time2[[i]] <- add_nodes(soc_net_time2[[i]], All_Nodes[[i]])
  socn_net_t_time2[[i]] <- add_nodes(socn_net_time2[[i]], All_Nodes[[i]])
  can_nets_t_time2[[i]] <- add_nodes(can_net_time2[[i]], All_Nodes[[i]])
  ncan_nets_t_time2[[i]] <- add_nodes(ncan_net_time2[[i]], All_Nodes[[i]])
  lib_nets_t_time2[[i]] <- add_nodes(lib_net_time2[[i]], All_Nodes[[i]])
  #out_nets_t_time2[[i]] <- add_nodes(out_net_time2[[i]], All_Nodes[[i]])
}

# example of plotting
# plotting negative network ties, using positive network for layout

NET <- socn_net_t_time1[[1]]
set.seed(1457777)

lay <- layout_nicely(soc_net_time1[[1]])

gsize(socn_net_t_time1[[1]])
gsize(socn_net_t_time1[[1]])

plot(NET, 
     vertex.size=6, 
     vertex.label=NA, 
     edge.arrow.size = 0.005,
     vertex.frame.color = "white",
     arrow.mode = "-",
     edge.color = "darkred",
     vertex.color = "darkblue",
     #main = "Frendiships networks"
     layout = lay) 

NET <- socn_net_t_time2[[1]]
set.seed(1457777)

lay <- layout_nicely(soc_net_time2[[1]])

gsize(socn_net_t_time2[[1]])
gsize(socn_net_t_time2[[1]])

plot(NET, 
     vertex.size=6, 
     vertex.label=NA, 
     edge.arrow.size = 0.005,
     vertex.frame.color = "white",
     arrow.mode = "-",
     edge.color = "darkred",
     vertex.color = "darkblue",
     #main = "Frendiships networks"
     layout = lay) 
#############


NET <- can_nets_t_time1[[1]]
set.seed(1457777)

lay <- layout_nicely(soc_net_t_time1[[1]])

Edge_C <- ifelse(E(NET)$Type == "none", "slategrey", 
                 ifelse(E(NET)$Type == "neg", "darkred",
                        ifelse(E(NET)$Type == "amb", "maroon1", "springgreen")))
plot(NET, 
     vertex.size=6, 
     vertex.label=NA, 
     edge.arrow.size = 0.005,
     vertex.frame.color = "white",
     arrow.mode = "-",
     edge.color = Edge_C,
     vertex.color = "red",
     #main = "Frendiships networks"
     layout = lay) 

# 
# NET <- Lib_net_Can[[1]]
# set.seed(1457777)
# 
# lay <- layout_nicely(Can_net_lib[[1]])
# 
# Edge_C <- ifelse(E(NET)$Type == "none", "slategrey", 
#                  ifelse(E(NET)$Type == "neg", "darkred",
#                         ifelse(E(NET)$Type == "amb", "maroon1", "springgreen")))
# plot(NET, 
#      vertex.size=6, 
#      vertex.label=NA, 
#      edge.arrow.size = 0.005,
#      vertex.frame.color = "white",
#      arrow.mode = "-",
#      edge.color = Edge_C,
#      vertex.color = "red",
#      #main = "Frendiships networks"
#      layout = lay) 

# Make plots

# Function for Jaccard index 
# Note: Absent ties in both network do not influence the calculated value!!!!
# jaccard_index<-function(g1,g2) {
#   g1<-get.adjacency(g1)
#   g1 <- as.matrix(g1)
#   g2<-get.adjacency(g2)
#   g2<- as.matrix(g2)
#   g2 <- g2[rownames(g1), colnames(g1)]
#   A<-sum(g1 != g2) # edges that changed (0->1 and 1->0)
#   B<-sum(g1 * g2) # edges that have a 1 in M1 and 1 in M2, so stayed the same (1->1)
#   return(round(B/sum(A,B),digits = 2)) # the ratio of stable ties ties (B), compared to all ties who change (A) + stable ties (B)
#   on.exit(rm(A,B))
# }
jaccard_index <- function(g1, g2) {
  # Ensure all vertices have names
  if (is.null(V(g1)$name)) V(g1)$name <- as.character(seq_len(vcount(g1)))
  if (is.null(V(g2)$name)) V(g2)$name <- as.character(seq_len(vcount(g2)))
  
  # Get full set of node names
  all_nodes <- sort(union(V(g1)$name, V(g2)$name))
  
  # Add missing vertices
  g1 <- add_vertices(g1, nv = length(setdiff(all_nodes, V(g1)$name)), 
                     name = setdiff(all_nodes, V(g1)$name))
  g2 <- add_vertices(g2, nv = length(setdiff(all_nodes, V(g2)$name)), 
                     name = setdiff(all_nodes, V(g2)$name))
  
  # Build adjacency matrices manually
  g1_mat <- matrix(0, nrow = length(all_nodes), ncol = length(all_nodes),
                   dimnames = list(all_nodes, all_nodes))
  g2_mat <- g1_mat
  
  edges_g1 <- igraph::as_edgelist(g1, names = TRUE)
  edges_g2 <- igraph::as_edgelist(g2, names = TRUE)
  
  for (i in seq_len(nrow(edges_g1))) {
    g1_mat[edges_g1[i, 1], edges_g1[i, 2]] <- 1
  }
  for (i in seq_len(nrow(edges_g2))) {
    g2_mat[edges_g2[i, 1], edges_g2[i, 2]] <- 1
  }
  
  # For undirected graphs, make symmetric
  if (!igraph::is.directed(g1)) {
    g1_mat <- g1_mat + t(g1_mat)
    g1_mat[g1_mat > 1] <- 1
  }
  if (!igraph::is.directed(g2)) {
    g2_mat <- g2_mat + t(g2_mat)
    g2_mat[g2_mat > 1] <- 1
  }
  
  # Calculate Jaccard index
  diff_edges <- sum(g1_mat != g2_mat)
  same_edges <- sum(g1_mat * g2_mat)
  
  total <- diff_edges + same_edges
  if (total == 0) return(NA)
  
  return(round(same_edges / total, 2))
}






# Jaccard index of each network with friendship network

scsy
#sy1

J_soc_1   <- jaccard_index(soc_net_t_time1[[1]], soc_net_t_time2[[1]])      # unsituated
J_can_1   <- jaccard_index(can_nets_t_time1[[1]], can_nets_t_time2[[1]])    # situated
J_ncan_1  <- jaccard_index(ncan_nets_t_time1[[1]], ncan_nets_t_time2[[1]])  # situated
J_lib_1   <- jaccard_index(lib_nets_t_time1[[1]], lib_nets_t_time2[[1]])    # situated


#sy5
J_soc_5   <- jaccard_index(soc_net_t_time1[[2]], soc_net_t_time2[[2]])      # unsituated
J_can_5   <- jaccard_index(can_nets_t_time1[[2]], can_nets_t_time2[[2]])    # situated
J_ncan_5  <- jaccard_index(ncan_nets_t_time1[[2]], ncan_nets_t_time2[[2]])  # situated
J_lib_5   <- jaccard_index(lib_nets_t_time1[[2]], lib_nets_t_time2[[2]])    # situated


# Print values for School 1
cat("year 1:\n")
cat("Social:", J_soc_1, "\n")
cat("Canteen:", J_can_1, "\n")
cat("Non-Canteen:", J_ncan_1, "\n")
cat("Library:", J_lib_1, "\n\n")

# Print values for School 5
cat("year 5:\n")
cat("Social:", J_soc_5, "\n")
cat("Canteen:", J_can_5, "\n")
cat("Non-Canteen:", J_ncan_5, "\n")
cat("Library:", J_lib_5, "\n")



# #sy1
# 
# jaccard_index(soc_net_t[[1]], socn_net_t[[1]]) 
# jaccard_index(soc_net_t[[1]], can_nets_t[[1]]) # 
# jaccard_index(soc_net_t[[1]], ncan_nets_t[[1]]) #  
# jaccard_index(soc_net_t[[1]], lib_nets_t[[1]]) #
# jaccard_index(soc_net_t[[1]], out_nets_t[[1]]) 
# 
# #sy5
# jaccard_index(soc_net_t[[2]], socn_net_t[[2]]) 
# jaccard_index(soc_net_t[[2]], can_nets_t[[2]]) # 
# jaccard_index(soc_net_t[[2]], ncan_nets_t[[2]]) #  
# jaccard_index(soc_net_t[[2]], lib_nets_t[[2]]) #
# jaccard_index(soc_net_t[[2]], out_nets_t[[2]]) 

# #sy5
# jaccard_index(soc_net_t[[3]], socn_net_t[[3]]) 
# jaccard_index(soc_net_t[[3]], can_nets_t[[3]]) # 
# jaccard_index(soc_net_t[[3]], ncan_nets_t[[3]]) #  
# jaccard_index(soc_net_t[[3]], lib_nets_t[[3]]) #
# jaccard_index(soc_net_t[[3]], out_nets_t[[3]]) 













