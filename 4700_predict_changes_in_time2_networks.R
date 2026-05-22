#########################

##PURPOSE

##Take the large dataframe of responses and generate the situated networks

##INPUT

##The large data frame of responses

##OUTPUT

##Situated network objects

#############################

##load in the header file
library(openxlsx)
library(readxl)
library(igraph)
library(network)
library(ergm)
library(intergraph)

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))
source("0000_code_header.R")

############################

#Load in the data

##################
# read in all networks
#For Time1
soc_net_time1 <- readRDS("soc_net_time1.rds")
socn_net_time1 <- readRDS("socn_net_time1.rds")
can_net_time1 <- readRDS("can_nets_time1.rds")
ncan_net_time1 <- readRDS("ncan_nets_time1.rds")
lib_net_time1 <- readRDS("lib_nets_time1.rds")
#out_net <- readRDS("out_nets.rds")

#For time2
soc_net_time2 <- readRDS("soc_net_time_2.rds")
socn_net_time2 <- readRDS("socn_net_time_2.rds")
can_net_time2 <- readRDS("can_nets_time2.rds")
ncan_net_time2 <- readRDS("ncan_nets_time2.rds")
lib_net_time2 <- readRDS("lib_nets_time2.rds")

# A1 <- soc_net_time1[[1]]
# A2 <- soc_net_time2[[1]]
# 
# Aadj1 <- as_adjacency_matrix(A1)
# Aadj2 <- as_adjacency_matrix(A2)


#here we are tryig to create  a matrix where if the a person sees another person in a specific region, then 1 as their matrix value , but both see each other in the same situation then the ties strengthens and the value would be 2
create_saw_each_other_matrix <- function(list_of_igraphs) {
  dyadic_matrices <- list()
  
  for (i in seq_along(list_of_igraphs)) {
    g <- list_of_igraphs[[i]]  # No double [[1]] here
    
    if (!inherits(g, "igraph")) {
      stop(paste("Entry", i, "is not an igraph object"))
    }
    
    node_names <- V(g)$name
    n <- length(node_names)
    
    mat <- matrix(0, nrow = n, ncol = n)
    rownames(mat) <- node_names
    colnames(mat) <- node_names
    
    edges <- as_edgelist(g, names = TRUE)
    for (e in seq_len(nrow(edges))) {
      from <- edges[e, 1]
      to   <- edges[e, 2]
      mat[from, to] <- 1
    }
    
    sym_mat <- matrix(0, nrow = n, ncol = n)
    rownames(sym_mat) <- node_names
    colnames(sym_mat) <- node_names
    
    for (r in 1:n) {
      for (c in 1:n) {
        if (r != c) {
          if (mat[r, c] == 1 && mat[c, r] == 1) {
            sym_mat[r, c] <- 2
          } else if (mat[r, c] == 1 || mat[c, r] == 1) {
            sym_mat[r, c] <- 1
          }
        }
      }
    }
    
    dyadic_matrices[[i]] <- sym_mat
  }
  
  return(dyadic_matrices)
}


# canteen network at Time 1
canteen_saw_each_other <- create_saw_each_other_matrix(can_net_time1)

#Not in canteen network at Time 1
Not_canteen_saw_each_other <- create_saw_each_other_matrix(ncan_net_time1)

#library network at time1
library_saw_each_other <- create_saw_each_other_matrix(lib_net_time1)


# Define networks (I assume you will use directed networks) for one school year
# you need friendship net in t1 and t2, and all situational networks in t1

# Define input matrices for QAPs: convert all networks to matrices

# BE SURE TO ALIGN THE MATRICES - ALL NEED TO HAVE THE SAME ORDER OF COLUMNS/ROWS

# Define Outcome and Predictors::

# assign the objects

t1_fr <- as_adjacency_matrix(soc_net_time1[[1]], sparse = FALSE)  # matrix of friendship network in t2 - the outcome we are predicting
dv <- as_adjacency_matrix(soc_net_time2[[1]], sparse = FALSE) # matrix of friendship network in t1
rows_to_keep <- !is.na(rownames(dv))
cols_to_keep <- !is.na(colnames(dv))
dv <- dv[rows_to_keep, cols_to_keep]

# Situational network (matrices) in t1
  
# Create matrices from igraph lists for time 1 situational networks
t1_can <- create_saw_each_other_matrix(can_net_time1)[[1]]
t1_ncan <- create_saw_each_other_matrix(ncan_net_time1)[[1]]
t1_lib <- create_saw_each_other_matrix(lib_net_time1)[[1]]

#Get all node names from each matrix
nodes_dv <- rownames(dv)
nodes_t1_fr <- rownames(t1_fr)
nodes_t1_can <- rownames(t1_can)
nodes_t1_ncan<- rownames(t1_ncan)
nodes_t1_lib<- rownames(t1_lib)

#intersection (only nodes present in all)
common_nodes <- Reduce(intersect, list(nodes_dv, nodes_t1_fr, nodes_t1_can, nodes_t1_ncan, nodes_t1_lib))


#union (all nodes appearing anywhere)
all_nodes <- Reduce(union, list(nodes_dv, nodes_t1_fr, nodes_t1_can, nodes_t1_ncan, nodes_t1_lib))


expand_matrix <- function(mat, all_nodes) {
  n <- length(all_nodes)
  new_mat <- matrix(0, nrow = n, ncol = n)
  rownames(new_mat) <- all_nodes
  colnames(new_mat) <- all_nodes
  
  # Find nodes present in original matrix
  nodes_in_mat <- rownames(mat)
  
  # Fill in available data
  new_mat[nodes_in_mat, nodes_in_mat] <- mat
  
  return(new_mat)
  
}

#expand all the matrix to get the same number of rows and cols 
dv <- expand_matrix(dv, all_nodes)
t1_fr <- expand_matrix(t1_fr, all_nodes)
t1_can <- expand_matrix(t1_can, all_nodes)
t1_ncan<- expand_matrix(t1_ncan, all_nodes)
t1_lib<- expand_matrix(t1_lib, all_nodes)

# and so on for all matrices

# Run the models
M1 <- netlogit(dv, 
               list(t1_fr), # predictors are here
               intercept = TRUE,
               mode = "graph", diag = TRUE,
               nullhyp = "qapspp",
               reps = 3000)
M1.l <- summary(M1)
M1.l$names <- c("Intercept", "Fr_net_t1")

# if you want to save it
saveRDS(M1.l, file = "model_1_qap.rds")

# for Canteen
M2 <- netlogit(dv, 
               list(t1_fr, t1_can), # predictors are here
               intercept = TRUE,
               mode = "graph", diag = TRUE,
               nullhyp = "qapspp",
               reps = 3000)
M2.l <- summary(M2)
M2.l$names <- c("Intercept", "Fr_net_t1", "Can_net_t1")

# if you want to save it
saveRDS(M2.l, file = "model_2_qap_summary.rds")

# for non-canteen
M3 <- netlogit(dv, 
               list(t1_fr, t1_ncan), # predictors are here
               intercept = TRUE,
               mode = "graph", diag = TRUE,
               nullhyp = "qapspp",
               reps = 3000)
M3.l <- summary(M3)
M3.l$names <- c("Intercept", "Fr_net_t1", "Ncan_net_t1")

# if you want to save it
saveRDS(M3.l, file = "model_3_qap_summary.rds")

# for library
M4 <- netlogit(dv, 
               list(t1_fr, t1_lib), # predictors are here
               intercept = TRUE,
               mode = "graph", diag = TRUE,
               nullhyp = "qapspp",
               reps = 3000)
M4.l <- summary(M4)
M4.l$names <- c("Intercept", "Fr_net_t1", "Lib_net_t1")

# if you want to save it
saveRDS(M4.l, file = "model_4_qap_summary.rds")

# # for outside
# M5 <- netlogit(dv, 
#                list(t1_fr, t1_out), # predictors are here
#                intercept = TRUE,
#                mode = "graph", diag = TRUE,
#                nullhyp = "qapspp",
#                reps = 3000)
# M5.l <- summary(M5)
# M5.l$names <- c("Intercept", "Fr_net_t1", "Out_net_t1")

# # if you want to save it
# saveRDS(M5.l, file = "model_5_qap_summary.rds")


# all situational networks

M6 <- netlogit(dv, 
               list(t1_fr,
                    t1_can,
                    t1_ncan,
                    t1_lib), # predictors are here
               intercept = TRUE,
               mode = "graph", diag = TRUE,
               nullhyp = "qapspp",
               reps = 3000)
M6.l <- summary(M6)
M6.l$names <- c("Intercept", "Fr_net_t1", 
                "Can_net_t1",
                "Ncan_net_t1",
                "Lib_net_t1")
                #"Out_net_t1")

# if you want to save it
saveRDS(M6.l, file = "model_6_qap_summary.rds")


