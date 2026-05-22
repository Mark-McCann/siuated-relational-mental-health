#########################

##PURPOSE

##ERGM script to create simulated networks for ABM

##INPUT

#School unsituated network data

##OUTPUT
#Simulated neworks with positive and negative ties

############################

##load in the header file

####read in attribute data
df1 <- read.csv("SAOM_input_data_school_year_1.csv")
df1$X <- NULL
df3 <- read.csv("SAOM_input_data_school_year_3.csv")
df3$X <- NULL
df5 <- read.csv("SAOM_input_data_school_year_5.csv")
df5$X <- NULL
df1$year <- 1
df3$year <- 3
df5$year <- 5

full.df <- rbind(df1,df3)
full.df <- rbind(full.df,df5)

dim(full.df)
table(full.df$socits_ID, useNA = "ifany")

full.df <- full.df[!is.na(full.df$socits_ID),] 

####Temporarily impute data for ERGMs. Replace with proper imputation later 
full.df$Identity <- as.factor(full.df$Identity)

library(mice)
imp <- mice(full.df, maxit=0, print=F)
imp$method # Fix up some missing equations
imp$loggedEvents
imp$formulas


pred <- quickpred(
  full.df,
  mincor = 0.1,
  minpuc = 0.08,
  method = "spearman"
)
imputed_data <- mice(full.df,
                     m = 1,
                     maxit = 40,
                     predictorMatrix = pred,
                     method = imp$method,
                     printFlag = T,
                     seed= 2530,
)

plot(imputed_data)

for (var in colnames(imputed_data$data)[c( 2:dim(imputed_data$data)[2])]) {
  print(densityplot(imputed_data, as.formula(paste0("~ ", var,"| .imp"))) ) # blue is observed, red is imputed
}

full.df <- complete(imputed_data,1)

######Create combined network

load("4000_Pos_nets.rdata")
load("4000_Neg_nets.rdata")      


#Load in pos and neg networks
pos.prep <- list()
neg.prep <- list()
pos      <- list()
neg      <- list()
posneg   <- list()
posneg.list.format <- list()
year <- 1
for (year in 1:3){
pos.prep[[year]] <- soc_net[[year]]
neg.prep[[year]] <- socn_net[[year]]
# Get all unique node IDs from both graphs
all_nodes <- union(V(pos.prep[[year]])$name, V(neg.prep[[year]])$name)
# Create new graphs with all nodes but no edges
pos_all_nodes <- make_empty_graph(directed = is_directed(pos.prep[[year]])) + vertices(all_nodes)
neg_all_nodes <- make_empty_graph(directed = is_directed(neg.prep[[year]])) + vertices(all_nodes)

# Add original edges from pos and neg to the new graphs
# For pos
pos_edges <- as_edgelist(pos.prep[[year]], names = TRUE)
pos_all_nodes <- add_edges(pos_all_nodes, t(pos_edges))
# For neg
neg_edges <- as_edgelist(neg.prep[[year]], names = TRUE)
neg_all_nodes <- add_edges(neg_all_nodes, t(neg_edges))

pos[[year]] <- asNetwork(pos_all_nodes)
neg[[year]] <- asNetwork(neg_all_nodes)

class(pos[[year]])
###Label the edges
pos[[year]] <- network::set.edge.attribute(pos[[year]], "type", "pos")
neg[[year]] <- network::set.edge.attribute(neg[[year]], "type", "neg")

##Recode gender as binary boy/man to improve estimation
full.df$boy <- ifelse(full.df$Identity == "Boy", 1, 0)
# Add node attributes
for (attr_name in names(full.df)[c(2,8)]) {
  if (attr_name != "socits_ID") {
    network::set.vertex.attribute(pos[[year]], attr_name, full.df[[attr_name]])
    network::set.vertex.attribute(neg[[year]], attr_name, full.df[[attr_name]])
  }
}
# Step 1: Ensure socits_ID is character to match vertex names
full.df$socits_ID <- as.character(full.df$socits_ID)
# Step 2: Get vertex names from the network object
vertex_names <- network::get.vertex.attribute(pos[[year]], "vertex.names")
# Step 3: Loop through each row in full.df and assign attributes
for (i in seq_len(nrow(full.df))) {
  id <- full.df$socits_ID[i]
  match_index <- which(vertex_names == id)
  
  if (length(match_index) == 1) {
    for (col in c("stress_LPA_mod1_tp1","boy")) {
      network::set.vertex.attribute(pos[[year]], col, full.df[[col]][i], v = match_index)
      network::set.vertex.attribute(neg[[year]], col, full.df[[col]][i], v = match_index)
    }
  }
}

node_colors <- ifelse(network::get.vertex.attribute(pos[[year]], "boy") == 1, "blue", "red")
node_colors <- ifelse(network::get.vertex.attribute(neg[[year]], "boy") == 1, "blue", "red")

# Plot the network
# plot(pos[[year]],
#      displaylabels = FALSE,
#      vertex.col = node_colors,
#      vertex.cex = 1.5,
#      edge.col = "gray",
#      arrowhead.cex = 0.5,
#      main = "Positive ties Layout check")
# 
# plot(neg[[year]],
#      displaylabels = FALSE,
#      vertex.col = node_colors,
#      vertex.cex = 1.5,
#      edge.col = "gray",
#      arrowhead.cex = 0.5,
#      main = "Negative ties Layout check")

posneg[[year]] <- Layer(pos = pos[[year]], neg = neg[[year]])
posneg.list.format[[year]] <- Layer(list(pos = pos[[year]], neg = neg[[year]]))
}

######Take out of lists for model building 
pos1 <- pos[[1]]
neg1 <- neg[[1]]
posneg1 <- posneg[[1]]
posneg1.list <- posneg.list.format[[1]]
####Try on undirected network first 
igpos1 <- asIgraph(pos1)
undir_pos1 <- as.undirected(igpos1)
undir_pos1 <- asNetwork(undir_pos1)

igneg1 <- asIgraph(neg1)
undir_neg1 <- as.undirected(igneg1)
undir_neg1 <- asNetwork(undir_neg1)

#Build multilayer network
undir_posneg1 <- Layer(pos = undir_pos1, neg = undir_neg1)

target.stats <- summary(undir_posneg1 ~ 
                  # the L() denotes a layer-specific effect i.e. friend layer or negative layer
                  L( ~ edges +  
                       gwdegree +
                       nodematch("boy") + ####Boys more likely to nominate boys than girls/trans nb
                       nodefactor("boy") + # boys more likely to be named
                       gwesp()
                     ,~ pos) +  # Friend of a friend is a friend 
                  L( ~ edges +    # how common are negative ties + reciprocated ties
                       nodematch("boy") + ####Boys more likely to nominate boys than girls/trans nb
                       nodefactor("boy") + # boys more likely to be named
                       isolates
                     ,  ~ neg) + # People are likely to have no negative ties
                 L(~ edges, ~xor(pos , neg))   
                 )
##############Model with substitutability on multiplex edges

#Base model is:
#     pos edges, gender match and node factor
#     neg edges - no strong evidence of gender patternining and visually
#                 doesn't appear to be much clustering.
#                 adding isolates causes convergence issues, but visually very apparent
#     Term for pos.neg overlap, using substitution term

##Model degenerates when including pos degree 1 and neg isolates together  
##Model degenerates when including pos degree 1 alone 

#Model with balance and gwesp(0.15) converges, but
      #still underestimates the clustering and 
      # degree distrbution is way off

# Adding degree1.5 to the model with balance and gwesp degenerates after around 11 iterations

# Increased gwesp to 0.55 - converged OK, simulations look a little better
start.time <- Sys.time()
undir_model <- ergm(undir_posneg1 ~ 
                  # the L() denotes a layer-specific effect i.e. friend layer or negative layer
                  L( ~ edges +  
#                      degree1.5 + # also degenerates
#                      meandeg + # Doesn't degenerate, but doesn't add to model fit
#                       gwdegree(0.61, fixed = T) +
#                       degcor # tendency for high/low degree nodes to be connected - throws an NA error 
                      + nodematch("boy") + ####Boys more likely to nominate boys than girls/trans nb
                        nodefactor("boy")   # boys more likely to have ties
#                      + gwesp(0.05, fixed = T) # Doesn't degenerate with balance term included - takes 1.15hours
                       + gwesp(0.85, fixed = T) # Doesn't degenerate with balance term included
#                      + opentriad degenerates
#                      + triadcensus(2:3) # 201 or 301 count two edge or three edge triads - also degenerates
                       + balance # Undirected balanced triads have an odd number of ties (i.e., 1 and 3).
#                                  balance is only triadic term not causing degeneracy
                     ,~ pos) +  # Friend of a friend is a friend 
                L( ~ edges  #+   # how common are negative ties 
#                       nodematch("boy")  +  ####Boys more likely to nominate boys than girls/trans nb
#                       degree(0:2)                        
#                      + isolates # People are likely to have no negative ties - degenerates
                       + nodefactor("boy")  # boys more likely to be named
                       ,  ~ neg) + 
                  L(~ edges, ~(pos | neg))  #A positive tie reduces likelihood of a negative tie
               ,control = control.ergm(
                          MCMC.samplesize = 1680,
                          MCMC.interval = 100,
                          MCMC.burnin = 5000 ,
                          seed = 125,
                          parallel = 45,
                          parallel.type = "PSOCK",
                          MCMC.runtime.traceplot = TRUE, # Allows you to inspect chain mixing/degeneracy in real time
                          MCMLE.maxit = 50
                     ) 
               )
end.time <- Sys.time()
undir_model$stamp <- end.time - start.time 
summary(undir_model)
undir_model$stamp

#Check MCMC convergence
chains <- undir_model$sample
mcmc_chains <- lapply(chains, as.mcmc)
mcmc_list <- as.mcmc.list(mcmc_chains)

effectiveSize(mcmc_list)
gelman.diag(mcmc_list)
traceplot(mcmc_list)

 # pdf("diagnostics undir_model.pdf")
 # mcmc.diagnostics(undir_model)
 # dev.off()

#Check goodness of fit
gof_undir_model <- gof(undir_model,
                    GOF = ~model + distance + espartners + triadcensus,
                    control = control.gof.ergm(parallel = 20, parallel.type = "PSOCK"))
pdf("gof undir_model.pdf")
plot(gof_undir_model)
dev.off()

# #Fit looks way off. Must be an issue with the multi.ergm format.
# undir_model_pos <- ergm(undir_posneg1 ~ 
#                   # the L() denotes a layer-specific effect i.e. friend layer or negative layer
#                        edges +  
#                       + nodematch("boy") + ####Boys more likely to nominate boys than girls/trans nb
#                         nodefactor("boy")   # boys more likely to have ties
#                        + gwesp(0.85, fixed = T) # Doesn't degenerate with balance term included
#                        + balance # Undirected balanced triads have an odd number of ties (i.e., 1 and 3).
#                      ,~ pos   # Friend of a friend is a friend 
#   , control = control.ergm(
#                           # MCMC.samplesize = 1680,
#                           # MCMC.interval = 100,
#                           # MCMC.burnin = 5000 ,
#                           seed = 125,
#                         #  parallel = 15,
#                         #  parallel.type = "PSOCK",
#                           MCMC.runtime.traceplot = TRUE, # Allows you to inspect chain mixing/degeneracy in real time
#                           MCMLE.maxit = 50
#                      )
# )
# 
# Fit separate models and run run gof() on each

###Fit looks way off. Must be an issue with multi layers

simnum = 50
for (simnodes in c(200, 228, 300, 400, 500)){

net_pos <- network.initialize(simnodes, directed = F)
net_neg <- network.initialize(simnodes, directed = F)
# Assign 'boy' attribute as a factor with levels 0 and 1
boy_values <- sample(c(0, 1), simnodes, replace = TRUE)
net_pos %v% "boy" <- boy_values
net_neg %v% "boy" <- boy_values
network::get.vertex.attribute(net_pos,"boy")
network::get.vertex.attribute(net_neg,"boy")

# Combine the two layers into one multiplex network
#combined_net <- Layer(list(pos = net_pos, neg = net_neg)) 
combined_net <- Layer(pos = net_pos, neg = net_neg) 

# # Simulate from the ERGM model using the combined network as the basis
# simulated_net <- simulate(undir_model, nsim = 1, seed = 42, 
#                           basis = combined_net,
#                           coef = coef(undir_model)
#                           )
###Changing size of network threw an error as not reading the the gwesp coefficient
#   manually read in coefs
co <- coef(undir_model)
co <- as.numeric(co)

# Simulate from the ERGM model using the combined network as the basis
simulated_net <- simulate(
  combined_net~ L(~ edges + 
                          nodematch("boy")
                        + nodefactor("boy")
                        + gwesp(0.85, fixed = T)
                        + balance,
                        ~ pos) 
                     + L( ~ edges + 
                            nodefactor("boy"),
                          ~ neg) 
                     + L( ~ edges, ~ (pos |neg)),
  nsim = simnum,
  seed = 42,
  coef = co
)


##   Lines below are for checking the simulations on a single run,
##      it's hashed out to loop through creating the networks
####Save some network stats
# simstats <- summary(simulated_net ~
#                  L( ~ edges +
#                          gwdegree(cutoff = 300) + the degree looked weird after moving to
                                                    # node numbers above observed 
#                          degree(0:5) +
#                          nodematch("boy") + ####Boys more likely to nominate boys than girls/trans nb
#                          nodefactor("boy") +  # boys more likely to have ties
#                          gwesp()
#                      ,~ pos) +  # Friend of a friend is a friend
#                  L( ~ edges +    # how common are negative ties
#                          nodematch("boy") +
#                          isolates
#                        ,  ~ neg) + # People are likely to have no negative ties
#                  L(~ edges, ~xor(pos , neg)) +
#                  L(~ edges, ~(pos | neg))
# 
# )
#  simstats
# 
# ##Add observed stats
# simstats <- rbind(simstats,summary(undir_posneg1 ~ 
#                  L( ~ edges +  
#                          gwdegree() +
#                          degree(0:5) +
#                          nodematch("boy") + ####Boys more likely to nominate boys than girls/trans nb
#                          nodefactor("boy") +  # boys more likely to have ties
#                          gwesp()
#                      ,~ pos) +  # Friend of a friend is a friend 
#                  L( ~ edges +    # how common are negative ties 
#                        nodematch("boy") + 
#                        isolates
#                        ,  ~ neg) + # People are likely to have no negative ties
#                  L(~ edges, ~xor(pos , neg)) + 
#                  L(~ edges, ~(pos | neg))  
# ))
# ##Different number of nodes in sim and observed
# simstats
# tail(simstats)
###Eyeballing, looks ok, underestimated triads above 5 or 6
#             also underestimates negative isolates, but that term kept degenerating

# Extract the network
# net <- simulated_net[[1]]
# net <- uncombine_network(simulated_net[[1]])
# #plot one or other below
# net <- net[[1]] # pos
# # Set node colors based on 'boy' attribute
# node_colors <- ifelse(network::get.vertex.attribute(net, "boy") == 1, "blue", "pink")
# # Plot using statnet's plot.network
# plot(net, vertex.col = node_colors,
#    #  edge.col = edge_colors,
#      vertex.cex = 0.5,
#      vertex.size = 0.1,
#      edge.lwd = .5,
#      displaylabels = FALSE,
#      arrowhead.cex = .3,
#      main = "Simulated positive ties")
# 
# #Looks sort of like a real network for S1s
# net <- simulated_net[[1]]
# net <- uncombine_network(simulated_net[[1]])
# net <- net[[2]] # neg
# # Set node colors based on 'boy' attribute
# node_colors <- ifelse(network::get.vertex.attribute(net, "boy") == 1, "blue", "pink")
# # Plot using statnet's plot.network
# plot(net, vertex.col = node_colors,
#    #  edge.col = edge_colors,
#      vertex.cex = 0.5,
#      vertex.size = 0.1,
#      edge.lwd = .5,
#      displaylabels = FALSE,
#      arrowhead.cex = .3,
#      main = "Simulated negative ties")
# 
# ###Seems reasonable for negative ties. 
# 
# getwd()
save(simulated_net, file = paste0("Multilayer_ERGM_S1_simulations_undirected_nsims_", simnum, "_n_", simnodes, ".rds"))

# save edgelists for each layer
for(i in 1:simnum) {
  net <- uncombine_network(simulated_net[[i]])
  ###Pos edgelist
  edgelist1 <- as.edgelist(net[[1]])
  # Save to CSV
  edgelist_df1 <- as.data.frame(edgelist1)
  colnames(edgelist_df1) <- c("from", "to")
  getwd()
  write.csv(
    edgelist_df1,
    paste0("Multilayer_ERGM_S1_simulations_undirected_positive_edgelist_sim_", i, "_n_ ", simnodes,".csv"),
    row.names = FALSE
  )
  
  ####Neg edgelist
  edgelist2 <- as.edgelist(net[[2]])
  # Save to CSV
  edgelist_df2 <- as.data.frame(edgelist2)
  colnames(edgelist_df2) <- c("from", "to")
  getwd()
  write.csv(
    edgelist_df2,
    paste0("Multilayer_ERGM_S1_simulations_undirected_negative_edgelist_sim_", simnum, "_n_ ", simnodes,".csv"),
    row.names = FALSE
  )

}

##The gender homophily is quite high in S1 / age 11.
#    and produces a quite segregated structure
#    To reduce this in the simulations, change the nodematch coefficient 
co.changed <- co
co.changed[2] <- 0.2
#Run simulations again
simulated_net <- simulate(
  combined_net~ L(~ edges + 
                          nodematch("boy")
                        + nodefactor("boy")
                        + gwesp(0.85, fixed = T)
                        + balance,
                        ~ pos) 
                     + L( ~ edges + 
                            nodefactor("boy"),
                          ~ neg) 
                     + L( ~ edges, ~ (pos |neg)),
  nsim = 5,
  seed = 42,
  coef = co.changed
)
save(simulated_net, file = paste0("Multilayer_ERGM_S1_simulations_undirected_reduced_gender_homophily_nsims_", simnum, "_n_", simnodes, ".rds"))

}


# # Recombine edgelists again to plot
# 
# test_graph <- dplyr::bind_rows(edgelist_df1, edgelist_df2, .id = "layer") |>
#   dplyr::select(from, to, layer) |>
#   graph_from_data_frame(directed = TRUE) |>
#   asNetwork()
# 
# plot(test_graph)
# 
# edge_layers <- network::get.edge.attribute(test_graph, "layer")
# unique_layers <- unique(edge_layers)
# layer_colors <- setNames(c("blue", "red"), unique_layers)
# edge_colors <- layer_colors[as.character(edge_layers)]
# 
# # Plot the network
# plot(test_graph,
#      edge.col = edge_colors,
#      vertex.col = "gray",
#      vertex.cex = 1.5,
#      edge.lwd = 1.2,
#      arrowhead.cex = 0.5,
#      displaylabels = FALSE,
#      main = "Simulated multilayer network")
# 

########################################################################
########################################################################
########################################################################

####Fit a model to describe the positive and negative network structure

#####Take the undirected model above and retry it.

#remove nodefactor boy from neg. 
#gwesp .85 degenerates
#gwesp .15 degenerates
#gwesp .05 converged ok
#gwesp .1 converged ok  - sim plots look pretty good. GOF still miles off
# Add mutual in pos

start.time <- Sys.time()

dir_mod <- ergm(posneg1 ~ 
 # the L() denotes a layer-specific effect i.e. friend layer or negative layer
                  L( ~ edges +  
                       mutual
                      + nodematch("boy") + ####Boys more likely to nominate boys than girls/trans nb
                      nodeifactor("boy")   # boys more likely to receive ties
                     + nodeofactor("boy")   # boys more likely to send ties
                      + gwesp(0.14, fixed = T) # degenerated with balance term included 
                      + balance # Undirected balanced triads have an odd number of ties (i.e., 1 and 3).
                     ,~ pos) +  # Friend of a friend is a friend 
                  L( ~ edges  #+   # how common are negative ties 
#                       + nodeofactor("boy")  # boys more likely to be named
                       ,  ~ neg) + 
                  L(~ edges, ~(pos | neg))  
               ,control = control.ergm(
                          MCMC.samplesize = 1680,# 000,
                          MCMC.interval = 39,# 00,
                          MCMC.burnin = 5000 ,#410,
#                          seed = 125, #1 d2e not found error, looks like something about tolerance checks
                          seed = 2125, #2 gets stuck with new seed 
                          parallel = 15,
                          parallel.type = "PSOCK",
                          MCMC.runtime.traceplot = TRUE,
                          MCMLE.maxit = 50
                     ) 
               )

end.time <- Sys.time()
dir_mod$stamp <- end.time - start.time 
dir_mod$stamp
summary(dir_mod)

#Check MCMC convergence
chains <- undir_model$sample
mcmc_chains <- lapply(chains, as.mcmc)
mcmc_list <- as.mcmc.list(mcmc_chains)

effectiveSize(mcmc_list)
gelman.diag(mcmc_list)
traceplot(mcmc_list)

 # pdf("diagnostics dir_model.pdf")
 # mcmc.diagnostics(dir_model)
 # dev.off()

#Check goodness of fit
# gof_dir_mod <- gof(dir_mod,
#                     GOF = ~model + distance + espartners + triadcensus,
#                     control = control.gof.ergm(parallel = 20, parallel.type = "PSOCK"))
# pdf("gof dir_model.pdf")
# plot(gof_dir_model)
# dev.off()

simnum = 50
for (simnodes in c(200, 228, 300, 400, 500)){

net_pos <- network.initialize(simnodes, directed = T)
net_neg <- network.initialize(simnodes, directed = T)
# Assign 'boy' attribute as a factor with levels 0 and 1
boy_values <- sample(c(0, 1), simnodes, replace = TRUE)
net_pos %v% "boy" <- boy_values
net_neg %v% "boy" <- boy_values

# Combine the two layers into one multiplex network
#combined_net <- Layer(list(pos = net_pos, neg = net_neg)) 
combined_net <- Layer(pos = net_pos, neg = net_neg) 

# # Simulate from the ERGM model using the combined network as the basis
# simulated_net <- simulate(undir_model, nsim = 1, seed = 42, 
#                           basis = combined_net,
#                           coef = coef(undir_model)
#                           )
###Changing size of network threw an error as not reading the the gwesp coefficient
#   manually read in coefs
co <- coef(dir_mod)
co <- as.numeric(co)

# Simulate from the ERGM model using the combined network as the basis
simulated_net <- simulate(
  combined_net ~ L(
    ~ edges + mutual + nodematch("boy") + nodeifactor("boy") +
      nodeofactor("boy") + gwesp(0.14, fixed = T) + balance,
    ~ pos
  ) +
    L( ~ edges, ~ neg) + L( ~ edges, ~ (pos | neg)),
  nsim = simnum,
  seed = 42,
  coef = co
)

###Directed network not looking that realistic at the moment

# 
# ##   Lines below are for checking the simulations on a single run,
# ##      it's hashed out to loop through creating the networks
# ####Save some network stats
# simstats <- summary(simulated_net ~
#                  L( ~ edges +
#                          gwidegree() + #the degree looked weird after moving to
# #node numbers above observed
#                         gwodegree() +
#                          nodematch("boy") + ####Boys more likely to nominate boys than girls/trans nb
#                          nodefactor("boy") +  # boys more likely to have ties
#                          gwesp()
#                      ,~ pos) +  # Friend of a friend is a friend
#                  L( ~ edges +    # how common are negative ties
#                          nodematch("boy") +
#                          isolates
#                        ,  ~ neg) + # People are likely to have no negative ties
#                  L(~ edges, ~xor(pos , neg)) +
#                  L(~ edges, ~(pos | neg))
# )
#   simstats
# # 
# # ##Add observed stats
#  simstats <- rbind(simstats,summary(posneg1 ~
#                   L( ~ edges +
#                          gwidegree() +
#                         gwodegree() +
#                          nodematch("boy") + ####Boys more likely to nominate boys than girls/trans nb
#                          nodefactor("boy") +  # boys more likely to have ties
#                          gwesp()
#                      ,~ pos) +  # Friend of a friend is a friend
#                  L( ~ edges +    # how common are negative ties
#                          nodematch("boy") +
#                          isolates
#                        ,  ~ neg) + # People are likely to have no negative ties
#                  L(~ edges, ~xor(pos , neg)) +
#                  L(~ edges, ~(pos | neg))
# ))
# # ##Different number of nodes in sim and observed
# # simstats
#  tail(simstats)

# Extract the network
# net <- simulated_net[[1]]
# net <- uncombine_network(simulated_net[[1]])
# #plot one or other below
# net <- net[[1]] # pos
# # Set node colors based on 'boy' attribute
# node_colors <- ifelse(network::get.vertex.attribute(net, "boy") == 1, "blue", "pink")
# # Plot using statnet's plot.network
# plot(net, vertex.col = node_colors,
#    #  edge.col = edge_colors,
#      vertex.cex = 0.5,
#      vertex.size = 0.1,
#      edge.lwd = .5,
#      displaylabels = FALSE,
#      arrowhead.cex = .3,
#      main = "Simulated positive ties")
# 
# #Looks sort of like a real network for S1s
# net <- simulated_net[[1]]
# net <- uncombine_network(simulated_net[[1]])
# net <- net[[2]] # neg
# # Set node colors based on 'boy' attribute
# node_colors <- ifelse(network::get.vertex.attribute(net, "boy") == 1, "blue", "pink")
# # Plot using statnet's plot.network
# plot(net, vertex.col = node_colors,
#    #  edge.col = edge_colors,
#      vertex.cex = 0.5,
#      vertex.size = 0.1,
#      edge.lwd = .5,
#      displaylabels = FALSE,
#      arrowhead.cex = .3,
#      main = "Simulated negative ties")
# # 
# 
# getwd()
save(simulated_net, file = paste0("Multilayer_ERGM_S1_simulations_directed_nsims_", simnum, "_n_", simnodes, ".rds"))

# save edgelists for each layer
for(i in 1:simnum) {
  net <- uncombine_network(simulated_net[[i]])
  ###Pos edgelist
  edgelist1 <- as.edgelist(net[[1]])
  # Save to CSV
  edgelist_df1 <- as.data.frame(edgelist1)
  colnames(edgelist_df1) <- c("from", "to")
  getwd()
  write.csv(
    edgelist_df1,
    paste0("Multilayer_ERGM_S1_simulations_directed_positive_edgelist_sim_", i, "_n_ ", simnodes,".csv"),
    row.names = FALSE
  )
  
  ####Neg edgelist
  edgelist2 <- as.edgelist(net[[2]])
  # Save to CSV
  edgelist_df2 <- as.data.frame(edgelist2)
  colnames(edgelist_df2) <- c("from", "to")
  getwd()
  write.csv(
    edgelist_df2,
    paste0("Multilayer_ERGM_S1_simulations_directed_negative_edgelist_sim_", simnum, "_n_ ", simnodes,".csv"),
    row.names = FALSE
  )

}

##The gender homophily is quite high in S1 / age 11.
#    and produces a quite segregated structure
#    To reduce this in the simulations, change the nodematch coefficient 
co.changed <- co
co.changed[2] <- 0.2
#Run simulations again
simulated_net <- simulate(
  combined_net~ L(~ edges + mutual + nodematch("boy") + nodeifactor("boy") +
      nodeofactor("boy") + gwesp(0.14, fixed = T) + balance,
    ~ pos
  ) +
    L( ~ edges, ~ neg) + L( ~ edges, ~ (pos | neg)),
  nsim = 5,
  seed = 42,
  coef = co.changed
)
save(simulated_net, file = paste0("Multilayer_ERGM_S1_simulations_directed_reduced_gender_homophily_nsims_", simnum, "_n_", simnodes, ".rds"))

}
