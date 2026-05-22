# SL developed this script

#############
#  Purpose  #
#############

# Run ERGMs 


#########################
#                       #
#    Load packages      #
#                       #
#########################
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


# read in the networks
#########For Stress
#soc_net <- readRDS("4000_Pos_nets.rds")

soc_net <- rio::import("4000_Pos_nets_time1_bounded.rds")

# clean the networks
# Find those starting with "9001"
vnames <- V(soc_net[[1]])$name # why is one NA? delete_vertices(g, V(g)[is.na(name)])
to_delete <- grepl("^9001", vnames)

# Delete them
g1 <- delete_vertices(soc_net[[1]], V(soc_net[[1]])[to_delete])
gorder(g1) # 186 #for new bounded data 168

vnames <- V(soc_net[[2]])$name # same here
to_delete <- grepl("^9001", vnames)


# Delete them
g2 <- delete_vertices(soc_net[[2]], V(soc_net[[2]])[to_delete])

gorder(g2) # 72 #for new bounded data 62

vnames <- V(soc_net[[3]])$name # and here!!!
to_delete <- grepl("^9001", vnames)

# Delete them
g3 <- delete_vertices(soc_net[[3]], V(soc_net[[3]])[to_delete])
gorder(g3) # 162 #for new bounded data 99



# read in the dataframe with attribute of interest as factors


df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_3_timepoint_1_num_bounded_with_means_imp_1.csv"))
colnames(df)
nrow(df) # 194 #for new bounded data 334
length(unique(df$socits_ID)) # 193 #for new bounded data 334

# Missing values for LPA group? # 131 in whole dataset

table(df$stress_LPA_mod1, useNA = "ifany") 

df$stress_LPA_mod1 <- as.factor(df$stress_LPA_mod1)


df$gender_identity <- df$Identity
table(df$gender_identity, useNA = "ifany") # no NAs   #for new bounded data   


df$gender_identity <- ifelse(df$gender_identity == 3, 2, df$gender_identity)
df$gender_identity <-as.factor(df$gender_identity)
table(df$gender_identity, useNA = "ifany")



###############################################################
#    Networks for ERGMs  
###############################################################
# LPA membership variable - check - 
#str(#variable) # if not a factor set it to factor

#prop.table(table(#variable)) # look at the group membership 

# pick SY 1 network for start

# A1 <- soc_net[[1]]
# A2 <- soc_net[[2]]
# A3 <- soc_net[[3]]

A1 <- g1
A2 <- g2
A3 <- g3


Aadj1 <- as_adjacency_matrix(A1)
Aadj2 <- as_adjacency_matrix(A2)
Aadj3 <- as_adjacency_matrix(A3)

# create networks 


Net1 <- network(Aadj1, directed = TRUE)

Net2 <- network(Aadj2, directed = TRUE)

Net3 <- network(Aadj3, directed = TRUE)

node_names1 <- get.vertex.attribute(Net1, "vertex.names")
node_names2 <- get.vertex.attribute(Net2, "vertex.names")
node_names3 <- get.vertex.attribute(Net3, "vertex.names")

# match attributes (LPA, but also gender?)

str(df$socits_ID)
str(node_names1)
df <- df %>% dplyr::mutate(socits_ID = as.character(socits_ID))
str(df$socits_ID)
str(node_names1)

match1 <- df[match(node_names1, df$socits_ID), ]
match2 <- df[match(node_names2, df$socits_ID), ]
match3 <- df[match(node_names3, df$socits_ID), ]
LPA1 <- match1$stress_LPA_mod1
LPA2 <- match2$stress_LPA_mod1
LPA3 <- match3$stress_LPA_mod1
table(LPA1)
table(LPA2)
table(LPA3)
# replace NA with another category
LPA1 <- ifelse(is.na(LPA1), "unknown", LPA1)
table(LPA1)
LPA2 <- ifelse(is.na(LPA2), "unknown", LPA2)
table(LPA2)
LPA3 <- ifelse(is.na(LPA3), "unknown", LPA3)
table(LPA3)

# delete unknowns from networks and attributes

to_drop1 <- which(LPA1 == "unknown")
Net1 <- delete.vertices(Net1, to_drop1)
set.vertex.attribute(Net1, "LPA1", value = LPA1[-to_drop1])

to_drop2 <- which(LPA2 == "unknown")
Net2 <- delete.vertices(Net2, to_drop2)
set.vertex.attribute(Net2, "LPA2", value = LPA2[-to_drop2])

to_drop3 <- which(LPA3 == "unknown")
Net3 <- delete.vertices(Net3, to_drop3)
set.vertex.attribute(Net3, "LPA3", value = LPA3[-to_drop3])


# for gender - not necessary atm
# Gender1 <- match1$gender_identity 
# Gender2 <- match2$gender_identity
# Gender3 <- match3$gender_identity
# table(Gender1, useNA = "ifany")
# table(Gender2, useNA = "ifany")
# table(Gender3, useNA = "ifany")


# set the attribute
# network::set.vertex.attribute(Net1, "LPA1", LPA1)
# network::set.vertex.attribute(Net2, "LPA2", LPA2)
# network::set.vertex.attribute(Net3, "LPA3", LPA3)

#network::set.vertex.attribute(Net, "Gender", Gender)
# 
# table(get.vertex.attribute(Net1, "LPA1"),useNA = "ifany")
# table(get.vertex.attribute(Net1, "vertex.names"),useNA = "ifany")



#cbind(LPA, node_names)


x1 <- mixingmatrix(Net1, "LPA1")

x2 <- mixingmatrix(Net2, "LPA2")

x3 <- mixingmatrix(Net3, "LPA3")

x1
x2
x3

x1m <- as.matrix(x1)
class(x1m)


# Function

mixing_percentages <- function(mm, digits = 1) {
  tab <- as.matrix(mm)
  if ("Sum" %in% rownames(tab)) tab <- tab[rownames(tab) != "Sum", , drop = FALSE]
  if ("Sum" %in% colnames(tab)) tab <- tab[, colnames(tab) != "Sum", drop = FALSE]
  
  rp <- prop.table(tab, 1) * 100
  cp <- prop.table(tab, 2) * 100
  
  rp <- cbind(round(rp, digits), Sum = round(rowSums(rp), digits))
  cp <- rbind(round(cp, digits), Sum = round(colSums(cp), digits))
  
  list(row_percent = as.data.frame(rp), col_percent = as.data.frame(cp))
}
x1a <- x1
res1 <- mixing_percentages(x1, digits = 1)
x1b <- res1$row_percent
x1c <- res1$col_percent


x2a <- x2
res2 <- mixing_percentages(x2, digits = 1)
x2b <- res2$row_percent
x2c <- res2$col_percent

x3a <- x3
res3 <- mixing_percentages(x3, digits = 1)
x3b <- res3$row_percent
x3c <- res3$col_percent

# save the tables?

#        To
# From   

write.xlsx(x1b, "Mix_mat_Row_prct_sy1.xlsx", rowNames = T)
write.xlsx(x1c, "Mix_mat_Col_prct_sy1.xlsx", rowNames = T)

write.xlsx(x2b, "Mix_mat_Row_prct_sy3.xlsx", rowNames = T)
write.xlsx(x2c, "Mix_mat_Col_prct_sy3.xlsx", rowNames = T)

write.xlsx(x3b, "Mix_mat_Row_prct_sy5.xlsx", rowNames = T)
write.xlsx(x3c, "Mix_mat_Col_prct_sy5.xlsx", rowNames = T)

# seeting ERGMs

##########
# Net 1 # - sy1
#########

# null model

# to report: model1.01, model1.01a, model1.02, model1.02a &
# model1.03


#ergm::summary_formula.network(Net1 ~ edges) # has error 
Nm <- ergm(Net1~edges)
summary(Nm)
model1.01 <- ergm(Net1~edges + nodematch("LPA1"))
summary(model1.01)
model1.01a <- ergm(Net1~edges + nodematch("LPA1", diff = T))
summary(model1.01a)
model1.02 <- ergm(Net1~edges + mutual + nodematch("LPA1"))
summary(model1.02)
model1.02a <- ergm(Net1~edges + mutual + nodematch("LPA1", diff = T))
summary(model1.02a)
# Some diagnostics
mcmc.diagnostics(model1.02) # ok
Gof.02 <- gof(model1.02)
plot(Gof.02) # not great
dev.off()

# adding additional terms
OneGroup1 <- ifelse(LPA1 == "5", 1, 0)
OneGroup1 <- as.character(OneGroup1)
network::set.vertex.attribute(Net1, "OneG1", OneGroup1)

# not including transitivity
model1.03 <- ergm(Net1~edges+mutual #+ gwesp(fixed = T, decay = 0.2)
                  + nodematch("LPA1", diff = T) +
                    nodeifactor("OneG1") + nodeofactor("OneG1") ,
                  # control = control.ergm(
                  #   parallel = 10,
                  #   parallel.type = "PSOCK",
                  #   MCMC.runtime.traceplot = TRUE)
                  # ) # Allows you to inspect chain mixing/degeneracy in real time
                  )

summary(model1.03)
mcmc.diagnostics(model1.03)

#  including transitivity
model1.04 <- ergm(Net1~edges+mutual + gwesp(fixed = T, decay = 0.2)
                  + nodematch("LPA1", diff = T) +
                    nodeifactor("OneG1") + nodeofactor("OneG1") ,
                   control = control.ergm(
                     parallel = 10,
                     parallel.type = "PSOCK",
                     MCMC.runtime.traceplot = TRUE)
                   ) # Allows you to inspect chain mixing/degeneracy in real time


summary(model1.04)
mcmc.diagnostics(model1.04)

S#  including transitivity
model1.04 <- ergm(Net1~edges+mutual + gwesp(fixed = T, decay = 0.2)
                  + nodematch("LPA1", diff = T) +
                    nodeifactor("OneG1") + nodeofactor("OneG1") ,
                  control = control.ergm(
                    parallel = 10,
                    parallel.type = "PSOCK",
                    MCMC.runtime.traceplot = TRUE)
) # Allows you to inspect chain mixing/degeneracy in real time


summary(model1.04)
mcmc.diagnostics(model1.04)


##########
# Net 2 # - sy3
########


#summary(Net2 ~ edges)
Nm <- ergm(Net2~edges)
summary(Nm)
model2.01 <- ergm(Net2~edges + nodematch("LPA2"))
summary(model2.01)
model2.01a <- ergm(Net2~edges + nodematch("LPA2", diff = T))
summary(model2.01a)
model2.02 <- ergm(Net2~edges + mutual + nodematch("LPA2"))
summary(model2.02)
model2.02a <- ergm(Net2~edges + mutual + nodematch("LPA2", diff = T))
summary(model2.02a)
# Some diagnostics
mcmc.diagnostics(model2.02) # ok
Gof.02 <- gof(model2.02)
plot(Gof.02) # not great
dev.off()

# adding additional terms
OneGroup2 <- ifelse(LPA2 == "5", 1, 0)
OneGroup2 <- as.character(OneGroup2)
network::set.vertex.attribute(Net2, "OneG2", OneGroup2)

# not including transitivity
model2.03 <- ergm(Net2~edges+mutual #+ gwesp(fixed = T, decay = 0.2)
                  + nodematch("LPA2", diff = T) +
                    nodeifactor("OneG2") + nodeofactor("OneG2") ,
                  # control = control.ergm(
                  #   parallel = 10,
                  #   parallel.type = "PSOCK",
                  #   MCMC.runtime.traceplot = TRUE)
                  ) # Allows you to inspect chain mixing/degeneracy in real time)

summary(model2.03)
mcmc.diagnostics(model2.03)

model2.03x <- ergm(Net2~edges+#mutual #+ gwesp(fixed = T, decay = 0.2)
                  + nodematch("LPA2") +
                    nodeifactor("OneG2") + nodeofactor("OneG2") ,
                  # control = control.ergm(
                  #   parallel = 10,
                  #   parallel.type = "PSOCK",
                  #   MCMC.runtime.traceplot = TRUE)
) # Allows you to inspect chain mixing/degeneracy in real time)

summary(model2.03x)
mcmc.diagnostics(model2.03x)


##########
# Net 3 # - sy5
########

#summary(Net3 ~ edges)
Nm <- ergm(Net3~edges)
summary(Nm)
model3.01 <- ergm(Net3~edges + nodematch("LPA3"))
summary(model3.01)
model3.01a <- ergm(Net3~edges + nodematch("LPA3", diff = T))
summary(model3.01a)
model3.02 <- ergm(Net3~edges + mutual + nodematch("LPA3"))
summary(model3.02)
model3.02a <- ergm(Net3~edges + mutual + nodematch("LPA3", diff = T))
summary(model3.02a)
# Some diagnostics
dev.off()
mcmc.diagnostics(model3.02) 
Gof.02 <- gof(model3.02)
plot(Gof.02) # not great
dev.off()

# adding additional terms
OneGroup3 <- ifelse(LPA3 == "5", 1, 0)
OneGroup3 <- as.character(OneGroup3)
network::set.vertex.attribute(Net3, "OneG3", OneGroup3)

# not including transitivity
model3.03 <- ergm(Net3~edges+mutual #+ gwesp(fixed = T, decay = 0.2)
                  + nodematch("LPA3", diff = T) +
                    nodeifactor("OneG3") + nodeofactor("OneG3") ,
                  # control = control.ergm(
                  #   parallel = 10,
                  #   parallel.type = "PSOCK",
                   # MCMC.runtime.traceplot = TRUE)
                  ) # Allows you to inspect chain mixing/degeneracy in real time)
summary(model3.03)

summary(model1.01)
summary(model1.01a)
summary(model1.02) 
summary(model1.02a) 
summary(model1.03)
models1 <- list(model1.01,
                model1.01a,
                model1.02,
                model1.02a, 
                model1.03)

export_ergm_models_to_xlsx(models1, path = "ERGMs_summaries_models_sy1.xlsx")

summary(model2.01)
summary(model2.01a)
summary(model2.02)
summary(model2.02a)
summary(model2.03)
summary(model2.03x) # model without diff and mutual bc they had infinite coefficient estimates
models2 <- list(model2.01,
                #model2.01a,
                model2.02,
                #model2.02a, 
                model2.03x)
export_ergm_models_to_xlsx(models2, path = "ERGMs_summaries_models_sy3.xlsx")
summary(model3.01)
summary(model3.01a) 
summary(model3.02)
summary(model3.02a) 
summary(model3.03)

models3 <- list(model3.01,
                model3.01a,
                model3.02,
                model3.02a, 
                model3.03)
export_ergm_models_to_xlsx(models3, path = "ERGMs_summaries_models_sy5.xlsx")


mcmc.diagnostics(model1.03)
mcmc.diagnostics(model2.03x)
mcmc.diagnostics(model3.03)

Gof.31 <- gof(model1.03)
Gof.32x <- gof(model2.03x)
Gof.33 <- gof(model3.03)

plot(Gof.31) 
plot(Gof.32x) # excluded some parameters
plot(Gof.33) 




# adding Gender nodematch?



# nodeifactor("OneG") + nodeofactor("OneG") 
# or interaction terms with indegree and outdegree as nodecov


# Visualize network communities and LPA groups

class(Net1)
Net1
#######################################################################
#        Vizualization of communities and related descriptives
#####################################################################

#################
# Net 1
################
neti.1 <- asIgraph(Net1)
neti.1
vertex_attr_names(neti.1)
set.seed(42)
#wt <- cluster_walktrap(neti.1)
wt <- cluster_louvain(neti.1)
V(neti.1)$comm_id <- membership(wt)     # community id per vertex
N_comm.1 <- length(unique(V(neti.1)$comm_id))
N_comm.1
comm_ids <- sort(unique(V(neti.1)$comm_id))
memb <- membership(wt)

# 2) Visual styling: LPA1 colours (colorblind-safe), community border ---
# Map LPA1 (6 categories) to colours
lpa_fac <- factor(V(neti.1)$LPA1)
lpa_lvls <- levels(lpa_fac)
pal10 <- c("#007","#D55E00","#009E73","#CC79A7","darkgreen","red","grey","black","#56B4E9","#F0E442") 
lpa_cols <- setNames(rep_len(pal10, length(lpa_lvls)), lpa_lvls)
V(neti.1)$color <- lpa_cols[as.character(lpa_fac)]


# Layout 
set.seed(42)
lay <- layout_with_fr(neti.1, niter = 2000)



# Add convex hulls around communities ---
add_comm_hulls <- function(layout, memb,
                           border = "grey30",
                           fill_alpha = 0.12,
                           lwd = 2) {
  # uniform semi-transparent fill
  fill_col <- grDevices::adjustcolor("grey50", alpha.f = fill_alpha)
  for (cid in sort(unique(memb))) {
    vidx <- which(memb == cid)
    if (length(vidx) >= 3) {
      pts <- layout[vidx, , drop = FALSE]
      ch  <- grDevices::chull(pts)
      poly <- pts[c(ch, ch[1]), , drop = FALSE]  # close the polygon
      polygon(poly, border = border, col = fill_col, lwd = lwd)
    } else if (length(vidx) == 2) {
      # draw a small padded rectangle around the two points
      pts <- layout[vidx, , drop = FALSE]
      pad <- 0.015 * max(diff(range(layout[,1])), diff(range(layout[,2])))
      rect(min(pts[,1]) - pad, min(pts[,2]) - pad,
           max(pts[,1]) + pad, max(pts[,2]) + pad,
           border = border, col = fill_col, lwd = lwd)
    } # length 1 -> nothing
  }
}

# IMPORTANT: plot without rescaling so hulls align ---
xr <- range(lay[,1]); yr <- range(lay[,2])
plot(neti.1, layout = lay, rescale = FALSE, xlim = xr, ylim = yr,
     vertex.color = V(neti.1)$color,
     vertex.frame.color = "grey40",
     edge.arrow.size = 0.005,
     vertex.size = 30,
     vertex.label = NA,
     edge.color = "grey80")

# draw hulls on top (set fill_alpha = 0 for outline-only)
add_comm_hulls(lay, memb, border = "grey30", fill_alpha = 0.12, lwd = 2)
# Define descriptive labels for LPA1 categories
lpa_labels <- c(
  "Reference",
  "Negative interaction",
  "Social interaction",
  "Academics",
  "4 Below Moderate",
  "5 Highest",
  "6 Most stressed in Quad",
  "7 Higher",
  "8 High stressed for exams",
  "9 low but only stressed for exams"

)

# Use these labels in the legend
legend("centre", title = "LPA1",
       legend = lpa_labels, pch = 16, pt.cex = 1.2,
       col = lpa_cols[lpa_lvls], bty = "n")




###############################################
# Count LPA1 categories within each community
#############################################
tab <- table(community = V(neti.1)$comm_id,
             LPA1      = V(neti.1)$LPA1,
             useNA = "ifany")


tab                          # counts per community × LPA1
prop_tab <- prop.table(tab, 1) * 100   # % within each community (rows sum to 100)
tabp <- round(prop_tab, 1)
class(tabp)
tabdf <- as.data.frame(tabp)
class(tabdf)
tabdf

# to wide format

library(dplyr)
library(tidyr)

df_wide <- tabdf %>%
  mutate(LPA1 = paste0("LPA1_", LPA1)) %>%   # nicer column names
  tidyr::pivot_wider(
    names_from  = LPA1,
    values_from = Freq,
    values_fill = 0                           # fill missing combos with 0
  ) %>%
  arrange(community)

df_wide <- as.data.frame(df_wide)

df_wide
head(df_wide)

# How many LPA1 per community?
cols <- grep("^LPA1_", names(df_wide))
df_wide$N_LPA1_nonzero <- rowSums(df_wide[, cols] != 0, na.rm = TRUE)
df_wide$LPA1_prop <- round(df_wide$N_LPA1_nonzero/10,2)
df_wide<- df_wide %>% arrange(N_LPA1_nonzero) # ordered according to the decreasing homophilly in the clusters
write.xlsx(df_wide, "Prop_per_community_sy1.xlsx", rowNames = T)

N_comm.1
Mean1 <- round(mean(df_wide$LPA1_prop), 2)




#################
# Net 2
################

### 5 highest, 7 : next higher stressed group, 1 : reference , 4 : below reference 
neti.2 <- asIgraph(Net2)
neti.2
vertex_attr_names(neti.2)

wt2 <- cluster_walktrap(neti.2) 
V(neti.2)$comm_id <- membership(wt2)     # community id per vertex
N_comm.2 <- length(unique(V(neti.2)$comm_id))
N_comm.2
comm_ids <- sort(unique(V(neti.2)$comm_id))
memb <- membership(wt2)

# 2) Visual styling: LPA3 colours (colorblind-safe), community border ---
# Map LPA3 (6 categories) to colours
lpa_fac <- factor(V(neti.2)$LPA2)
lpa_lvls <- levels(lpa_fac)
pal10 <- c("#007","#D55E00","#009E73","#CC79A7","darkgreen","red","black","#56B4E9","#F0E442") 
lpa_cols <- setNames(rep_len(pal10, length(lpa_lvls)), lpa_lvls)
V(neti.2)$color <- lpa_cols[as.character(lpa_fac)]


# Layout 
set.seed(42)
lay <- layout_with_fr(neti.2, niter = 2000)



# Add convex hulls around communities ---
add_comm_hulls <- function(layout, memb,
                           border = "grey30",
                           fill_alpha = 0.12,
                           lwd = 2) {
  # uniform semi-transparent fill
  fill_col <- grDevices::adjustcolor("grey50", alpha.f = fill_alpha)
  for (cid in sort(unique(memb))) {
    vidx <- which(memb == cid)
    if (length(vidx) >= 3) {
      pts <- layout[vidx, , drop = FALSE]
      ch  <- grDevices::chull(pts)
      poly <- pts[c(ch, ch[1]), , drop = FALSE]  # close the polygon
      polygon(poly, border = border, col = fill_col, lwd = lwd)
    } else if (length(vidx) == 2) {
      # draw a small padded rectangle around the two points
      pts <- layout[vidx, , drop = FALSE]
      pad <- 0.015 * max(diff(range(layout[,1])), diff(range(layout[,2])))
      rect(min(pts[,1]) - pad, min(pts[,2]) - pad,
           max(pts[,1]) + pad, max(pts[,2]) + pad,
           border = border, col = fill_col, lwd = lwd)
    } # length 1 -> nothing
  }
}

# IMPORTANT: plot without rescaling so hulls align ---
xr <- range(lay[,1]); yr <- range(lay[,2])
plot(neti.2, layout = lay, rescale = FALSE, xlim = xr, ylim = yr,
     vertex.color = V(neti.2)$color,
     vertex.frame.color = "grey40",
     edge.arrow.size = 0.005,
     vertex.size = 30,
     vertex.label = NA,
     edge.color = "grey80")

# draw hulls on top (set fill_alpha = 0 for outline-only)
add_comm_hulls(lay, memb, border = "grey30", fill_alpha = 0.12, lwd = 2)
# Define descriptive labels for LPA1 categories
lpa_labels <- c(
  "1(Reference)",
  "10(Negative interaction)",
  "2(Social interaction)",
  "3(Academics)",
  "4(Below Moderate)",
  "5(Highest)",
  "6(Most stressed in Quad)",
  "7(Higher)",
  "8(High stressed for exams)",
  "9(low but only stressed for exams)"
  
)

# Use these labels in the legend
legend("topleft", title = "LPA2",
       legend = lpa_labels, pch = 16, pt.cex = 1.2,
       col = lpa_cols[lpa_lvls], bty = "n")


###############################################
# Count LPA3 categories within each community
#############################################
tab <- table(community = V(neti.2)$comm_id,
             LPA2      = V(neti.2)$LPA2,
             useNA = "ifany")


tab                          # counts per community × LPA3
prop_tab <- prop.table(tab, 1) * 100   # % within each community (rows sum to 100)
tabp <- round(prop_tab, 1)
class(tabp)
tabdf <- as.data.frame(tabp)
class(tabdf)
tabdf

# to wide format

df_wide2 <- tabdf %>%
  mutate(LPA2 = paste0("LPA2_", LPA2)) %>%   # nicer column names
  tidyr::pivot_wider(
    names_from  = LPA2,
    values_from = Freq,
    values_fill = 0                           # fill missing combos with 0
  ) %>%
  arrange(community)

df_wide2 <- as.data.frame(df_wide2)
df_wide2
head(df_wide2)

# How many LPA3 per community?
cols <- grep("^LPA2_", names(df_wide2))
df_wide2$N_LPA2_nonzero <- rowSums(df_wide2[, cols] != 0, na.rm = TRUE)
df_wide2$LPA2_prop <- round(df_wide2$N_LPA2_nonzero/10,2)
1/10 # min.0.17
df_wide2<- df_wide2 %>% arrange(N_LPA2_nonzero) # ordered according to the decreasing homophilly in the clusters
write.xlsx(df_wide2, "Prop_per_community_sy3.xlsx", rowNames = T)

N_comm.2
Mean2 <- round(mean(df_wide2$LPA2_prop), 2)


#################
# Net 3
################
neti.3 <- asIgraph(Net3)
neti.3
vertex_attr_names(neti.3)

wt3 <- cluster_walktrap(neti.3) 
V(neti.3)$comm_id <- membership(wt3)     # community id per vertex
N_comm.3 <- length(unique(V(neti.3)$comm_id))
N_comm.3
comm_ids <- sort(unique(V(neti.3)$comm_id))
memb <- membership(wt3)

# 2) Visual styling: LPA3 colours (colorblind-safe), community border ---
# Map LPA3 (6 categories) to colours
lpa_fac <- factor(V(neti.3)$LPA3)
lpa_lvls <- levels(lpa_fac)
pal10 <- c("#007","#D55E00","#009E73","#CC79A7","darkgreen","red","grey","black","#56B4E9","#F0E442") 
lpa_cols <- setNames(rep_len(pal10, length(lpa_lvls)), lpa_lvls)
V(neti.3)$color <- lpa_cols[as.character(lpa_fac)]


# Layout 
set.seed(42)
lay <- layout_with_fr(neti.3, niter = 2000)



# Add convex hulls around communities ---
add_comm_hulls <- function(layout, memb,
                           border = "grey30",
                           fill_alpha = 0.12,
                           lwd = 2) {
  # uniform semi-transparent fill
  fill_col <- grDevices::adjustcolor("grey50", alpha.f = fill_alpha)
  for (cid in sort(unique(memb))) {
    vidx <- which(memb == cid)
    if (length(vidx) >= 3) {
      pts <- layout[vidx, , drop = FALSE]
      ch  <- grDevices::chull(pts)
      poly <- pts[c(ch, ch[1]), , drop = FALSE]  # close the polygon
      polygon(poly, border = border, col = fill_col, lwd = lwd)
    } else if (length(vidx) == 2) {
      # draw a small padded rectangle around the two points
      pts <- layout[vidx, , drop = FALSE]
      pad <- 0.015 * max(diff(range(layout[,1])), diff(range(layout[,2])))
      rect(min(pts[,1]) - pad, min(pts[,2]) - pad,
           max(pts[,1]) + pad, max(pts[,2]) + pad,
           border = border, col = fill_col, lwd = lwd)
    } # length 1 -> nothing
  }
}

# IMPORTANT: plot without rescaling so hulls align ---
xr <- range(lay[,1]); yr <- range(lay[,2])
plot(neti.3, layout = lay, rescale = FALSE, xlim = xr, ylim = yr,
     vertex.color = V(neti.3)$color,
     vertex.frame.color = "grey40",
     edge.arrow.size = 0.005,
     vertex.size = 30,
     vertex.label = NA,
     edge.color = "grey80")

# draw hulls on top (set fill_alpha = 0 for outline-only)
add_comm_hulls(lay, memb, border = "grey30", fill_alpha = 0.12, lwd = 2)
# Define descriptive labels for LPA1 categories
lpa_labels <- c(
  "1(Reference)",
  "10(Negative interaction)",
  "2(Social interaction)",
  "3(Academics)",
  "4(Below Moderate)",
  "5(Highest)",
  "6(Most stressed in Quad)",
  "7(Higher)",
  "8(High stressed for exams)",
  "9(low but only stressed for exams)"
  
)

# Use these labels in the legend
legend("topleft", title = "LPA3",
       legend = lpa_labels, pch = 16, pt.cex = 1.2,
       col = lpa_cols[lpa_lvls], bty = "n")



###############################################
# Count LPA3 categories within each community
#############################################
tab <- table(community = V(neti.3)$comm_id,
             LPA3      = V(neti.3)$LPA3,
             useNA = "ifany")


tab                          # counts per community × LPA3
prop_tab <- prop.table(tab, 1) * 100   # % within each community (rows sum to 100)
tabp <- round(prop_tab, 1)
class(tabp)
tabdf <- as.data.frame(tabp)
class(tabdf)
tabdf

# to wide format



df_wide3 <- tabdf %>%
  mutate(LPA3 = paste0("LPA3_", LPA3)) %>%   # nicer column names
  tidyr::pivot_wider(
    names_from  = LPA3,
    values_from = Freq,
    values_fill = 0                           # fill missing combos with 0
  ) %>%
  arrange(community)

df_wide3 <- as.data.frame(df_wide3)
df_wide3
head(df_wide3)

# How many LPA3 per community?
cols <- grep("^LPA3_", names(df_wide3))
df_wide3$N_LPA3_nonzero <- rowSums(df_wide3[, cols] != 0, na.rm = TRUE)
df_wide3$LPA3_prop <- round(df_wide3$N_LPA3_nonzero/10,2)
1/10 # min.0.17
df_wide3<- df_wide3 %>% arrange(N_LPA3_nonzero) # ordered according to the decreasing homophilly in the clusters

write.xlsx(df_wide3, "Prop_per_community_sy5.xlsx", rowNames = T)

N_comm.3
Mean3 <- round(mean(df_wide3$LPA3_prop), 2)





##########################################################################################
##################################################################################################

#For loneliness
#Distribution of participants in  loneliness LPA mod 1  
#1(often lonely)   2(Rarely lonely)   3(Academically lonely)
#184               53                  97 

 #For loneliness 
#soc_net <- readRDS("4000_Pos_nets.rds")

soc_net <- rio::import("4000_Pos_nets_time1_bounded.rds")

# clean the networks
# Find those starting with "9001"
vnames <- V(soc_net[[1]])$name
to_delete <- grepl("^9001", vnames)

# Delete them
g1 <- delete_vertices(soc_net[[1]], V(soc_net[[1]])[to_delete])
gorder(g1) # 186 #for new bounded data 168

vnames <- V(soc_net[[2]])$name
to_delete <- grepl("^9001", vnames)


# Delete them
g2 <- delete_vertices(soc_net[[2]], V(soc_net[[2]])[to_delete])

gorder(g2) # 72 #for new bounded data 62

vnames <- V(soc_net[[3]])$name
to_delete <- grepl("^9001", vnames)

# Delete them
g3 <- delete_vertices(soc_net[[3]], V(soc_net[[3]])[to_delete])
gorder(g3) # 162 #for new bounded data 99



# read in the dataframe with attribute of interest as factors

# 
# Fname <- "J:/SPHSU/Projects/projects/SOCITS S00606/Data/AnonymisedData/Surveys/school_3_time1/dataframes/2100_SOCITS_school_3_timepoint_1_num_bounded_imp_1.csv"
# 
# #Fname <- "2100_SOCITS_school_3_timepoint_1_num_bounded_imp_1.csv"
# 
# # lookup <- "file containing lookup between 4000 IDs and 2160ids
# 
# df <- read.csv(Fname)

df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_num_bounded_imp_",sel_imp,".csv"))
colnames(df)
nrow(df) # 194 #for new bounded data 334
length(unique(df$socits_ID)) # 193 #for new bounded data 334

# Missing values for LPA group? # 131 in whole dataset

table(df$loneliness_LPA_mod1, useNA = "ifany") #  1   2   3 
                                               #184  53  97 

df$loneliness_LPA_mod1 <- as.factor(df$loneliness_LPA_mod1)

# Gender too? # not for now -- skip it


df$gender_identity <- df$Identity
table(df$gender_identity, useNA = "ifany") # no NAs   #for new bounded data   Boy     Girl Trans/NB 
                                                                             #180      146        8 
# make it into two categories first!!
df$gender_identity <- ifelse(df$gender_identity == 3, 2, df$gender_identity)
df$gender_identity <-as.factor(df$gender_identity)
table(df$gender_identity, useNA = "ifany")



###############################################################
#    Networks for ERGMs  
###############################################################
# LPA membership variable - check - 
#str(#variable) # if not a factor set it to factor

#prop.table(table(#variable)) # look at the group membership 

# pick SY 1 network for start

# A1 <- soc_net[[1]]
# A2 <- soc_net[[2]]
# A3 <- soc_net[[3]]

A1 <- g1
A2 <- g2
A3 <- g3


Aadj1 <- as_adjacency_matrix(A1)
Aadj2 <- as_adjacency_matrix(A2)
Aadj3 <- as_adjacency_matrix(A3)

# create networks 


Net1 <- network(Aadj1, directed = TRUE)

Net2 <- network(Aadj2, directed = TRUE)

Net3 <- network(Aadj3, directed = TRUE)


node_names1 <- get.vertex.attribute(Net1, "vertex.names")
node_names2 <- get.vertex.attribute(Net2, "vertex.names")
node_names3 <- get.vertex.attribute(Net3, "vertex.names")

# match attributes (LPA, but also gender?)

str(df$socits_ID)
str(node_names1)
df <- df %>% dplyr::mutate(socits_ID = as.character(socits_ID))
str(df$socits_ID)
str(node_names1)

match1 <- df[match(node_names1, df$socits_ID), ]
match2 <- df[match(node_names2, df$socits_ID), ]
match3 <- df[match(node_names3, df$socits_ID), ]
LPA1 <- match1$loneliness_LPA_mod1
LPA2 <- match2$loneliness_LPA_mod1
LPA3 <- match3$loneliness_LPA_mod1
table(LPA1)
table(LPA2)
table(LPA3)
# replace NA with another category
LPA1 <- ifelse(is.na(LPA1), "unknown", LPA1)
table(LPA1)
LPA2 <- ifelse(is.na(LPA2), "unknown", LPA2)
table(LPA2)
LPA3 <- ifelse(is.na(LPA3), "unknown", LPA3)
table(LPA3)

# delete unknowns from networks and attributes

to_drop1 <- which(LPA1 == "unknown")
Net1 <- delete.vertices(Net1, to_drop1)
set.vertex.attribute(Net1, "LPA1", value = LPA1[-to_drop1])

to_drop2 <- which(LPA2 == "unknown")
Net2 <- delete.vertices(Net2, to_drop2)
set.vertex.attribute(Net2, "LPA2", value = LPA2[-to_drop2])

to_drop3 <- which(LPA3 == "unknown")
Net3 <- delete.vertices(Net3, to_drop3)
set.vertex.attribute(Net3, "LPA3", value = LPA3[-to_drop3])


# for gender - not necessary atm
# Gender1 <- match1$gender_identity 
# Gender2 <- match2$gender_identity
# Gender3 <- match3$gender_identity
# table(Gender1, useNA = "ifany")
# table(Gender2, useNA = "ifany")
# table(Gender3, useNA = "ifany")


# set the attribute
# network::set.vertex.attribute(Net1, "LPA1", LPA1)
# network::set.vertex.attribute(Net2, "LPA2", LPA2)
# network::set.vertex.attribute(Net3, "LPA3", LPA3)

#network::set.vertex.attribute(Net, "Gender", Gender)
# 
# table(get.vertex.attribute(Net1, "LPA1"),useNA = "ifany")
# table(get.vertex.attribute(Net1, "vertex.names"),useNA = "ifany")



#cbind(LPA, node_names)


x1 <- mixingmatrix(Net1, "LPA1")

x2 <- mixingmatrix(Net2, "LPA2")

x3 <- mixingmatrix(Net3, "LPA3")

x1
x2
x3

x1m <- as.matrix(x1)
class(x1m)


# Function

mixing_percentages <- function(mm, digits = 1) {
  tab <- as.matrix(mm)
  if ("Sum" %in% rownames(tab)) tab <- tab[rownames(tab) != "Sum", , drop = FALSE]
  if ("Sum" %in% colnames(tab)) tab <- tab[, colnames(tab) != "Sum", drop = FALSE]
  
  rp <- prop.table(tab, 1) * 100
  cp <- prop.table(tab, 2) * 100
  
  rp <- cbind(round(rp, digits), Sum = round(rowSums(rp), digits))
  cp <- rbind(round(cp, digits), Sum = round(colSums(cp), digits))
  
  list(row_percent = as.data.frame(rp), col_percent = as.data.frame(cp))
}
x1a <- x1
res1 <- mixing_percentages(x1, digits = 1)
x1b <- res1$row_percent
x1c <- res1$col_percent


x2a <- x2
res2 <- mixing_percentages(x2, digits = 1)
x2b <- res2$row_percent
x2c <- res2$col_percent

x3a <- x3
res3 <- mixing_percentages(x3, digits = 1)
x3b <- res3$row_percent
x3c <- res3$col_percent

# save the tables?

#        To
# From   

write.xlsx(x1b, "Mix_mat_Row_prct_sy1_lon.xlsx", rowNames = T)
write.xlsx(x1c, "Mix_mat_Col_prct_sy1_lon.xlsx", rowNames = T)

write.xlsx(x2b, "Mix_mat_Row_prct_sy3_lon.xlsx", rowNames = T)
write.xlsx(x2c, "Mix_mat_Col_prct_sy3_lon.xlsx", rowNames = T)

write.xlsx(x3b, "Mix_mat_Row_prct_sy5_lon.xlsx", rowNames = T)
write.xlsx(x3c, "Mix_mat_Col_prct_sy5_lon.xlsx", rowNames = T)

# seeting ERGMs

##########
# Net 1 # - sy1
#########

# null model

# to report: model1.01, model1.01a, model1.02, model1.02a &
# model1.03


#ergm::summary_formula.network(Net1 ~ edges) # has error 
Nm <- ergm(Net1~edges)
summary(Nm)
model1.01 <- ergm(Net1~edges + nodematch("LPA1"))
summary(model1.01)
model1.01a <- ergm(Net1~edges + nodematch("LPA1", diff = T))
summary(model1.01a)
model1.02 <- ergm(Net1~edges + mutual + nodematch("LPA1"))
summary(model1.02)
model1.02a <- ergm(Net1~edges + mutual + nodematch("LPA1", diff = T))
summary(model1.02a)
# Some diagnostics
mcmc.diagnostics(model1.02) # not okay
Gof.02 <- gof(model1.02)
plot(Gof.02) # not great
dev.off()

# adding additional terms
OneGroup1 <- ifelse(LPA1 == "1", 1, 0)
OneGroup1 <- as.character(OneGroup1)
network::set.vertex.attribute(Net1, "OneG1", OneGroup1)

# not including transitivity
model1.03 <- ergm(Net1~edges+mutual #+ gwesp(fixed = T, decay = 0.2)
                  + nodematch("LPA1", diff = T) +
                    nodeifactor("OneG1") + nodeofactor("OneG1") ,
                  # control = control.ergm(
                  #   parallel = 10,
                  #   parallel.type = "PSOCK",
                  #   MCMC.runtime.traceplot = TRUE)
                  # ) # Allows you to inspect chain mixing/degeneracy in real time
)

summary(model1.03)
mcmc.diagnostics(model1.03) # okay

##########
# Net 2 # - sy3
########


#summary(Net2 ~ edges)
Nm <- ergm(Net2~edges)
summary(Nm)
model2.01 <- ergm(Net2~edges + nodematch("LPA2"))
summary(model2.01)
model2.01a <- ergm(Net2~edges + nodematch("LPA2", diff = T))
summary(model2.01a)
model2.02 <- ergm(Net2~edges + mutual + nodematch("LPA2"))
summary(model2.02)
model2.02a <- ergm(Net2~edges + mutual + nodematch("LPA2", diff = T))
summary(model2.02a)
# Some diagnostics
mcmc.diagnostics(model2.02) # okay
Gof.02 <- gof(model2.02)
plot(Gof.02) # not great
dev.off()

# adding additional terms
OneGroup2 <- ifelse(LPA2 == "1", 1, 0)
OneGroup2 <- as.character(OneGroup2)
network::set.vertex.attribute(Net2, "OneG2", OneGroup2)

# not including transitivity
model2.03 <- ergm(Net2~edges+mutual #+ gwesp(fixed = T, decay = 0.2)
                  + nodematch("LPA2", diff = T) +
                    nodeifactor("OneG2") + nodeofactor("OneG2") ,
                  # control = control.ergm(
                  #   parallel = 10,
                  #   parallel.type = "PSOCK",
                  #   MCMC.runtime.traceplot = TRUE)
) # Allows you to inspect chain mixing/degeneracy in real time)

summary(model2.03)
mcmc.diagnostics(model2.03)# 

model2.03x <- ergm(Net2~edges+#mutual #+ gwesp(fixed = T, decay = 0.2)
                     + nodematch("LPA2") +
                     nodeifactor("OneG2") + nodeofactor("OneG2") ,
                   # control = control.ergm(
                   #   parallel = 10,
                   #   parallel.type = "PSOCK",
                   #   MCMC.runtime.traceplot = TRUE)
) # Allows you to inspect chain mixing/degeneracy in real time)

summary(model2.03x)
#mcmc.diagnostics(model2.03x)


##########
# Net 3 # - sy5
########

#summary(Net3 ~ edges)
Nm <- ergm(Net3~edges)
summary(Nm)
model3.01 <- ergm(Net3~edges + nodematch("LPA3"))
summary(model3.01)
model3.01a <- ergm(Net3~edges + nodematch("LPA3", diff = T))
summary(model3.01a)
model3.02 <- ergm(Net3~edges + mutual + nodematch("LPA3"))
summary(model3.02)
model3.02a <- ergm(Net3~edges + mutual + nodematch("LPA3", diff = T))
summary(model3.02a)
# Some diagnostics
dev.off()
mcmc.diagnostics(model3.02) 
Gof.02 <- gof(model3.02)
plot(Gof.02) # not great
dev.off()

# adding additional terms
OneGroup3 <- ifelse(LPA3 == "1", 1, 0)
OneGroup3 <- as.character(OneGroup3)
network::set.vertex.attribute(Net3, "OneG3", OneGroup3)

# not including transitivity
model3.03 <- ergm(Net3~edges+mutual #+ gwesp(fixed = T, decay = 0.2)
                  + nodematch("LPA3", diff = T) +
                    nodeifactor("OneG3") + nodeofactor("OneG3") ,
                  # control = control.ergm(
                  #   parallel = 10,
                  #   parallel.type = "PSOCK",
                  # MCMC.runtime.traceplot = TRUE)
) # Allows you to inspect chain mixing/degeneracy in real time)
summary(model3.03)

summary(model1.01)
summary(model1.01a)
summary(model1.02) 
summary(model1.02a) 
summary(model1.03)
models1 <- list(model1.01,
                model1.01a,
                model1.02,
                model1.02a, 
                model1.03)

export_ergm_models_to_xlsx(models1, path = "ERGMs_summaries_models_sy1.xlsx")

summary(model2.01)
summary(model2.01a)
summary(model2.02)
summary(model2.02a)
summary(model2.03)
summary(model2.03x) # model without diff and mutual bc they had infinite coefficient estimates
models2 <- list(model2.01,
                #model2.01a,
                model2.02,
                #model2.02a, 
                model2.03x)
export_ergm_models_to_xlsx(models2, path = "ERGMs_summaries_models_sy3.xlsx")
summary(model3.01)
summary(model3.01a) 
summary(model3.02)
summary(model3.02a) 
summary(model3.03)

models3 <- list(model3.01,
                model3.01a,
                model3.02,
                model3.02a, 
                model3.03)
export_ergm_models_to_xlsx(models3, path = "ERGMs_summaries_models_sy5.xlsx")


mcmc.diagnostics(model1.03)
mcmc.diagnostics(model2.03x)
mcmc.diagnostics(model3.03)

Gof.31 <- gof(model1.03)
Gof.32x <- gof(model2.03x)
Gof.33 <- gof(model3.03)

plot(Gof.31) 
plot(Gof.32x) # excluded some parameters
plot(Gof.33) 




# adding Gender nodematch?



# nodeifactor("OneG") + nodeofactor("OneG") 
# or interaction terms with indegree and outdegree as nodecov


# Visualize network communities and LPA groups

class(Net1)
Net1
#######################################################################
#        Vizualization of communities and related descriptives
#####################################################################

#################
# Net 1
################
neti.1 <- asIgraph(Net1)
neti.1
vertex_attr_names(neti.1)

wt <- cluster_walktrap(neti.1) 
V(neti.1)$comm_id <- membership(wt)     # community id per vertex
N_comm.1 <- length(unique(V(neti.1)$comm_id))
N_comm.1
comm_ids <- sort(unique(V(neti.1)$comm_id))
memb <- membership(wt)

# 2) Visual styling: LPA1 colours (colorblind-safe), community border ---
# Map LPA1 (6 categories) to colours
lpa_fac <- factor(V(neti.1)$LPA1)
lpa_lvls <- levels(lpa_fac)
pal3 <- c("#007","#D55E00","#009E73") 
lpa_cols <- setNames(rep_len(pal3, length(lpa_lvls)), lpa_lvls)
V(neti.1)$color <- lpa_cols[as.character(lpa_fac)]


# Layout 
set.seed(42)
lay <- layout_with_fr(neti.1, niter = 2000)



# Add convex hulls around communities ---
add_comm_hulls <- function(layout, memb,
                           border = "grey30",
                           fill_alpha = 0.12,
                           lwd = 2) {
  # uniform semi-transparent fill
  fill_col <- grDevices::adjustcolor("grey50", alpha.f = fill_alpha)
  for (cid in sort(unique(memb))) {
    vidx <- which(memb == cid)
    if (length(vidx) >= 3) {
      pts <- layout[vidx, , drop = FALSE]
      ch  <- grDevices::chull(pts)
      poly <- pts[c(ch, ch[1]), , drop = FALSE]  # close the polygon
      polygon(poly, border = border, col = fill_col, lwd = lwd)
    } else if (length(vidx) == 2) {
      # draw a small padded rectangle around the two points
      pts <- layout[vidx, , drop = FALSE]
      pad <- 0.015 * max(diff(range(layout[,1])), diff(range(layout[,2])))
      rect(min(pts[,1]) - pad, min(pts[,2]) - pad,
           max(pts[,1]) + pad, max(pts[,2]) + pad,
           border = border, col = fill_col, lwd = lwd)
    } # length 1 -> nothing
  }
}

# IMPORTANT: plot without rescaling so hulls align ---
xr <- range(lay[,1]); yr <- range(lay[,2])
plot(neti.1, layout = lay, rescale = FALSE, xlim = xr, ylim = yr,
     vertex.color = V(neti.1)$color,
     vertex.frame.color = "grey40",
     edge.arrow.size = 0.005,
     vertex.size = 30,
     vertex.label = NA,
     edge.color = "grey80")

# draw hulls on top (set fill_alpha = 0 for outline-only)
add_comm_hulls(lay, memb, border = "grey30", fill_alpha = 0.12, lwd = 2)

# legend for LPA1 only (no community colors)
legend("topleft", title = "LPA1",
       legend = lpa_lvls, pch = 16, pt.cex = 1.2,
       col = lpa_cols[lpa_lvls], bty = "n")



###############################################
# Count LPA1 categories within each community
#############################################
tab <- table(community = V(neti.1)$comm_id,
             LPA1      = V(neti.1)$LPA1,
             useNA = "ifany")


tab                          # counts per community × LPA1
prop_tab <- prop.table(tab, 1) * 100   # % within each community (rows sum to 100)
tabp <- round(prop_tab, 1)
class(tabp)
tabdf <- as.data.frame(tabp)
class(tabdf)
tabdf

# to wide format

library(dplyr)
library(tidyr)

df_wide <- tabdf %>%
  mutate(LPA1 = paste0("LPA1_", LPA1)) %>%   # nicer column names
  tidyr::pivot_wider(
    names_from  = LPA1,
    values_from = Freq,
    values_fill = 0                           # fill missing combos with 0
  ) %>%
  arrange(community)

df_wide <- as.data.frame(df_wide)

df_wide
head(df_wide)

# How many LPA1 per community?
cols <- grep("^LPA1_", names(df_wide))
df_wide$N_LPA1_nonzero <- rowSums(df_wide[, cols] != 0, na.rm = TRUE)
df_wide$LPA1_prop <- round(df_wide$N_LPA1_nonzero/3,2)
df_wide<- df_wide %>% arrange(N_LPA1_nonzero) # ordered according to the decreasing homophilly in the clusters
write.xlsx(df_wide, "Prop_per_community_sy1.xlsx", rowNames = T)

N_comm.1
Mean1 <- round(mean(df_wide$LPA1_prop), 2)




#################
# Net 2
################

### 5 highest, 7 : next higher stressed group, 1 : reference , 4 : below reference 
neti.2 <- asIgraph(Net2)
neti.2
vertex_attr_names(neti.2)

wt2 <- cluster_walktrap(neti.2) 
V(neti.2)$comm_id <- membership(wt2)     # community id per vertex
N_comm.2 <- length(unique(V(neti.2)$comm_id))
N_comm.2
comm_ids <- sort(unique(V(neti.2)$comm_id))
memb <- membership(wt2)

# 2) Visual styling: LPA3 colours (colorblind-safe), community border ---
# Map LPA3 (6 categories) to colours
lpa_fac <- factor(V(neti.2)$LPA2)
lpa_lvls <- levels(lpa_fac)
pal3 <- c("#007","#D55E00","#009E73") 
lpa_cols <- setNames(rep_len(pal3, length(lpa_lvls)), lpa_lvls)
V(neti.2)$color <- lpa_cols[as.character(lpa_fac)]


# Layout 
set.seed(42)
lay <- layout_with_fr(neti.2, niter = 2000)



# Add convex hulls around communities ---
add_comm_hulls <- function(layout, memb,
                           border = "grey30",
                           fill_alpha = 0.12,
                           lwd = 2) {
  # uniform semi-transparent fill
  fill_col <- grDevices::adjustcolor("grey50", alpha.f = fill_alpha)
  for (cid in sort(unique(memb))) {
    vidx <- which(memb == cid)
    if (length(vidx) >= 3) {
      pts <- layout[vidx, , drop = FALSE]
      ch  <- grDevices::chull(pts)
      poly <- pts[c(ch, ch[1]), , drop = FALSE]  # close the polygon
      polygon(poly, border = border, col = fill_col, lwd = lwd)
    } else if (length(vidx) == 2) {
      # draw a small padded rectangle around the two points
      pts <- layout[vidx, , drop = FALSE]
      pad <- 0.015 * max(diff(range(layout[,1])), diff(range(layout[,2])))
      rect(min(pts[,1]) - pad, min(pts[,2]) - pad,
           max(pts[,1]) + pad, max(pts[,2]) + pad,
           border = border, col = fill_col, lwd = lwd)
    } # length 1 -> nothing
  }
}

# IMPORTANT: plot without rescaling so hulls align ---
xr <- range(lay[,1]); yr <- range(lay[,2])
plot(neti.2, layout = lay, rescale = FALSE, xlim = xr, ylim = yr,
     vertex.color = V(neti.2)$color,
     vertex.frame.color = "grey40",
     edge.arrow.size = 0.005,
     vertex.size = 30,
     vertex.label = NA,
     edge.color = "grey80")

# draw hulls on top (set fill_alpha = 0 for outline-only)
add_comm_hulls(lay, memb, border = "grey30", fill_alpha = 0.12, lwd = 2)

# legend for LPA3 only (no community colors)
legend("topleft", title = "LPA2",
       legend = lpa_lvls, pch = 16, pt.cex = 1.2,
       col = lpa_cols[lpa_lvls], bty = "n")



###############################################
# Count LPA3 categories within each community
#############################################
tab <- table(community = V(neti.2)$comm_id,
             LPA2      = V(neti.2)$LPA2,
             useNA = "ifany")


tab                          # counts per community × LPA3
prop_tab <- prop.table(tab, 1) * 100   # % within each community (rows sum to 100)
tabp <- round(prop_tab, 1)
class(tabp)
tabdf <- as.data.frame(tabp)
class(tabdf)
tabdf

# to wide format

df_wide2 <- tabdf %>%
  mutate(LPA2 = paste0("LPA2_", LPA2)) %>%   # nicer column names
  tidyr::pivot_wider(
    names_from  = LPA2,
    values_from = Freq,
    values_fill = 0                           # fill missing combos with 0
  ) %>%
  arrange(community)

df_wide2 <- as.data.frame(df_wide2)
df_wide2
head(df_wide2)

# How many LPA3 per community?
cols <- grep("^LPA2_", names(df_wide2))
df_wide2$N_LPA2_nonzero <- rowSums(df_wide2[, cols] != 0, na.rm = TRUE)
df_wide2$LPA2_prop <- round(df_wide2$N_LPA2_nonzero/3,2)
1/3 # min.0.17
df_wide2<- df_wide2 %>% arrange(N_LPA2_nonzero) # ordered according to the decreasing homophilly in the clusters
write.xlsx(df_wide2, "Prop_per_community_sy3.xlsx", rowNames = T)

N_comm.2
Mean2 <- round(mean(df_wide2$LPA2_prop), 2)


#################
# Net 3
################
neti.3 <- asIgraph(Net3)
neti.3
vertex_attr_names(neti.3)

wt3 <- cluster_walktrap(neti.3) 
V(neti.3)$comm_id <- membership(wt3)     # community id per vertex
N_comm.3 <- length(unique(V(neti.3)$comm_id))
N_comm.3
comm_ids <- sort(unique(V(neti.3)$comm_id))
memb <- membership(wt3)

# 2) Visual styling: LPA3 colours (colorblind-safe), community border ---
# Map LPA3 (6 categories) to colours
lpa_fac <- factor(V(neti.3)$LPA3)
lpa_lvls <- levels(lpa_fac)
pal3 <- c("#007","#D55E00","#009E73") 
lpa_cols <- setNames(rep_len(pal3, length(lpa_lvls)), lpa_lvls)
V(neti.3)$color <- lpa_cols[as.character(lpa_fac)]


# Layout 
set.seed(42)
lay <- layout_with_fr(neti.3, niter = 2000)



# Add convex hulls around communities ---
add_comm_hulls <- function(layout, memb,
                           border = "grey30",
                           fill_alpha = 0.12,
                           lwd = 2) {
  # uniform semi-transparent fill
  fill_col <- grDevices::adjustcolor("grey50", alpha.f = fill_alpha)
  for (cid in sort(unique(memb))) {
    vidx <- which(memb == cid)
    if (length(vidx) >= 3) {
      pts <- layout[vidx, , drop = FALSE]
      ch  <- grDevices::chull(pts)
      poly <- pts[c(ch, ch[1]), , drop = FALSE]  # close the polygon
      polygon(poly, border = border, col = fill_col, lwd = lwd)
    } else if (length(vidx) == 2) {
      # draw a small padded rectangle around the two points
      pts <- layout[vidx, , drop = FALSE]
      pad <- 0.015 * max(diff(range(layout[,1])), diff(range(layout[,2])))
      rect(min(pts[,1]) - pad, min(pts[,2]) - pad,
           max(pts[,1]) + pad, max(pts[,2]) + pad,
           border = border, col = fill_col, lwd = lwd)
    } # length 1 -> nothing
  }
}

# IMPORTANT: plot without rescaling so hulls align ---
xr <- range(lay[,1]); yr <- range(lay[,2])
plot(neti.3, layout = lay, rescale = FALSE, xlim = xr, ylim = yr,
     vertex.color = V(neti.3)$color,
     vertex.frame.color = "grey40",
     edge.arrow.size = 0.005,
     vertex.size = 30,
     vertex.label = NA,
     edge.color = "grey80")

# draw hulls on top (set fill_alpha = 0 for outline-only)
add_comm_hulls(lay, memb, border = "grey30", fill_alpha = 0.12, lwd = 2)

# legend for LPA3 only (no community colors)
legend("topleft", title = "LPA3",
       legend = lpa_lvls, pch = 16, pt.cex = 1.2,
       col = lpa_cols[lpa_lvls], bty = "n")



###############################################
# Count LPA3 categories within each community
#############################################
tab <- table(community = V(neti.3)$comm_id,
             LPA3      = V(neti.3)$LPA3,
             useNA = "ifany")


tab                          # counts per community × LPA3
prop_tab <- prop.table(tab, 1) * 100   # % within each community (rows sum to 100)
tabp <- round(prop_tab, 1)
class(tabp)
tabdf <- as.data.frame(tabp)
class(tabdf)
tabdf

# to wide format



df_wide3 <- tabdf %>%
  mutate(LPA3 = paste0("LPA3_", LPA3)) %>%   # nicer column names
  tidyr::pivot_wider(
    names_from  = LPA3,
    values_from = Freq,
    values_fill = 0                           # fill missing combos with 0
  ) %>%
  arrange(community)

df_wide3 <- as.data.frame(df_wide3)
df_wide3
head(df_wide3)

# How many LPA3 per community?
cols <- grep("^LPA3_", names(df_wide3))
df_wide3$N_LPA3_nonzero <- rowSums(df_wide3[, cols] != 0, na.rm = TRUE)
df_wide3$LPA3_prop <- round(df_wide3$N_LPA3_nonzero/3,2)
1/3 # min.0.17
df_wide3<- df_wide3 %>% arrange(N_LPA3_nonzero) # ordered according to the decreasing homophilly in the clusters

write.xlsx(df_wide3, "Prop_per_community_sy5.xlsx", rowNames = T)

N_comm.3
Mean3 <- round(mean(df_wide3$LPA3_prop), 2)

