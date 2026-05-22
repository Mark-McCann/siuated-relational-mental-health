#########################

##PURPOSE

##Take the network object, calculate the communities, and plot them 

##INPUT

##The network object

##OUTPUT

##A plot where the members of different communities are placed near one another

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

##load in the network object...


soc_net <- readRDS("4000_Pos_nets.rds")
##################


set.seed(12222)
wc <- cluster_walktrap(soc_net[[1]])

# Plot
#par(mfrow=c(1,2), mar=rep(1,4))
layout <-layout_nicely(soc_net[[1]])

set.seed(122222)
plot(soc_net[[1]], vertex.size = 5, vertex.label = "",
     #vertex.frame.color = "white",
     edge.arrow.size = 0.001,
     arrow.mode = "-",
     edge.color = "darkgray",
     #     vertex.color = V(soc_net[[1]])$LPA1,
     edge.width = 0.01,
     mark.groups = communities(wc),
     mark.border = "black")




### the rest is old code that will be useful

############################################################################
#    For later when adding LPA

# Add a legend
legend_labels <- unique(V(soc_net[[1]])$LPA1)
legend_colors <- legend_labels  # Assuming LPA1 directly gives colors

legend("topright", legend = legend_labels,
       col = legend_colors, pch = 19, 
       title = "LPA1 Groups")

# 
# make colors before for all nets and make it a one plot

set.seed(12222)
wc <- walktrap.community(soc_net[[2]])

# Plot
#par(mfrow=c(1,2), mar=rep(1,4))
layout <-layout_nicely(soc_net[[2]])
set.seed(122222)
plot(soc_net[[2]], vertex.size = 5, vertex.label = "",
     #vertex.frame.color = "white",
     edge.arrow.size = 0.001,
     arrow.mode = "-",
     edge.color = "darkgray",
     vertex.color = V(soc_net[[2]])$LPA1,
     edge.width = 0.01,
     mark.groups = communities(wc),
     mark.border = "black")

set.seed(12222)
wc <- walktrap.community(soc_net[[3]])

# Plot
#par(mfrow=c(1,2), mar=rep(1,4))
layout <-layout_nicely(soc_net[[3]])
set.seed(122222)
plot(soc_net[[3]], vertex.size = 5, vertex.label = "",
     #vertex.frame.color = "white",
     edge.arrow.size = 0.001,
     arrow.mode = "-",
     edge.color = "darkgray",
     vertex.color = V(soc_net[[3]])$LPA1,
     edge.width = 0.01,
     mark.groups = communities(wc),
     mark.border = "black")


# ONE PLOT
# 
# Generate the layouts for each graph to ensure consistent positioning
set.seed(1477900)
layout1 <- layout_nicely(soc_net[[1]])
layout2 <- layout_nicely(soc_net[[2]])
layout3 <- layout_nicely(soc_net[[3]])



# Set up the plotting area for 3 plots in a single row
par(mfrow = c(1, 3), mar = c(2, 2, 2, 6))  # Increase right margin for legend
# Adjust margins as needed

# Plot the first graph
plot(soc_net[[1]], layout = layout1, vertex.size = 5, vertex.label = "",
     edge.arrow.size = 0.001, arrow.mode = "-", edge.color = "darkgray",
     #     vertex.color = V(soc_net[[1]])$lpa_colour,
     edge.width = 0.1,
     #     mark.groups = communities(walktrap.community(soc_net[[1]])),
     mark.border = "black")

# Plot the second graph
plot(soc_net[[2]], layout = layout2, vertex.size = 5, vertex.label = "",
     edge.arrow.size = 0.001, arrow.mode = "-", edge.color = "darkgray",
     #vertex.color = V(soc_net[[2]])$lpa_colour, 
     edge.width = 0.5,
     #     mark.groups = communities(walktrap.community(soc_net[[2]])),
     mark.border = "black")

# Plot the third graph
plot(soc_net[[3]], layout = layout3, vertex.size = 5, vertex.label = "",
     edge.arrow.size = 0.001, arrow.mode = "-", edge.color = "darkgray",
     # vertex.color = V(soc_net[[3]])$lpa_colour, 
     edge.width = 0.01,
     #     mark.groups = communities(walktrap.community(soc_net[[3]])),
     mark.border = "black")

# Allow drawing outside of the plotting region


ordered_labels <- c(
  "High stress",
  "Large group",
  "Mod low quad library",
  "No stress",
  "Mod high quad library",
  "Max quad",
  "Exam subjects",
  "Only exam",
  "Exam, staff, parent"
)





lpa_colors <- c(
  "#fb9a99",
  "#e31a1c",
  "#fdbf6f",
  "#ff7f00",
  "#b2df8a",
  "#6a3d9a",
  "#33a02c",  
  "#cab2d6",
  "#1f78b4",
  "gray"
)

# Add a shared legend in a new plot area
# Adjust `x` and `y` to position the legend appropriately
legend("topright", inset = c(-0.2, 0), legend = c(ordered_labels,"Missing"), col = lpa_colors, pch = 19, 
       title = "LPA1 Groups", xpd = TRUE, cex = 1.2)

# Reset par to avoid affecting subsequent plots
dev.off()




















