#########################

##PURPOSE

##Take the large dataframe of responses and generate the situated networks

##INPUT

##The large data frame of responses

##OUTPUT

##Situated network objects

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))
source("0000_code_header.R")

############################

#Load in the data



##################


# read in the recent dataset - corrected


df <- read.csv("<INSERT YOUR LOCAL DIRECTORY HERE>/1460_SOCITS_school_3_baseline_and_repeat_imp_1.csv")

soc_net_baseline <- readRDS("soc_net_baseline.rds")
socn_net_baseline <- readRDS("socn_net_baseline.rds")
############################
# SITUATED NETWORKS
##########################

# Canteen
scsy <- c(1,3,5)

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}

df$Who_Canteen_3
df$socits_ID
df$school_year2

colnames(df)

VARs <- c("school_year2", 
          "socits_ID",
          "Who_Canteen_1_baseline",
          "Who_Canteen_2_baseline",
          "Who_Canteen_3_baseline",
          "Who_Canteen_4_baseline",
          "Who_Canteen_5_baseline",
          "Who_Canteen_6_baseline",
          "Who_Canteen_7_baseline",
          "Who_Canteen_8_baseline",
          "Who_Canteen_9_baseline",
          "Who_Canteen_10_baseline",
          "Who_Canteen_11_baseline",
          "Who_Canteen_12_baseline",
          "Who_Canteen_13_baseline",
          "Who_Canteen_14_baseline", 
          "Who_Canteen_15_baseline",
          "Whoelse_Canteen_1_baseline",
          "Whoelse_Canteen_2_baseline",
          "Whoelse_Canteen_3_baseline",
          "Whoelse_Canteen_4_baseline",
          "Whoelse_Canteen_5_baseline"
)

for(i in 1:length(VARs)){
  print(i)
  print(VARs[i] %in% colnames(df))
}

candf<- df[, c("school_year2", 
               "socits_ID",
               "Who_Canteen_1_baseline",
               "Who_Canteen_2_baseline",
               #"Who_Canteen_3_baseline", not in the data
               "Who_Canteen_4_baseline",
               "Who_Canteen_5_baseline",
               "Who_Canteen_6_baseline",
               "Who_Canteen_7_baseline",
               "Who_Canteen_8_baseline",
               "Who_Canteen_9_baseline",
               "Who_Canteen_10_baseline",
               "Who_Canteen_11_baseline",
               "Who_Canteen_12_baseline",
               "Who_Canteen_13_baseline",
               "Who_Canteen_14_baseline", 
               "Who_Canteen_15_baseline",
               "Whoelse_Canteen_1_baseline",
               "Whoelse_Canteen_2_baseline",
               "Whoelse_Canteen_3_baseline",
               "Whoelse_Canteen_4_baseline",
               "Whoelse_Canteen_5_baseline"
)]



can_nets_baseline = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- candf[candf$school_year2 == scsy[i], ]
  
  sx1 <- subset(school, select = -c(school_year2))
  edge1 <- sx1
  #  edge1 <- na_if(sx1, NA)
  #  edge1 <- na_if(sx1, 0)
  #  edge1 <- na_if(sx1, 999999)
  edge1 <- as.data.frame(apply(edge1, 2, function(x) as.numeric(x)))
  edgeY <- data.frame()
  temp <- data.frame()
  for (k in 2:ncol(edge1)) {
    temp <- cbind(edge1[, 1], edge1[, k])
    edgeY <- rbind(edgeY, temp)
  }
  
  colnames(edgeY) <- c("respondent_id", "alter")
  edgecleanY <- edgeY[which(!is.na(edgeY$alter)),] 
  # remove duplicate rows - multiple edges
  edgecleanY <- edgecleanY[!duplicated(edgecleanY), ]
  # remove rows with equal value in the columns - self-loops
  edgecleanY <- edgecleanY[(!(edgecleanY$respondent_id == edgecleanY$alter)),]
  
  prenet<-graph_from_data_frame(edgecleanY, directed = TRUE, vertices = NULL)
  # add participants who were isolates (did not nominate and were not nominated)
  
  vec1 <- sx1$id
  vec2 <- unique(edgecleanY$respondent_id)
  vec3 <- unique(edgecleanY$alter)
  vec4 <- unique(c(vec2, vec3))
  diff <- setdiff(vec1,vec4)
  
  NV <- length(diff)
  prenet1 <- prenet + vertices(diff[1:NV] )
  # # ADDED TO EXCLUDE THE ONES THAT ARE NOT FROM THE SCHOOL YEAR
  # # nodes <- V(prenet1)$name
  # # 
  # # truenodes <- idfs[[i]]
  # # 
  # # outnodes <- setdiff(nodes, truenodes)
  # # 
  # # prenet2<- delete_vertices(prenet1, outnodes)
  # 
  
  can_nets_baseline[[i]] <- simplify(prenet1)
}

gorder(can_nets_baseline[[1]])
gsize(can_nets_baseline[[1]])

# Non Canteen
scsy <- c(1,3,5)

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}

VARs <-c("school_year2", # was participated1 before
         "socits_ID",
         "Who_NotCanteen_1_baseline",
         "Who_NotCanteen_2_baseline",
         "Who_NotCanteen_3_baseline",
         "Who_NotCanteen_4_baseline",
         "Who_NotCanteen_5_baseline",
         "Who_NotCanteen_6_baseline",
         "Who_NotCanteen_7_baseline",
         "Who_NotCanteen_8_baseline",
         "Who_NotCanteen_9_baseline",
         "Who_NotCanteen_10_baseline",
         "Who_NotCanteen_11_baseline",
         "Who_NotCanteen_12_baseline",
         "Who_NotCanteen_13_baseline",
         "Who_NotCanteen_14_baseline",
         "Who_NotCanteen_15_baseline",
         "Who_NotCanteen_16_baseline",
         "Who_NotCanteen_17_baseline",
         "Who_NotCanteen_18_baseline",
         "Who_NotCanteen_19_baseline",
         "Whoelse_NotCanteen_1_baseline",
         "Whoelse_NotCanteen_2_baseline",
         "Whoelse_NotCanteen_3_baseline",
         "Whoelse_NotCanteen_4_baseline",
         "Whoelse_NotCanteen_5_baseline"
         
)

for(i in 1:length(VARs)){
  print(i)
  print(VARs[i] %in% colnames(df))
}

ncandf_baseline<- df[,c("school_year2", # was participated1 before
               "socits_ID",
               "Who_NotCanteen_1_baseline",
               "Who_NotCanteen_2_baseline",
               #"Who_NotCanteen_3_baseline", again missing
               "Who_NotCanteen_4_baseline",
               "Who_NotCanteen_5_baseline",
               "Who_NotCanteen_6_baseline",
               "Who_NotCanteen_7_baseline",
               "Who_NotCanteen_8_baseline",
               "Who_NotCanteen_9_baseline",
               "Who_NotCanteen_10_baseline",
               "Who_NotCanteen_11_baseline",
               "Who_NotCanteen_12_baseline",
               "Who_NotCanteen_13_baseline",
               "Who_NotCanteen_14_baseline",
               "Who_NotCanteen_15_baseline",
               "Who_NotCanteen_16_baseline",
               "Who_NotCanteen_17_baseline",
               "Who_NotCanteen_18_baseline",
               "Who_NotCanteen_19_baseline",
               "Whoelse_NotCanteen_1_baseline",
               "Whoelse_NotCanteen_2_baseline",
               "Whoelse_NotCanteen_3_baseline",
               "Whoelse_NotCanteen_4_baseline",
               "Whoelse_NotCanteen_5_baseline"
               
)]



ncan_nets_baseline = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- ncandf_baseline[ncandf_baseline$school_year2 == scsy[i], ]
  
  sx1 <- subset(school, select = -c(school_year2))
  edge1 <- sx1
  #  edge1 <- na_if(sx1, NA)
  #  edge1 <- na_if(sx1, 0)
  #  edge1 <- na_if(sx1, 999999)
  edge1 <- as.data.frame(apply(edge1, 2, function(x) as.numeric(x)))
  edgeY <- data.frame()
  temp <- data.frame()
  for (k in 2:ncol(edge1)) {
    temp <- cbind(edge1[, 1], edge1[, k])
    edgeY <- rbind(edgeY, temp)
  }
  
  colnames(edgeY) <- c("respondent_id", "alter")
  edgecleanY <- edgeY[which(!is.na(edgeY$alter)),] 
  # remove duplicate rows - multiple edges
  edgecleanY <- edgecleanY[!duplicated(edgecleanY), ]
  # remove rows with equal value in the columns - self-loops
  edgecleanY <- edgecleanY[(!(edgecleanY$respondent_id == edgecleanY$alter)),]
  
  prenet<-graph_from_data_frame(edgecleanY, directed = TRUE, vertices = NULL)
  # add participants who were isolates (did not nominate and were not nominated)
  
  vec1 <- sx1$id
  vec2 <- unique(edgecleanY$respondent_id)
  vec3 <- unique(edgecleanY$alter)
  vec4 <- unique(c(vec2, vec3))
  diff <- setdiff(vec1,vec4)
  
  NV <- length(diff)
  prenet1 <- prenet + vertices(diff[1:NV] )
  # # ADDED TO EXCLUDE THE ONES THAT ARE NOT FROM THE SCHOOL YEAR
  # # nodes <- V(prenet1)$name
  # # 
  # # truenodes <- idfs[[i]]
  # # 
  # # outnodes <- setdiff(nodes, truenodes)
  # # 
  # # prenet2<- delete_vertices(prenet1, outnodes)
  # 
  
  ncan_nets_baseline[[i]] <- simplify(prenet1)
}


# Library
scsy <- c(1,3,5)

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}

df$Who_Library_3_baseline # also not existing



libdf_baseline<- df[,c("school_year2", # was participated1 before
              "socits_ID",
              "Who_Library_1_baseline",
              "Who_Library_2_baseline",
              #"Who_Library_3_baseline",
              "Who_Library_4_baseline",
              "Who_Library_5_baseline",
              "Who_Library_6_baseline",
              "Who_Library_7_baseline",
              "Who_Library_8_baseline",
              "Who_Library_9_baseline",
              "Who_Library_10_baseline",
              "Who_Library_11_baseline",
              "Who_Library_12_baseline",
              "Who_Library_13_baseline",
              "Who_Library_14_baseline",
              "Who_Library_15_baseline",
              "Who_Library_16_baseline",
              "Who_Library_17_baseline",
              "Who_Library_18_baseline",
              "Who_Library_19_baseline",
              "Who_Library_20_baseline",
              "Who_Library_21_baseline",
              "Who_Library_22_baseline",
              "Who_Library_23_baseline",
              "Who_Library_24_baseline",
              "Who_Library_25_baseline",
              "Whoelse_library_1_baseline",
              "Whoelse_library_2_baseline",
              "Whoelse_library_3_baseline",
              "Whoelse_library_4_baseline",
              "Whoelse_library_5_baseline"
)]



lib_nets_baseline = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- libdf_baseline[libdf_baseline$school_year2 == scsy[i], ]
  
  sx1 <- subset(school, select = -c(school_year2))
  edge1 <- sx1
  #  edge1 <- na_if(sx1, NA)
  #  edge1 <- na_if(sx1, 0)
  #  edge1 <- na_if(sx1, 999999)
  edge1 <- as.data.frame(apply(edge1, 2, function(x) as.numeric(x)))
  edgeY <- data.frame()
  temp <- data.frame()
  for (k in 2:ncol(edge1)) {
    temp <- cbind(edge1[, 1], edge1[, k])
    edgeY <- rbind(edgeY, temp)
  }
  
  colnames(edgeY) <- c("respondent_id", "alter")
  edgecleanY <- edgeY[which(!is.na(edgeY$alter)),] 
  # remove duplicate rows - multiple edges
  edgecleanY <- edgecleanY[!duplicated(edgecleanY), ]
  # remove rows with equal value in the columns - self-loops
  edgecleanY <- edgecleanY[(!(edgecleanY$respondent_id == edgecleanY$alter)),]
  
  prenet<-graph_from_data_frame(edgecleanY, directed = TRUE, vertices = NULL)
  # add participants who were isolates (did not nominate and were not nominated)
  
  vec1 <- sx1$id
  vec2 <- unique(edgecleanY$respondent_id)
  vec3 <- unique(edgecleanY$alter)
  vec4 <- unique(c(vec2, vec3))
  diff <- setdiff(vec1,vec4)
  
  NV <- length(diff)
  prenet1 <- prenet + vertices(diff[1:NV] )
  # # ADDED TO EXCLUDE THE ONES THAT ARE NOT FROM THE SCHOOL YEAR
  # # nodes <- V(prenet1)$name
  # # 
  # # truenodes <- idfs[[i]]
  # # 
  # # outnodes <- setdiff(nodes, truenodes)
  # # 
  # # prenet2<- delete_vertices(prenet1, outnodes)
  # 
  
  lib_nets_baseline[[i]] <- simplify(prenet1)
}

# Outside
scsy <- c(1,3,5)

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}

df$Who_Outside_1_baseline

outsdf_baseline<- df[,c("school_year2", # was participated1 before
               "socits_ID",
               "Who_Outside_1_baseline",
               "Who_Outside_2_baseline",
               #"Who_Outside_3_baseline",
               "Who_Outside_4_baseline",
               "Who_Outside_5_baseline",
               "Who_Outside_6_baseline",
               "Who_Outside_7_baseline",
               "Who_Outside_8_baseline",
               "Who_Outside_9_baseline",
               "Who_Outside_10_baseline",
               "Who_Outside_11_baseline",
               "Who_Outside_12_baseline",
               "Who_Outside_13_baseline",
               "Who_Outside_14_baseline",
               "Who_Outside_15_baseline",
               "Who_Outside_16_baseline",
               "Who_Outside_17_baseline",
               "Who_Outside_18_baseline",
               "Who_Outside_19_baseline",
               "Who_Outside_20_baseline",
               "Who_Outside_21_baseline",
               "Who_Outside_22_baseline",
               "Who_Outside_23_baseline",
               "Who_Outside_24_baseline",
               "Who_Outside_25_baseline",
               "Who_Outside_26_baseline",
               "Who_Outside_27_baseline",
               "Who_Outside_28_baseline",
               "Who_Outside_29_baseline",
               "Who_Outside_30_baseline",
               
               "Whoelse_Outside_1_baseline",
               "Whoelse_Outside_2_baseline",
               "Whoelse_Outside_3_baseline",
               "Whoelse_Outside_4_baseline",
               "Whoelse_Outside_5_baseline"
)]



out_nets_baseline = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- outsdf_baseline[outsdf_baseline$school_year2 == scsy[i], ]
  
  sx1 <- subset(school, select = -c(school_year2))
  edge1 <- sx1
  #  edge1 <- na_if(sx1, NA)
  #  edge1 <- na_if(sx1, 0)
  #  edge1 <- na_if(sx1, 999999)
  edge1 <- as.data.frame(apply(edge1, 2, function(x) as.numeric(x)))
  edgeY <- data.frame()
  temp <- data.frame()
  for (k in 2:ncol(edge1)) {
    temp <- cbind(edge1[, 1], edge1[, k])
    edgeY <- rbind(edgeY, temp)
  }
  
  colnames(edgeY) <- c("respondent_id", "alter")
  edgecleanY <- edgeY[which(!is.na(edgeY$alter)),] 
  # remove duplicate rows - multiple edges
  edgecleanY <- edgecleanY[!duplicated(edgecleanY), ]
  # remove rows with equal value in the columns - self-loops
  edgecleanY <- edgecleanY[(!(edgecleanY$respondent_id == edgecleanY$alter)),]
  
  prenet<-graph_from_data_frame(edgecleanY, directed = TRUE, vertices = NULL)
  # add participants who were isolates (did not nominate and were not nominated)
  
  vec1 <- sx1$id
  vec2 <- unique(edgecleanY$respondent_id)
  vec3 <- unique(edgecleanY$alter)
  vec4 <- unique(c(vec2, vec3))
  diff <- setdiff(vec1,vec4)
  
  NV <- length(diff)
  prenet1 <- prenet + vertices(diff[1:NV] )
  # # ADDED TO EXCLUDE THE ONES THAT ARE NOT FROM THE SCHOOL YEAR
  # # nodes <- V(prenet1)$name
  # # 
  # # truenodes <- idfs[[i]]
  # # 
  # # outnodes <- setdiff(nodes, truenodes)
  # # 
  # # prenet2<- delete_vertices(prenet1, outnodes)
  # 
  
  out_nets_baseline[[i]] <- simplify(prenet1)
}


# save situated networks

saveRDS(can_nets_baseline, file = paste(dataframe_loc, "/can_nets_baseline.rds", sep=""))
saveRDS(ncan_nets_baseline, file = paste(dataframe_loc, "/ncan_nets_baseline.rds", sep=""))
saveRDS(lib_nets_baseline, file = paste(dataframe_loc, "/lib_nets_baseline.rds", sep=""))
saveRDS(out_nets_baseline, file = paste(dataframe_loc, "/out_nets_baseline.rds", sep=""))


# save situated networks
path <- getwd()  # Reset 'path' to the correct string
saveRDS(can_nets_baseline, file = paste(path, "/can_nets_baseline.rds", sep=""))
saveRDS(ncan_nets_baseline, file = paste(path, "/ncan_nets_baseline.rds", sep=""))
saveRDS(lib_nets_baseline, file = paste(path, "/lib_nets_baseline.rds", sep=""))
saveRDS(out_nets_baseline, file = paste(path, "/out_nets_baseline.rds", sep=""))

# additional

############################################################################
#     Adding info about the ties
############################################################################



# FUNCTION for adding info about ties
add_edge_at <- function(Yg, Ag, Bg){
  # Yg <- can_net[[3]]
  # Ag <- soc_net[[3]]
  # Bg <- socn_net[[3]]
  
  E(Yg)$Type <- sapply(E(Yg), function(edge) {
    from <- ends(Yg, edge)[1]
    to <- ends(Yg, edge)[2]
    
    # Check edge existence in Ag and Bg
    in_Ag <- if (from %in% V(Ag)$name && to %in% V(Ag)$name) {
      are_adjacent(Ag, from, to)
    } else FALSE
    in_Bg <- if (from %in% V(Bg)$name && to %in% V(Bg)$name) {
      are_adjacent(Bg, from, to)
    } else FALSE
    
    # Assign Type based on edge existence
    if (in_Ag && in_Bg) {
      "amb"
    } else if (in_Ag) {
      "pos"
    } else if (in_Bg) {
      "neg"
    } else {
      "none"
    }
  })
  
  return(Yg)
  
}

# now add to each situated network
can_nets_baseline <- list()
Ncan_nets_baseline <- list()
lib_nets_baseline <- list()
out_nets_baseline<- list()
#Jay : need to verify but changes made to Can_net -> can_nets_baseline
for(i in 1:length(can_nets_baseline)){
  can_nets_baseline[[i]] <- add_edge_at(can_nets_baseline[[i]],
                               soc_net[[i]],
                               socn_net[[i]])
  Ncan_nets_baseline[[i]] <- add_edge_at(ncan_nets_baseline[[i]],
                                soc_net[[i]],
                                socn_net[[i]])
  lib_nets_baseline[[i]] <- add_edge_at(lib_nets_baseline[[i]],
                               soc_net[[i]],
                               socn_net[[i]])
  out_nets_baseline[[i]] <- add_edge_at(out_nets_baseline[[i]],
                               soc_net[[i]],
                               socn_net[[i]])
}

table(E(can_nets_baseline[[1]])$Type)



#NET <- out_nets_baseline[[2]]
NET <- can_nets_baseline[[3]]
set.seed(1457777)

lay <- layout_nicely(NET)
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
     vertex.color = "darkblue",
     #main = "Frendiships networks"
     layout = lay) 


# Do we want to save the networks with tie type info?

