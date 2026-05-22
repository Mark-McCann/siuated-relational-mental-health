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

current_path <- rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))
source("0000_code_header.R")

############################

#Load in the data

##################

# read in the recent dataset - corrected


#df <- openxlsx::read.xlsx(paste0(dataframe_loc,"/2100_SOCITS_school_3_timepoint_1_raw_c.xlsx"))

library(openxlsx)

# path <- "<INSERT YOUR LOCAL DIRECTORY HERE>"
# file <- paste0(path, "/2100_SOCITS_school_3_time_1_raw_cbounded_t1_2.xlsx")
# df <- read.xlsx(file)
# soc_net <- readRDS("4000_Pos_nets_time1.rds")
# socn_net <- readRDS("4000_Neg_nets_time1.rds")

#To work with the bounded files for the network analysis 
path <- "<INSERT YOUR LOCAL DIRECTORY HERE>"
file <- paste0(path, "/2100_SOCITS_school_3_time_2_raw_cbounded_t2_1.xlsx")
df <- read.xlsx(file)

path <- getwd()
soc_net <- readRDS("soc_net_time_2.rds")
socn_net <- readRDS("socn_net_time_2.rds")

############################
# SITUATED NETWORKS
##########################

# Canteen
scsy <- c(1,5)

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}
df$Who_Canteen_hidden_ID
df$Who_Canteen_hidden_ID<-NULL
df$Who_Canteen_4
df$socits_ID
df$school_year2

colnames(df)

VARs <- c("school_year2", 
          "socits_ID",
          "Who_Canteen_1_hidden_ID",
          "Who_Canteen_2_hidden_ID",
          "Who_Canteen_3_hidden_ID",
          "Who_Canteen_4_hidden_ID",
          "Who_Canteen_5_hidden_ID",
          "Who_Canteen_6_hidden_ID",
          "Who_Canteen_7_hidden_ID",
          "Who_Canteen_8_hidden_ID",
          "Who_Canteen_9_hidden_ID",
          "Who_Canteen_10_hidden_ID",
          "Who_Canteen_11_hidden_ID",
          "Who_Canteen_12_hidden_ID",
          "Who_Canteen_13_hidden_ID",
          "Who_Canteen_14_hidden_ID", 
          "Who_Canteen_15_hidden_ID",
          "Whoelse_Canteen_1_hidden_ID",
          "Whoelse_Canteen_2_hidden_ID",
          "Whoelse_Canteen_3_hidden_ID",
          "Whoelse_Canteen_4_hidden_ID",
          "Whoelse_Canteen_5_hidden_ID"
)

for(i in 1:length(VARs)){
  print(i)
  print(VARs[i] %in% colnames(df))
}
missing_vars <- VARs[!VARs %in% colnames(df)]
print(missing_vars)

candf<- df[, c("school_year2", 
                    "socits_ID",
                    "Who_Canteen_1_hidden_ID",
                    "Who_Canteen_2_hidden_ID",
                    "Who_Canteen_3_hidden_ID",
                    "Who_Canteen_4_hidden_ID",
                    "Who_Canteen_5_hidden_ID",
                    "Who_Canteen_6_hidden_ID",
                    "Who_Canteen_7_hidden_ID",
                    "Who_Canteen_8_hidden_ID",
                    "Who_Canteen_9_hidden_ID",
                    "Who_Canteen_10_hidden_ID",
                    "Who_Canteen_11_hidden_ID",
                    "Who_Canteen_12_hidden_ID",
                    "Who_Canteen_13_hidden_ID",
                    #"Who_Canteen_14_hidden_ID", not present in time2 
                    #"Who_Canteen_15_hidden_ID",
                    "Whoelse_Canteen_1_hidden_ID",
                    "Whoelse_Canteen_2_hidden_ID",
                    "Whoelse_Canteen_3_hidden_ID"
)]

can_nets = list() 

for (i in 1:length(scsy)){
  school <- candf[candf$school_year2 == scsy[i], ]
  
  sx1 <- subset(school, select = -c(school_year2))
  edge1 <- sx1
  edge1 <- as.data.frame(apply(edge1, 2, function(x) as.numeric(x)))
  edgeY <- data.frame()
  temp <- data.frame()
  for (k in 2:ncol(edge1)) {
    temp <- cbind(edge1[, 1], edge1[, k])
    edgeY <- rbind(edgeY, temp)
  }
  
  colnames(edgeY) <- c("respondent_id", "alter")
  edgecleanY <- edgeY[which(!is.na(edgeY$alter)),] 
  edgecleanY <- edgecleanY[!duplicated(edgecleanY), ]
  edgecleanY <- edgecleanY[(!(edgecleanY$respondent_id == edgecleanY$alter)),]
  
  prenet<-graph_from_data_frame(edgecleanY, directed = TRUE, vertices = NULL)
  
  vec1 <- sx1$socits_ID
  vec2 <- unique(edgecleanY$respondent_id)
  vec3 <- unique(edgecleanY$alter)
  vec4 <- unique(c(vec2, vec3))
  diff <- setdiff(vec1,vec4)
  
  NV <- length(diff)
  prenet1 <- prenet + vertices(diff[1:NV] )
  
  can_nets[[i]] <- simplify(prenet1)
}

gorder(can_nets[[1]])
gsize(can_nets[[1]])

# Non Canteen
scsy <- c(1,5)

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}

VARs <-c("school_year2",
         "socits_ID",
         "Who_NotCanteen_1_hidden_ID",
         "Who_NotCanteen_2_hidden_ID",
         "Who_NotCanteen_3_hidden_ID",
         "Who_NotCanteen_4_hidden_ID",
         "Who_NotCanteen_5_hidden_ID",
         "Who_NotCanteen_6_hidden_ID",
         "Who_NotCanteen_7_hidden_ID",
         "Who_NotCanteen_8_hidden_ID",
         "Who_NotCanteen_9_hidden_ID",
         "Who_NotCanteen_10_hidden_ID",
         "Who_NotCanteen_11_hidden_ID",
         "Who_NotCanteen_12_hidden_ID",
         "Who_NotCanteen_13_hidden_ID",
         "Who_NotCanteen_14_hidden_ID",
         "Who_NotCanteen_15_hidden_ID",
         "Who_NotCanteen_16_hidden_ID",
         "Who_NotCanteen_17_hidden_ID",
         "Who_NotCanteen_18_hidden_ID",
         "Who_NotCanteen_19_hidden_ID",
         "Whoelse_NotCanteen_1_hidden_ID",
         "Whoelse_NotCanteen_2_hidden_ID",
         "Whoelse_NotCanteen_3_hidden_ID",
         "Whoelse_NotCanteen_4_hidden_ID",
         "Whoelse_NotCanteen_5_hidden_ID"
)

for(i in 1:length(VARs)){
  print(i)
  print(VARs[i] %in% colnames(df))
}
missing_vars <- VARs[!VARs %in% colnames(df)]
print(missing_vars)

ncandf<- df[,c("school_year2",
                     "socits_ID",
               "Who_NotCanteen_1_hidden_ID",
               "Who_NotCanteen_2_hidden_ID",
               "Who_NotCanteen_3_hidden_ID",
               "Who_NotCanteen_4_hidden_ID",
               "Who_NotCanteen_5_hidden_ID",
               "Who_NotCanteen_6_hidden_ID",
               "Who_NotCanteen_7_hidden_ID",
               "Who_NotCanteen_8_hidden_ID",
               "Who_NotCanteen_9_hidden_ID",
               "Who_NotCanteen_10_hidden_ID",
               "Who_NotCanteen_11_hidden_ID",
               "Who_NotCanteen_12_hidden_ID",
               "Who_NotCanteen_13_hidden_ID",
               "Who_NotCanteen_14_hidden_ID",
               "Who_NotCanteen_15_hidden_ID",
               "Who_NotCanteen_16_hidden_ID",
                     "Whoelse_NotCanteen_1_hidden_ID",
                     "Whoelse_NotCanteen_2_hidden_ID",
                     "Whoelse_NotCanteen_3_hidden_ID"
)]

ncan_nets = list() 

for (i in 1:length(scsy)){
  school <- ncandf[ncandf$school_year2 == scsy[i], ]
  
  sx1 <- subset(school, select = -c(school_year2))
  edge1 <- as.data.frame(apply(sx1, 2, function(x) as.numeric(x)))
  edgeY <- data.frame()
  for (k in 2:ncol(edge1)) {
    edgeY <- rbind(edgeY, cbind(edge1[, 1], edge1[, k]))
  }
  
  colnames(edgeY) <- c("respondent_id", "alter")
  edgecleanY <- edgeY[!is.na(edgeY$alter),]
  edgecleanY <- edgecleanY[!duplicated(edgecleanY), ]
  edgecleanY <- edgecleanY[edgecleanY$respondent_id != edgecleanY$alter,]
  
  prenet<-graph_from_data_frame(edgecleanY, directed = TRUE, vertices = NULL)
  
  vec1 <- sx1$socits_ID
  vec4 <- unique(c(edgecleanY$respondent_id, edgecleanY$alter))
  diff <- setdiff(vec1,vec4)
  
  prenet1 <- prenet + vertices(diff)
  
  ncan_nets[[i]] <- simplify(prenet1)
}

# save situated networks
dataframe_loc <- "<INSERT YOUR LOCAL DIRECTORY HERE>"

saveRDS(can_nets, file = paste(dataframe_loc, "/can_nets_time2.rds", sep=""))
saveRDS(ncan_nets, file = paste(dataframe_loc, "/ncan_nets_time2.rds", sep=""))