#########################

##PURPOSE

##Take the large dataframe of responses and generate the unsituated network

##INPUT

##The large data frame of responses

##OUTPUT

##Unsituated network objects

############################

##load in the header file

library(rstudioapi)

current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")

############################

#Load in the data

if(is.numeric(sel_imp)){
  
  df <- read.csv("/1460_SOCITS_school_3_baseline_and_repeat_imp_1.csv")
  
}else{
  
  df<-read.csv("/1460_SOCITS_school_3_baseline_and_repeat_raw.csv")
  
}

##################
networks.df<-df %>% select(socits_ID,school_year2, grep("Friends|Not_friends|Whoelse", names(df), value = TRUE))

path <- "INSERT PATH HERE"

getwd()

# # Read in
# 
# df <- openxlsx::read.xlsx(paste0(dataframe_loc,"/2100_SOCITS_school_3_timepoint_2_raw_c.xlsx"))

#################################################################
#   Creating the network - positive ties
#################################################################

unique(df$school_year2) # also NA
table(df$school_year2)
#jay:Categorise gender as binary boy Yes/No. Girls and trans tend to have worse mental health, and combining increases statistical power
# df$Gender <- ifelse(df$Identity == 0, 0,
#                     ifelse(df$Identity %in% c(, ), 1, NA))
# 
# df$Gender <- as.factor(df$Gender)
scsy <- c(1,3,5)

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}



snadf_baseline<- df[,c("school_year2", # was participated1 before
              "socits_ID",
              "Friends_1_baseline",
              "Friends_2_baseline",
              "Friends_3_baseline",
              "Friends_4_baseline",
              "Friends_5_baseline",
              "Friends_6_baseline",
              "Friends_7_baseline",
              "Friends_8_baseline",
              "Friends_9_baseline",
              "Friends_10_baseline"
)]




# snadf[snadf=="9999"] <- NA
# snadf[snadf==9999] <- NA
# 
# snadf[snadf=="999"] <- NA
# snadf[snadf==999] <- NA
# 
# snadf[snadf=="99999"] <- NA
# snadf[snadf==99999] <- NA


soc_net_baseline = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- snadf_baseline[snadf_baseline$school_year2 == scsy[i], ]
  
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
  
  soc_net_baseline[[i]] <- prenet1
}

gorder(soc_net_baseline[[1]])


# plot one

NET <- soc_net_baseline[[1]]
set.seed(1457777)

lay <- layout_nicely(NET)

plot(NET, 
     vertex.size=6, 
     vertex.label=NA, 
     edge.arrow.size = 0.005,
     vertex.frame.color = "white",
     arrow.mode = "-",
     edge.color = "gray",
     vertex.color = "darkblue",
     #main = "Frendiships networks"
     layout = lay) 

length(soc_net_baseline)

####################################################################
#  Negative ties
#################################################################

scsy <- c(1,3,5)

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}


snadfn_baseline<- df[,c("school_year2", 
               "socits_ID",
               "Not_friends_1_baseline",
               "Not_friends_2_baseline",
               "Not_friends_3_baseline"
)]

#View(snadfn)


# snadf[snadf=="9999"] <- NA
# snadf[snadf==9999] <- NA
# 
# snadf[snadf=="999"] <- NA
# snadf[snadf==999] <- NA
# 
# snadf[snadf=="99999"] <- NA
# snadf[snadf==99999] <- NA


socn_net_baseline = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- snadfn_baseline[snadfn_baseline$school_year2 == scsy[i], ]
  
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
  
  socn_net_baseline[[i]] <- prenet1
}

gorder(socn_net_baseline[[1]]) # 155

# plot one

NET <- socn_net_baseline[[3]]
set.seed(1457777)

lay <- layout_nicely(NET)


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

length(socn_net_baseline)


# save network objects


#save(soc_net, file = "Pos_nets.RData")

# Load the file back
#load("Pos_net.RData")

#jay:changed the loc as wasn't able to load the file 
path <- getwd()  # Reset 'path' to the correct string
saveRDS(soc_net_baseline, file = paste(path, "/soc_net_baseline.rds", sep=""))
saveRDS(socn_net_baseline, file = paste(path, "/socn_net_baseline.rds", sep=""))

# Save the igraph object
save(soc_net_baseline, file = "4000_Pos__baseline_nets.rdata")
save(socn_net_baseline, file = "4000_Neg__baseline_nets.rdata")

# Load the igraph object
#soc_net<- readRDS("Pos_nets.rds")
#jay:changed the loc as wasn't able to load the file 
#soc_net<- readRDS(paste0(dataframe_loc,"/4000_Pos_nets.rds"))


##############################################################################
#             Adding outdegree and indegrees in networks
#      -- they are non-normalized !!
##############################################################################

# Positive indegree and outdegree

dfpod_baseline <- list()
dfpid_baseline<- list()

for(i in 1:length(soc_net_baseline)){
  pod_baseline <- igraph::degree(soc_net_baseline[[i]],   
                        mode = "out",
                        normalized = FALSE)
  pod_baseline <- as.data.frame(pod_baseline)
  pod_baseline$id <- row.names(pod_baseline)
  dfpod_baseline[[i]] <- pod_baseline
  
  pid_baseline <- igraph::degree(soc_net_baseline[[i]],   
                        mode = "in",
                        normalized = FALSE)
  pid_baseline <- as.data.frame(pid_baseline)
  pid_baseline$id <- row.names(pid_baseline)
  dfpid_baseline[[i]]<- pid_baseline
  
}

dfod2_baseline <- do.call(rbind, dfpod_baseline) # outdegree
dfid2_baseline <- do.call(rbind, dfpid_baseline) # indegree

degdf_baseline <- merge(dfod2_baseline, dfid2_baseline, by = "id", all = T) # ask if 935 each could give 1399

outdegree_sum <- aggregate(pod_baseline ~ id, data = degdf_baseline, FUN = sum)
indegree_sum <- aggregate(pid_baseline ~ id, data = degdf_baseline, FUN = sum)
degdf_baseline_nd<-merge(outdegree_sum, indegree_sum, by = "id", all = T)

dim(degdf_baseline_nd)

head(degdf_baseline_nd)

# adding the variable to dataf2 dataset
str(df$socits_ID)
str(degdf_baseline_nd$id)
degdf_baseline_nd$socits_ID <- as.numeric(as.character(degdf_baseline_nd$id))
df <- merge(df, degdf_baseline_nd, by = "socits_ID", all.x = T)

dim(df)
df$pod_baseline
df$pid_baseline

# Change the names
colnames(df)[colnames(df) == "pid_baseline"] <- "pos_indegree_baseline"
colnames(df)[colnames(df) == "pod_baseline"] <- "pos_outdegree_baseline"

# Negative indegree and outdegree

dfnod_baseline <- list()
dfnid_baseline<- list()

for(i in 1:length(socn_net_baseline)){
  nod_baseline <- igraph::degree(socn_net_baseline[[i]],   
                        mode = "out",
                        normalized = FALSE)
  nod_baseline <- as.data.frame(nod_baseline)
  nod_baseline$id <- row.names(nod_baseline)
  dfnod_baseline[[i]] <- nod_baseline
  
  nid_baseline <- igraph::degree(socn_net_baseline[[i]],   
                        mode = "in",
                        normalized = FALSE)
  nid_baseline <- as.data.frame(nid_baseline)
  nid_baseline$id <- row.names(nid_baseline)
  dfnid_baseline[[i]]<- nid_baseline
  
}

dfnod2_baseline <- do.call(rbind, dfnod_baseline) # outdegree
dfnid2_baseline <- do.call(rbind, dfnid_baseline) # indegree

degndf_baseline <- merge(dfnod2_baseline, dfnid2_baseline, by = "id", all = T)

outdegree_sum <- aggregate(nod_baseline ~ id, data = degndf_baseline, FUN = sum)
indegree_sum <- aggregate(nid_baseline ~ id, data = degndf_baseline, FUN = sum)
degndf_baseline_nd<-merge(outdegree_sum, indegree_sum, by = "id", all = T)


dim(degndf_baseline_nd)

# adding the variable to dataf2 dataset
str(df$socits_ID)
str(degndf_baseline_nd$id)
degndf_baseline_nd$socits_ID <- as.numeric(as.character(degndf_baseline_nd$id))
df <- merge(df, degndf_baseline_nd, by = "socits_ID", all.x = T)

dim(df)
df$nod_baseline
df$nid_baseline

# Change the names
colnames(df)[colnames(df) == "nid_baseline"] <- "neg_indegree_baseline"
colnames(df)[colnames(df) == "nod_baseline"] <- "neg_outdegree_baseline"

df <- df %>% select(-matches("id.x" , ignore.case = TRUE))
df <- df %>% select(-matches("id.y" , ignore.case = TRUE))


################################
#for repeat
#################################
# 
# df$Gender <- as.factor(df$Gender)
scsy <- c(1,3,5)

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}



snadf_repeat<- df[,c("school_year2", # was participated1 before
                     "socits_ID",
                     "Friends_1_repeat",
                     "Friends_2_repeat",
                     "Friends_3_repeat",
                     "Friends_4_repeat",
                     "Friends_5_repeat",
                     "Friends_6_repeat",
                     "Friends_7_repeat",
                     "Friends_8_repeat",
                     "Friends_9_repeat",
                     "Friends_10_repeat"
)]




# snadf[snadf=="9999"] <- NA
# snadf[snadf==9999] <- NA
# 
# snadf[snadf=="999"] <- NA
# snadf[snadf==999] <- NA
# 
# snadf[snadf=="99999"] <- NA
# snadf[snadf==99999] <- NA


soc_net_repeat = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- snadf_repeat[snadf_repeat$school_year2 == scsy[i], ]
  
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
  
  soc_net_repeat[[i]] <- prenet1
}

gorder(soc_net_repeat[[1]])


# plot one

NET <- soc_net_repeat[[1]]
set.seed(1457777)

lay <- layout_nicely(NET)

plot(NET, 
     vertex.size=6, 
     vertex.label=NA, 
     edge.arrow.size = 0.005,
     vertex.frame.color = "white",
     arrow.mode = "-",
     edge.color = "gray",
     vertex.color = "darkblue",
     #main = "Frendiships networks"
     layout = lay) 

length(soc_net_repeat)

####################################################################
#  Negative ties
#################################################################

scsy <- c(1,3,5)

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}


snadfn_repeat<- df[,c("school_year2", 
                      "socits_ID",
                      "Not_friends_1_repeat",
                      "Not_friends_2_repeat",
                      "Not_friends_3_repeat"
)]

#View(snadfn)


# snadf[snadf=="9999"] <- NA
# snadf[snadf==9999] <- NA
# 
# snadf[snadf=="999"] <- NA
# snadf[snadf==999] <- NA
# 
# snadf[snadf=="99999"] <- NA
# snadf[snadf==99999] <- NA


socn_net_repeat = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- snadfn_repeat[snadfn_repeat$school_year2 == scsy[i], ]
  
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
  
  socn_net_repeat[[i]] <- prenet1
}

gorder(socn_net_repeat[[2]]) # 155

# plot one

NET <- socn_net_repeat[[3]]
set.seed(1457777)

lay <- layout_nicely(NET)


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

length(socn_net_repeat)


# save network objects


#save(soc_net, file = "Pos_nets.RData")

# Load the file back
#load("Pos_net.RData")

#jay:changed the loc as wasn't able to load the file 
path <- getwd()  # Reset 'path' to the correct string
saveRDS(soc_net_repeat, file = paste(path, "/soc_net_repeat.rds", sep=""))
saveRDS(socn_net_repeat, file = paste(path, "/socn_net_repeat.rds", sep=""))

# Save the igraph object
save(soc_net_repeat, file = "4000_Pos__repeat_nets.rdata")
save(socn_net_repeat, file = "4000_Neg__repeat_nets.rdata")

# Load the igraph object
#soc_net<- readRDS("Pos_nets.rds")
#jay:changed the loc as wasn't able to load the file 
#soc_net<- readRDS(paste0(dataframe_loc,"/4000_Pos_nets.rds"))


##############################################################################
#             Adding outdegree and indegrees in networks
#      -- they are non-normalized !!
##############################################################################

# Positive indegree and outdegree

dfpod_repeat <- list()
dfpid_repeat<- list()

for(i in 1:length(soc_net_repeat)){
  pod_repeat <- igraph::degree(soc_net_repeat[[i]],   
                               mode = "out",
                               normalized = FALSE)
  pod_repeat <- as.data.frame(pod_repeat)
  pod_repeat$id <- row.names(pod_repeat)
  dfpod_repeat[[i]] <- pod_repeat
  
  pid_repeat <- igraph::degree(soc_net_repeat[[i]],   
                               mode = "in",
                               normalized = FALSE)
  pid_repeat <- as.data.frame(pid_repeat)
  pid_repeat$id <- row.names(pid_repeat)
  dfpid_repeat[[i]]<- pid_repeat
  
}

dfod2_repeat <- do.call(rbind, dfpod_repeat) # outdegree
dfid2_repeat <- do.call(rbind, dfpid_repeat) # indegree

degdf_repeat <- merge(dfod2_repeat, dfid2_repeat, by = "id", all = T) # ask if 935 each could give 1399

outdegree_sum <- aggregate(pod_repeat ~ id, data = degdf_repeat, FUN = sum)
indegree_sum <- aggregate(pid_repeat ~ id, data = degdf_repeat, FUN = sum)
degdf_repeat_nd<-merge(outdegree_sum, indegree_sum, by = "id", all = T)

dim(degdf_repeat_nd)

head(degdf_repeat_nd)

# adding the variable to dataf2 dataset
str(df$socits_ID)
str(degdf_repeat_nd$id)
degdf_repeat_nd$socits_ID <- as.numeric(as.character(degdf_repeat_nd$id))
df <- merge(df, degdf_repeat_nd, by = "socits_ID", all.x = T)

dim(df)
df$pod_repeat
df$pid_repeat

# Change the names
colnames(df)[colnames(df) == "pid_repeat"] <- "pos_indegree_repeat"
colnames(df)[colnames(df) == "pod_repeat"] <- "pos_outdegree_repeat"

# Negative indegree and outdegree

dfnod_repeat <- list()
dfnid_repeat<- list()

for(i in 1:length(socn_net_repeat)){
  nod_repeat <- igraph::degree(socn_net_repeat[[i]],   
                               mode = "out",
                               normalized = FALSE)
  nod_repeat <- as.data.frame(nod_repeat)
  nod_repeat$id <- row.names(nod_repeat)
  dfnod_repeat[[i]] <- nod_repeat
  
  nid_repeat <- igraph::degree(socn_net_repeat[[i]],   
                               mode = "in",
                               normalized = FALSE)
  nid_repeat <- as.data.frame(nid_repeat)
  nid_repeat$id <- row.names(nid_repeat)
  dfnid_repeat[[i]]<- nid_repeat
  
}

dfnod2_repeat <- do.call(rbind, dfnod_repeat) # outdegree
dfnid2_repeat <- do.call(rbind, dfnid_repeat) # indegree

degndf_repeat <- merge(dfnod2_repeat, dfnid2_repeat, by = "id", all = T)

outdegree_sum <- aggregate(nod_repeat ~ id, data = degndf_repeat, FUN = sum)
indegree_sum <- aggregate(nid_repeat ~ id, data = degndf_repeat, FUN = sum)
degndf_repeat_nd<-merge(outdegree_sum, indegree_sum, by = "id", all = T)


dim(degndf_repeat_nd)

# adding the variable to dataf2 dataset
str(df$socits_ID)
str(degndf_repeat_nd$id)
degndf_repeat_nd$socits_ID <- as.numeric(as.character(degndf_repeat_nd$id))
df <- merge(df, degndf_repeat_nd, by = "socits_ID", all.x = T)

dim(df)
df$nod_repeat
df$nid_repeat

# Change the names
colnames(df)[colnames(df) == "nid_repeat"] <- "neg_indegree_repeat"
colnames(df)[colnames(df) == "nod_repeat"] <- "neg_outdegree_repeat"

df <- df %>% select(-matches("id.x" , ignore.case = TRUE))
df <- df %>% select(-matches("id.y" , ignore.case = TRUE))

write.xlsx(df, "J:/SPHSU/Projects/projects/SOCITS S00606/Data/AnonymisedData/Surveys/school_3/dataframes/4000_SOCITS_school_3_baseline_repeat.xlsx")

