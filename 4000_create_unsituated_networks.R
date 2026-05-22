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
# 
# if(is.numeric(sel_imp)){
#   
#   df <- read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_imp_",sel_imp,".csv"))
#   
# }else{
#   
#   df<-read.csv(paste0(dataframe_loc,"/2100_SOCITS_school_",school_id,"_timepoint_",timepoint,"_raw_cbounded_t1_2.xlsx"))
#   
# }

path <- "INSERT FOLDER LOCATION HERE"
file <- paste0(path, "/2100_SOCITS_school_3_timepoint_1_num_bounded_imp_1.csv")
df <- read.csv(file)

##################

#################################################################
#   Creating the network - positive ties
#################################################################

unique(df$school_year) # also NA
table(df$school_year2)

#df$Identity_baseline #for baseline data 
# df$Gender <- ifelse(df$Identity_baseline == "Boy", 0,
#                     ifelse(df$Identity_baseline %in% c("Girl", "Trans/NB"), 1, NA))

df$Identity
df$Gender <- ifelse(df$Identity == "Boy", 0,
                    ifelse(df$Identity %in% c("Girl", "Trans/NB"), 1, NA))

df$Gender <- as.factor(df$Gender)
scsy <- c(1,3,5) 

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}

#names(df)

# snadf <- df[,c("school_year2", 
#                  "socits_ID",
#                  "Friends_1_baseline",
#                  "Friends_2_baseline",
#                  "Friends_3_baseline",
#                  "Friends_4_baseline",
#                  "Friends_5_baseline",
#                  "Friends_6_baseline",
#                  "Friends_7_baseline",
#                  "Friends_8_baseline",
#                  "Friends_9_baseline",
#                  "Friends_10_baseline"
# )]

snadf<- df[,c("school_year2", # was participated1 before
              "socits_ID",
              "Friends_1_hidden_ID",
              "Friends_2_hidden_ID",
              "Friends_3_hidden_ID",
              "Friends_4_hidden_ID",
              "Friends_5_hidden_ID",
              "Friends_6_hidden_ID",
              "Friends_7_hidden_ID",
              "Friends_8_hidden_ID",
              "Friends_9_hidden_ID",
              "Friends_10_hidden_ID"
)]




# snadf[snadf=="9999"] <- NA
# snadf[snadf==9999] <- NA
# 
# snadf[snadf=="999"] <- NA
# snadf[snadf==999] <- NA
# 
# snadf[snadf=="99999"] <- NA
# snadf[snadf==99999] <- NA


soc_net = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- snadf[snadf$school_year2 == scsy[i], ]
  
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
  
  vec1 <- sx1$socits_ID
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
  
  soc_net[[i]] <- prenet1
}

gorder(soc_net[[1]])


# plot one

NET <- soc_net[[3]]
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

length(soc_net)


####################################################################
#  Negative ties
#################################################################

scsy <- c(1,3,5) 


idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}


names(df)
snadfn<- df[,c("school_year2",
               "socits_ID",
               "Not_friends_1_hidden_ID",
               "Not_friends_2_hidden_ID",
               "Not_friends_3_hidden_ID"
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


socn_net = list()


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- snadfn[snadfn$school_year2 == scsy[i], ]
  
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
  
  vec1 <- sx1$socits_ID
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
  
  socn_net[[i]] <- prenet1
}

gorder(socn_net[[1]]) 

# plot one

NET <- socn_net[[1]]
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

length(socn_net)

# save network objects


#save(soc_net, file = "Pos_nets.RData")

# Load the file back
#load("Pos_net.RData")

#jay:changed the loc as wasn't able to load the file 
path <- getwd()  # Reset 'path' to the correct string
saveRDS(soc_net, file = paste(path, "/soc_net_time1_bounded.rds", sep=""))
saveRDS(socn_net, file = paste(path, "/socn_net_time1_bounded.rds", sep=""))

# Save the igraph object

saveRDS(soc_net, file = "4000_Pos_nets_time1_bounded.rds")
saveRDS(socn_net, file = "4000_Neg_nets_time1_bounded.rds")



# Load the igraph object
#soc_net<- readRDS("Pos_nets.rds")
#jay:changed the loc as wasn't able to load the file 
#soc_net<- readRDS(paste0(dataframe_loc,"/4000_Pos_nets.rds"))


##############################################################################
#             Adding outdegree and indegrees in networks
#      -- they are non-normalized !!
##############################################################################

# Positive indegree and outdegree

dfpod <- list()
dfpid<- list()

for(i in 1:length(soc_net)){
  pod <- igraph::degree(soc_net[[i]],   
                        mode = "out",
                        normalized = FALSE)
  pod <- as.data.frame(pod)
  pod$id <- row.names(pod)
  dfpod[[i]] <- pod
  
  pid <- igraph::degree(soc_net[[i]],   
                        mode = "in",
                        normalized = FALSE)
  pid <- as.data.frame(pid)
  pid$id <- row.names(pid)
  dfpid[[i]]<- pid
  
}

dfod2 <- do.call(rbind, dfpod) # outdegree
dfid2 <- do.call(rbind, dfpid) # indegree

degdf <- merge(dfod2, dfid2, by = "id", all = T)

dim(degdf)

head(degdf)

# adding the variable to dataf2 dataset
str(df$socits_ID)
str(degdf$id)
degdf <- degdf[!duplicated(degdf$id), ]
degdf$socits_ID <- as.numeric(as.character(degdf$id))
df <- merge(df, degdf, by = "socits_ID", all.x = T)

dim(df)
df$pod
df$pid

# Change the names
colnames(df)[colnames(df) == "pid"] <- "pos_indegree"
colnames(df)[colnames(df) == "pod"] <- "pos_outdegree"

# Negative indegree and outdegree

dfnod <- list()
dfnid<- list()

for(i in 1:length(socn_net)){
  nod <- igraph::degree(socn_net[[i]],   
                        mode = "out",
                        normalized = FALSE)
  nod <- as.data.frame(nod)
  nod$id <- row.names(nod)
  dfnod[[i]] <- nod
  
  nid <- igraph::degree(socn_net[[i]],   
                        mode = "in",
                        normalized = FALSE)
  nid <- as.data.frame(nid)
  nid$id <- row.names(nid)
  dfnid[[i]]<- nid
  
}

dfnod2 <- do.call(rbind, dfnod) # outdegree
dfnid2 <- do.call(rbind, dfnid) # indegree

degndf <- merge(dfnod2, dfnid2, by = "id", all = T)

dim(degndf)

# adding the variable to dataf2 dataset
str(df$socits_ID)
str(degndf$id)

degndf <- degndf[!duplicated(degndf$id), ]

degndf$socits_ID <- as.numeric(as.character(degndf$id))
df <- merge(df, degndf, by = "socits_ID", all.x = T)

dim(df)
df$nod
df$nid

# Change the names
colnames(df)[colnames(df) == "nid"] <- "neg_indegree"
colnames(df)[colnames(df) == "nod"] <- "neg_outdegree"

#Sanity chcek to see any id is duplicated
sum(duplicated(degdf$id))
#[1] 0
sum(duplicated(degndf$id))
#[1] 0
#names(df)
write.xlsx(df, paste0(dataframe_loc,"/4000_SOCITS_school_3_timepoint_1_bounded_new.xlsx")) # just bounded was probalily for just participants at both time1 and 2 but new has only time 1 participants 
##################################################################

###############################
# following data has bounded networks for time 1 and 2 for longitudinal analysis
##################################
library(openxlsx)
path <- "J:/SPHSU/Projects/projects/SOCITS S00606/Data/AnonymisedData/Surveys/school_3_time_1/dataframes"
file <- paste0(path, "/2100_SOCITS_school_3_time_1_raw_cbounded_t1_2.xlsx")
df <- read.xlsx(file)

##################



# df <- read.csv("J:/SPHSU/Projects/projects/SOCITS S00606/Data/AnonymisedData/Surveys/school_3/dataframes/1350_anon_networks_3.csv")
# 
# 
# networks.df <- df %>% select(c(socits_ID, grep("_hidden_id", names(df), value = T)))
# networks.df <- networks.df[1:11]
# 
# getwd()



#################################################################
#   Creating the network - positive ties
#################################################################

unique(df$school_year) # also NA
table(df$school_year2)

#df$Identity_baseline #for baseline data 
#jay:Categorise gender as binary boy Yes/No. Girls and trans tend to have worse mental health, and combining increases statistical power
# df$Gender <- ifelse(df$Identity_baseline == "Boy", 0,
#                     ifelse(df$Identity_baseline %in% c("Girl", "Trans/NB"), 1, NA))

df$Identity
df$Gender <- ifelse(df$Identity == "Boy", 0,
                    ifelse(df$Identity %in% c("Girl", "Trans/NB"), 1, NA))

df$Gender <- as.factor(df$Gender)
#scsy <- c(1,3,5) 
scsy <- c(1,5) # new year bounded data has only year 1 and 5 
idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}

#names(df)

# snadf <- df[,c("school_year2", 
#                  "socits_ID",
#                  "Friends_1_baseline",
#                  "Friends_2_baseline",
#                  "Friends_3_baseline",
#                  "Friends_4_baseline",
#                  "Friends_5_baseline",
#                  "Friends_6_baseline",
#                  "Friends_7_baseline",
#                  "Friends_8_baseline",
#                  "Friends_9_baseline",
#                  "Friends_10_baseline"
# )]

snadf<- df[,c("school_year2", # was participated1 before
              "socits_ID",
              "Friends_1_hidden_ID",
              "Friends_2_hidden_ID",
              "Friends_3_hidden_ID",
              "Friends_4_hidden_ID",
              "Friends_5_hidden_ID",
              "Friends_6_hidden_ID",
              "Friends_7_hidden_ID",
              "Friends_8_hidden_ID",
              "Friends_9_hidden_ID",
              "Friends_10_hidden_ID"
)]




# snadf[snadf=="9999"] <- NA
# snadf[snadf==9999] <- NA
# 
# snadf[snadf=="999"] <- NA
# snadf[snadf==999] <- NA
# 
# snadf[snadf=="99999"] <- NA
# snadf[snadf==99999] <- NA


soc_net = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- snadf[snadf$school_year2 == scsy[i], ]
  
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
  
  vec1 <- sx1$socits_ID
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
  
  soc_net[[i]] <- prenet1
}

gorder(soc_net[[2]])


# plot one

NET <- soc_net[[2]]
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

length(soc_net)


####################################################################
#  Negative ties
#################################################################

#scsy <- c(1,3,5) 
scsy <- c(1,5) # new year bounded data has only year 1 and 5 

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}


names(df)
snadfn<- df[,c("school_year2",
               "socits_ID",
               "Not_friends_1_hidden_ID",
               "Not_friends_2_hidden_ID",
               "Not_friends_3_hidden_ID"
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


socn_net = list()


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- snadfn[snadfn$school_year2 == scsy[i], ]
  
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
  
  vec1 <- sx1$socits_ID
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
  
  socn_net[[i]] <- prenet1
}

gorder(socn_net[[1]]) 

# plot one

NET <- socn_net[[2]]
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

length(socn_net)

# save network objects


#save(soc_net, file = "Pos_nets.RData")

# Load the file back
#load("Pos_net.RData")

#jay:changed the loc as wasn't able to load the file 
path <- getwd()  # Reset 'path' to the correct string
saveRDS(soc_net, file = paste(path, "/soc_net_time1.rds", sep="")) # has data for only participants who participated in both time 1 and time2
saveRDS(socn_net, file = paste(path, "/socn_net_time1.rds", sep=""))

# Save the igraph object

saveRDS(soc_net, file = "4000_Pos_nets_time1.rds")
saveRDS(socn_net, file = "4000_Neg_nets_time1.rds")



# Load the igraph object
#soc_net<- readRDS("Pos_nets.rds")
#jay:changed the loc as wasn't able to load the file 
#soc_net<- readRDS(paste0(dataframe_loc,"/4000_Pos_nets.rds"))


##############################################################################
#             Adding outdegree and indegrees in networks
#      -- they are non-normalized !!
##############################################################################

# Positive indegree and outdegree

dfpod <- list()
dfpid<- list()

for(i in 1:length(soc_net)){
  pod <- igraph::degree(soc_net[[i]],   
                        mode = "out",
                        normalized = FALSE)
  pod <- as.data.frame(pod)
  pod$id <- row.names(pod)
  dfpod[[i]] <- pod
  
  pid <- igraph::degree(soc_net[[i]],   
                        mode = "in",
                        normalized = FALSE)
  pid <- as.data.frame(pid)
  pid$id <- row.names(pid)
  dfpid[[i]]<- pid
  
}

dfod2 <- do.call(rbind, dfpod) # outdegree
dfid2 <- do.call(rbind, dfpid) # indegree

degdf <- merge(dfod2, dfid2, by = "id", all = T)

dim(degdf)

head(degdf)

# adding the variable to dataf2 dataset
str(df$socits_ID)
str(degdf$id)
degdf$socits_ID <- as.numeric(as.character(degdf$id))
df <- merge(df, degdf, by = "socits_ID", all.x = T)

dim(df)
df$pod
df$pid

# Change the names
colnames(df)[colnames(df) == "pid"] <- "pos_indegree"
colnames(df)[colnames(df) == "pod"] <- "pos_outdegree"

# Negative indegree and outdegree

dfnod <- list()
dfnid<- list()

for(i in 1:length(socn_net)){
  nod <- igraph::degree(socn_net[[i]],   
                        mode = "out",
                        normalized = FALSE)
  nod <- as.data.frame(nod)
  nod$id <- row.names(nod)
  dfnod[[i]] <- nod
  
  nid <- igraph::degree(socn_net[[i]],   
                        mode = "in",
                        normalized = FALSE)
  nid <- as.data.frame(nid)
  nid$id <- row.names(nid)
  dfnid[[i]]<- nid
  
}

dfnod2 <- do.call(rbind, dfnod) # outdegree
dfnid2 <- do.call(rbind, dfnid) # indegree

degndf <- merge(dfnod2, dfnid2, by = "id", all = T)

dim(degndf)

# adding the variable to dataf2 dataset
str(df$socits_ID)
str(degndf$id)
degndf$socits_ID <- as.numeric(as.character(degndf$id))
df <- merge(df, degndf, by = "socits_ID", all.x = T)

dim(df)
df$nod
df$nid

# Change the names
colnames(df)[colnames(df) == "nid"] <- "neg_indegree"
colnames(df)[colnames(df) == "nod"] <- "neg_outdegree"

#Sanity chcek to see any id is duplicated
sum(duplicated(degdf$socits_ID))
#[1] 0
sum(duplicated(degndf$socits_ID))
#[1] 0
#names(df)
#write.xlsx(df, paste0(dataframe_loc,"/4000_SOCITS_school_3_timepoint_1_bounded.xlsx"))
##################################################################


path <- "INSERT FOLDER HERE"
file <- paste0(path, "/2100_SOCITS_school_3_time_2_raw_cbounded_t2_1.xlsx")
df <- read.xlsx(file)
#################################################################
#   Creating the network - positive ties
#################################################################

unique(df$school_year2)# also NA
table(df$school_year2)
# df$Gender <- ifelse(df$Identity == 0, 0,
#                     ifelse(df$Identity %in% c(, ), 1, NA))
# 
# df$Gender <- as.factor(df$Gender)
scsy <- c(1,5) # this is time2 year bounded data, there's only year 1 and 5 

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}



snadf_time_2<- df[,c("school_year2", 
                     "socits_ID",
                     "Friends_1_hidden_ID",
                     "Friends_2_hidden_ID",
                     "Friends_3_hidden_ID",
                     "Friends_4_hidden_ID",
                     "Friends_5_hidden_ID",
                     "Friends_6_hidden_ID",
                     "Friends_7_hidden_ID",
                     "Friends_8_hidden_ID",
                     "Friends_9_hidden_ID",
                     "Friends_10_hidden_ID"
)]




# snadf[snadf=="9999"] <- NA
# snadf[snadf==9999] <- NA
# 
# snadf[snadf=="999"] <- NA
# snadf[snadf==999] <- NA
# 
# snadf[snadf=="99999"] <- NA
# snadf[snadf==99999] <- NA


soc_net_time_2 = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- snadf_time_2[snadf_time_2$school_year2 == scsy[i], ]
  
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
  
  vec1 <- sx1$socits_ID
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
  
  soc_net_time_2[[i]] <- prenet1
}

gorder(soc_net_time_2[[1]])


# plot one

NET <- soc_net_time_2[[1]]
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

length(soc_net_time_2)

####################################################################
#  Negative ties
#################################################################

scsy <- c(1,5)

idfs <- list()
for(i in 1:length(scsy)){
  idf <- df[df$school_year2== scsy[i], ]
  idfs[[i]] <- as.character(idf$socits_ID)
}


snadfn_time_2<- df[,c("school_year2", 
                      "socits_ID",
                      "Not_friends1_1_hidden_ID",
                      "Not_Friends2_2_hidden_ID",
                      "Not_friends3_3_hidden_ID"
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


socn_net_time_2 = list() 


for (i in 1:length(scsy)){
  #Pull out individual schools#
  school <- snadfn_time_2[snadfn_time_2$school_year2 == scsy[i], ]
  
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
  
  vec1 <- sx1$socits_ID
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
  
  socn_net_time_2[[i]] <- prenet1
}

gorder(socn_net_time_2[[2]]) # 155

# plot one

NET <- socn_net_time_2[[2]]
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

length(socn_net_time_2)


# save network objects


#save(soc_net, file = "Pos_nets.RData")

# Load the file back
#load("Pos_net.RData")

path <- getwd()  # Reset 'path' to the correct string
saveRDS(soc_net_time_2, file = paste(path, "/soc_net_time_2.rds", sep=""))
saveRDS(socn_net_time_2, file = paste(path, "/socn_net_time_2.rds", sep=""))

# Save the igraph object
save(soc_net_time_2, file = "4000_Pos_time_2_nets.rds")
save(socn_net_time_2, file = "4000_Neg_time_2_nets.rds")



##############################################################################
#             Adding outdegree and indegrees in networks
#      -- they are non-normalized !!
##############################################################################

# Positive indegree and outdegree

dfpod_time_2 <- list()
dfpid_time_2<- list()

for(i in 1:length(soc_net_time_2)){
  pod_time_2 <- igraph::degree(soc_net_time_2[[i]],   
                               mode = "out",
                               normalized = FALSE)
  pod_time_2 <- as.data.frame(pod_time_2)
  pod_time_2$id <- row.names(pod_time_2)
  dfpod_time_2[[i]] <- pod_time_2
  
  pid_time_2 <- igraph::degree(soc_net_time_2[[i]],   
                               mode = "in",
                               normalized = FALSE)
  pid_time_2 <- as.data.frame(pid_time_2)
  pid_time_2$id <- row.names(pid_time_2)
  dfpid_time_2[[i]]<- pid_time_2
  
}

dfod2_time_2 <- do.call(rbind, dfpod_time_2) # outdegree
dfid2_time_2 <- do.call(rbind, dfpid_time_2) # indegree

degdf_time_2 <- merge(dfod2_time_2, dfid2_time_2, by = "id", all = T) 


dim(degdf_time_2)

head(degdf_time_2)

# adding the variable to dataf2 dataset
str(df$socits_ID)
str(degdf_time_2$id)
degdf_time_2$socits_ID <- as.numeric(as.character(degdf_time_2$id))
df <- merge(df, degdf_time_2, by = "socits_ID", all.x = T)

dim(df)
df$pod_time_2
df$pid_time_2

# Change the names
colnames(df)[colnames(df) == "pid_time_2"] <- "pos_indegree_time_2"
colnames(df)[colnames(df) == "pod_time_2"] <- "pos_outdegree_time_2"

# Negative indegree and outdegree

dfnod_time_2 <- list()
dfnid_time_2<- list()

for(i in 1:length(socn_net_time_2)){
  nod_time_2 <- igraph::degree(socn_net_time_2[[i]],   
                               mode = "out",
                               normalized = FALSE)
  nod_time_2 <- as.data.frame(nod_time_2)
  nod_time_2$id <- row.names(nod_time_2)
  dfnod_time_2[[i]] <- nod_time_2
  
  nid_time_2 <- igraph::degree(socn_net_time_2[[i]],   
                               mode = "in",
                               normalized = FALSE)
  nid_time_2 <- as.data.frame(nid_time_2)
  nid_time_2$id <- row.names(nid_time_2)
  dfnid_time_2[[i]]<- nid_time_2
  
}

dfnod2_time_2 <- do.call(rbind, dfnod_time_2) # outdegree
dfnid2_time_2 <- do.call(rbind, dfnid_time_2) # indegree

degndf_time_2 <- merge(dfnod2_time_2, dfnid2_time_2, by = "id", all = T)
dim(degndf_time_2)

# adding the variable to dataf2 dataset
str(df$socits_ID)
str(degndf_time_2$id)
degndf_time_2$socits_ID <- as.numeric(as.character(degndf_time_2$id))
df <- merge(df, degndf_time_2, by = "socits_ID", all.x = T)

dim(df)
df$nod_time_2
df$nid_time_2

# Change the names
colnames(df)[colnames(df) == "nid_time_2"] <- "neg_indegree_time_2"
colnames(df)[colnames(df) == "nod_time_2"] <- "neg_outdegree_time_2"

#write.xlsx(df, paste0(dataframe_loc,"/4000_SOCITS_school_3_timepoint_2_bounded.xlsx"))

