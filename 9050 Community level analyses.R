###################
#     PaLS 05     #
###################

#rm(list = ls())

#################
#               #
#      Notes    #
#               #
#################

# SL developed this script

#############
#  Purpose  #
#############

# Community level datasets and analysis


#########################
#                       #
#    Load scripts       #
#                       #
#########################

library(dplyr)
library(statnet)
library(igraph)
library(intergraph)
library(data.table)

#########################
#                       #
#    Load packages      #
#                       #
#########################
library(plyr)
library(purrr)
library(openxlsx)
library(readxl)
library(tidyr)
library(openxlsx)

#########################
#                       #
#     Main Script       #
#                       #
#########################


current_path<-rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path ))

source("0000_code_header.R")


#>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#                              THE FUNCTION 
#>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
net_cda <- function(net, school, for_dir = "no", seedN, FUN,... ) {
  swg <- net
  
  set.seed(seedN)
  EB1 <-FUN(
    swg #,
    #modularity = TRUE, 
    #membership = TRUE
  )
  ncom <- length(table(EB1$membership)) # 9
  mod <- modularity(swg, EB1$membership) 
  
  vertex_attr(swg, "E_B1") <- EB1$membership
  
  bas <- c(school, ncom, round(mod, 3))
  
  
  comdat = list()
  for (k in unique(V(swg)$E_B1)) {
    swg2 <- swg
    ed1 <- gsize(swg2)
    swga<- igraph::delete_vertices(swg2, V(swg2)$E_B1 != k)
    ed2 <- gsize(swga)
    # density of swga - community !!!!!!
    dencom <- round(edge_density(swga, loops = FALSE), 3)
    sizecom <- gorder(swga)
    swgb<- igraph::delete_vertices(swg2, V(swg2)$E_B1 == k)
    ed3 <- gsize(swgb)
    
    edo <- ed1 - ed3 - ed2# careful, it can be zero
    if (edo==0) {
      rat <- 0
    } else {
      eda <- ed2 + edo
      rat <- round(edo/eda, 2)
    }
    
    eachcom <- c(k, sizecom, ed2, dencom, rat) 
    comdat[[length(comdat) + 1]] = eachcom
  }
  
  sq <- matrix(unlist(comdat), ncol = 5, byrow = TRUE)
  datcom <- as.data.frame(sq)
  colnames(datcom) = c("com_name","size", "edges","density","rat")
  datcom$schid <- school
  
  # saving the data
  va1<- vertex_attr(swg)
  va1df <- data.frame(va1)
  va1df$schid <- school
  
  finalres <- list(basic = bas, data_com = datcom, dfres = va1df)
  
  return(finalres)
}


# # test
# 
# zet = net_cda(g1_u, school =1, for_dir = "no",  seedN = 199876,
#               FUN=cluster_louvain)
# zet$basic # net based
# zet$data_com # community based
# zet$dfres # node based

#------------------------------------------------------------------------------ 
#      function that organizes the output of "net_cda" to level 1 dataset 
#        (for each network)
#------------------------------------------------------------------------------- 


level1dat <- function(resoff, abb) {
  # resoff: result from net_cda()
  # abb: prefix, e.g., "lo"
  
  # put level-3 info on each node row
  resoff$dfres$net_size_3   <- sum(resoff$data_com$size)
  resoff$dfres$school_id_3  <- round(resoff$basic[1], 0)
  resoff$dfres$N_com_3      <- round(resoff$basic[2], 0)
  resoff$dfres$Modularity_3 <- resoff$basic[3]
  
  # unique community ID within school
  resoff$data_com$uniqueID_2 <- resoff$data_com$schid * 1000 + resoff$data_com$com_name
  
  # map community-level to node-level
  resoff$dfres$uniqueID_2 <- plyr::mapvalues(
    resoff$dfres$E_B1,
    from = resoff$data_com$com_name,
    to   = resoff$data_com$uniqueID_2
  )
  
  resoff$dfres$com_size_2 <- plyr::mapvalues(
    resoff$dfres$uniqueID_2,
    from = resoff$data_com$uniqueID_2,
    to   = resoff$data_com$size
  )
  
  resoff$dfres$edges_2 <- plyr::mapvalues(
    resoff$dfres$uniqueID_2,
    from = resoff$data_com$uniqueID_2,
    to   = resoff$data_com$edges
  )
  
  resoff$dfres$density_2 <- plyr::mapvalues(
    resoff$dfres$uniqueID_2,
    from = resoff$data_com$uniqueID_2,
    to   = resoff$data_com$density
  )
  
  resoff$dfres$rat_2 <- plyr::mapvalues(
    resoff$dfres$uniqueID_2,
    from = resoff$data_com$uniqueID_2,
    to   = resoff$data_com$rat
  )
  
  # use net_size_3 here (bug fix)
  resoff$dfres$com_perN_2 <- round(
    (as.numeric(resoff$dfres$com_size_2) / as.numeric(resoff$dfres$net_size_3)) * 100, 1
  )
  
  # drop non-useful columns
  resoff$dfres$schid <- NULL
  resoff$dfres$E_B1  <- NULL
  
  cdadata <- resoff$dfres
  
  # rename 'name' -> 'id_1' and prefix ALL other columns with abb_
  names(cdadata)[names(cdadata) == "name"] <- "id_1"
  to_prefix <- setdiff(names(cdadata), "id_1")
  names(cdadata)[match(to_prefix, names(cdadata))] <- paste0(abb, "_", to_prefix)
  
  cdadata
}


#===================================================================================
# Preparing the networks and attribute data
#===================================================================================



soc_net <- rio::import("4000_Pos_nets_time1_bounded.rds")
gorder(soc_net[[1]])
g1 <- soc_net[[1]]
g2 <- soc_net[[2]]
g3 <- soc_net[[3]]


Fname1 <- "/2100_SOCITS_school_3_timepoint_1_num_bounded_imp_1.csv"
Fname2 <- "/2100_SOCITS_school_3_timepoint_1_num_imp_1.csv"
Fname3 <- "/2100_SOCITS_school_3_timepoint_1_num_bounded_with_means_imp_1.csv" # we work with this one


df1<- read.csv(paste0(dataframe_loc,Fname1))
colnames(df1)
table(df1$stress_LPA_mod1, useNA = "ifany") # 10
table(df1$stress_LPA_mod2, useNA = "ifany") # 7
table(df1$stress_LPA_mod3, useNA = "ifany") # 5
df2<- read.csv(paste0(dataframe_loc,Fname2))
colnames(df2)
table(df2$stress_LPA_mod1, useNA = "ifany") # 10
table(df2$stress_LPA_mod2, useNA = "ifany") # 7
table(df2$stress_LPA_mod3, useNA = "ifany") # 5

df3<- read.csv(paste0(dataframe_loc,Fname3))
colnames(df3)
table(df3$stress_LPA_mod1, useNA = "ifany")
table(df3$stress_LPA_mod3, useNA = "ifany")
table(df3$Mean_Loneliness, useNA = "ifany")
table(df3$Mean_Stress, useNA = "ifany")
sum(is.na(df3$Mean_Stress))
sum(is.na(df3$Mean_Loneliness))
sum(is.na(df3$stress_LPA_mod1))
sum(is.na(df3$stress_LPA_mod3))
table(df3$loneliness_LPA_mod1) # 3 - we use this one
table(df3$loneliness_LPA_mod2) # 4
table(df3$loneliness_LPA_mod3) # 4
sum(is.na(df3$loneliness_LPA_mod1))

# symmetrize the networks

dev.off()     # repeat until: "null device 1"
sym_weak_simple <- function(g) {
  # collapse opposite directions into one undirected edge
  gu <- as_undirected(g, mode = "collapse")
  # just in case: drop loops & multiedges
  simplify(gu)
}

g1_u <- sym_weak_simple(g1)
g2_u <- sym_weak_simple(g2)
g3_u <- sym_weak_simple(g3)
plot(g1_u, vertex.label = "", vertex.size = 4)
gsize(g1)
gsize(g1_u)

gsize(g2)
gsize(g2_u) # same number of edges!!! - low quality of network data?

gsize(g3)
gsize(g3_u)

# add attributes

node_names1 <- V(g1_u)$name
node_names2 <- V(g2_u)$name
node_names3 <- V(g3_u)$name

match_g1 <- df3[match(node_names1, df3$socits_ID), ]
match_g2 <- df3[match(node_names2, df3$socits_ID), ]
match_g3 <- df3[match(node_names3, df3$socits_ID), ]

dim(match_g3)
colnames (match_g3)
table(match_g1$stress_LPA_mod1, useNA = "ifany") # 119 NA
match_g1$Mean_Stress
#choose which columns to attach 
cols_to_add <- c("stress_LPA_mod1", # we analyse just this one
                 "stress_LPA_mod3", # not this one
                 "loneliness_LPA_mod1", # and this one
                 "Mean_Stress", 
                 "Mean_Loneliness")  

# attach them as vertex attributes
for (col in cols_to_add) {
  g1_u <- set_vertex_attr(g1_u, name = col, value = match_g1[[col]])
  g2_u <- set_vertex_attr(g2_u, name = col, value = match_g2[[col]])
  g3_u <- set_vertex_attr(g3_u, name = col, value = match_g3[[col]])
}

V(g2_u)$Mean_Stress # one NA
V(g2_u)$stress_LPA_mod1
V(g2_u)$loneliness_LPA_mod1


##########################
# louvian - undirected only
##########################
palnet <- list(g1_u, g2_u, g3_u)

lou <- list()
for (i in 1:3) {
  cda <- net_cda(
    palnet[[i]],       # <- use i
    school = i,        # <- keep school aligned with i 
    for_dir = "no",
    seedN = 199876,
    FUN = cluster_louvain,
    weights = NULL
  )
  alldata <- level1dat(resoff = cda, abb = "lo")
  
  # Inspect to confirm names:
  # colnames(alldata)
  
  # Select columns that actually exist (note the names are all prefixed now)
  alldata <- subset(
    alldata,
    select = c(
      id_1,
      lo_stress_LPA_mod1,
      lo_loneliness_LPA_mod1,
      lo_Mean_Stress,
      lo_Mean_Loneliness,
      lo_uniqueID_2,   # <- use this instead of lo_comm_id
      lo_com_size_2,
      lo_edges_2,
      lo_density_2,
      lo_school_id_3,
      lo_net_size_3,
      lo_N_com_3,
      lo_Modularity_3
    )
  )
  
  lou[[length(lou) + 1]] <- alldata
}

colnames(lou[[1]])

findat <- rbindlist(lou)
dim(findat)

write.table(findat, file = "LO_res.csv", dec = ',' ,
            sep = ";",row.names = FALSE, col.names = TRUE)
write.xlsx(findat, "LO_res.xlsx") #

View(findat)

#============================
# multilevel models
#============================

library(ggplot2)  # Graphs
library(lme4)     # Estimating multilevel models 
library(lmerTest) # Printing p-values for the regression coefficients
library(lmtest)   # Likelihood ratio tests
library(optimx)  # required for some optimizer
library(openxlsx)
library(readxl)
library(car)
library(performance)
library(tidyr) # pipe operator
library(MuMIn)
library(stevemisc)
library(dplyr)
library(plyr)
library(texreg)
library(stringr)
library(tidyr)
library(purrr)
# optional:
# library(merTools) # good plots
# library(see)
# library(corrplot)
# library(MuMIn)
# library(GGally)
# library(ggeffects)
# library(EMAtools)

length(unique(findat$lo_uniqueID_2))
table(table(findat$lo_uniqueID_2))  # distribution of obs-per-group
findat$lo_uniqueID_2 <- factor(findat$lo_uniqueID_2)

comm_counts <- table(findat$lo_uniqueID_2)
keep_comms <- names(comm_counts[comm_counts > 1])

findat_filtered <- droplevels(subset(findat, lo_uniqueID_2 %in% keep_comms))



findat_model <- subset(findat_filtered, !is.na(lo_Mean_Stress))
findat_model$lo_uniqueID_2 <- droplevels(findat_model$lo_uniqueID_2)

# Check the result
table(table(findat_filtered$lo_uniqueID_2)) 
any(table(findat_filtered$lo_uniqueID_2) == 0)
colnames(findat)

table(findat$lo_uniqueID_2)
str(findat$lo_Mean_Loneliness) # 250
dim(findat_filtered)

sum(is.na(findat_filtered$lo_Mean_Stress))
M1 <-lmer(lo_Mean_Stress ~ 1+ (1|lo_uniqueID_2), # 
          data   = findat_model,
          REML   = TRUE,
          control = lmerControl(optimizer ="Nelder_Mead")
)  

summary(M1)
icc(M1)
# Intraclass Correlation Coefficient
# 
# Adjusted ICC: 0.096
# Unadjusted ICC: 0.096

M1a <-lmer(lo_Mean_Stress ~ 1+ (1|lo_school_id_3), # 
           data   = findat_model,
           REML   = TRUE,
           control = lmerControl(optimizer ="Nelder_Mead")
)  
summary(M1a)
isSingular(M1a)
table(table(findat_model$lo_uniqueID_2))

length(unique(findat_model$lo_uniqueID_2))
table(table(findat_model$lo_uniqueID_2))


colnames(findat)
findat_model2 <- subset(findat_filtered, !is.na(lo_Mean_Loneliness))
findat_model2$lo_uniqueID_2 <- droplevels(findat_model2$lo_uniqueID_2)

M2 <-lmer(lo_Mean_Loneliness ~ 1+ (1|lo_uniqueID_2), # 
          data   = findat_model2,
          REML   = TRUE,
          control = lmerControl(optimizer ="Nelder_Mead")
)  

summary(M2)
icc(M2)

# # Intraclass Correlation Coefficient
# 
# Adjusted ICC: 0.033
# Unadjusted ICC: 0.033

isSingular(M2)
table(table(findat_model2$lo_uniqueID_2))

length(unique(findat_model2$lo_uniqueID_2))
table(table(findat_model2$lo_uniqueID_2))

M2a <-lmer(lo_Mean_Loneliness ~ 1+ (1|lo_school_id_3), # 
           data   = findat_model2,
           REML   = TRUE,
           control = lmerControl(optimizer ="Nelder_Mead")
)  


summary(M2a)



# The singular fit persists because it’s real: the group-level variance is statistically zero, not a fitting artifact.
# 
# In other words: communities or schools don’t differ meaningfully in mean stress given  our sample.


# Communities and distribution of LPA1 profiles 

#######################################################################
#  new code for LPA 1 stress (10 categories)
#####################################################################



# ---- convex hull helper (reuse for all) ----
add_comm_hulls <- function(layout, memb, border = "grey30", fill_alpha = 0.12, lwd = 2) {
  fill_col <- grDevices::adjustcolor("grey50", alpha.f = fill_alpha)
  for (cid in sort(unique(memb))) {
    vidx <- which(memb == cid)
    if (length(vidx) >= 3) {
      pts <- layout[vidx, , drop = FALSE]
      ch  <- grDevices::chull(pts)
      poly <- pts[c(ch, ch[1]), , drop = FALSE]
      polygon(poly, border = border, col = fill_col, lwd = lwd)
    } else if (length(vidx) == 2) {
      pts <- layout[vidx, , drop = FALSE]
      pad <- 0.015 * max(diff(range(layout[,1])), diff(range(layout[,2])))
      rect(min(pts[,1]) - pad, min(pts[,2]) - pad,
           max(pts[,1]) + pad, max(pts[,2]) + pad,
           border = border, col = fill_col, lwd = lwd)
    }
  }
}

# ---- main utility: plot + table for a given graph and vertex attribute ----
plot_and_tab <- function(g, attr_name,palN, legend_title, outfile_xlsx,lpa_labels, seed = 42) {
  # community detection (Louvain; g must be undirected)
  
  wt <- cluster_louvain(g)
  V(g)$comm_id <- membership(wt)
  memb <- membership(wt)
  
  # ---- ATTRIBUTE & COLORS ----
  x_raw  <- vertex_attr(g, attr_name)
  is_na  <- is.na(x_raw)
  
  # factor without NA as a level
  x_fac  <- factor(x_raw)  # default exclude = NA
  x_lvls <- levels(x_fac)
  n_lvls <- length(x_lvls)
  
  #palN <- grDevices::hcl.colors(n = n_lvls, palette = "Dark 3")
  #cols <- setNames(palN, x_lvls)
  cols <- setNames(rep_len(palN, length(x_lvls)), x_lvls)
  # colours for plotting: give NA vertices a neutral colour if you like
  vcols <- cols[as.character(x_fac)]
  vcols[is_na] <- "grey80"   # optional; or leave as NA if you prefer
  V(g)$color <- vcols
  
  # ---- LAYOUT & PLOT ----
  set.seed(seed)
  lay <- layout_with_fr(g, niter = 2000)
  
  xr <- range(lay[,1]); yr <- range(lay[,2])
  plot(
    g,
    layout = lay,
    rescale = FALSE, xlim = xr, ylim = yr,
    vertex.color = V(g)$color,
    vertex.frame.color = "grey40",
    edge.arrow.size = 0.007,
    vertex.size = 30,
    vertex.label = NA,
    edge.color = "grey80"
  )
  add_comm_hulls(lay, memb, border = "grey30", fill_alpha = 0.12, lwd = 2)
  
  legend(
    "topleft",
    title  = legend_title,
    legend = lpa_labels,
    pch    = 16,
    pt.cex = 1.2,
    cex    = 0.7,
    col    = cols[x_lvls],
    bty    = "n"
  )
  
  # ---------- TABLES (NA-DROPPED) ----------
  # use only vertices with non-missing attribute
  keep <- !is_na
  
  tab_counts <- table(
    community = V(g)$comm_id[keep],
    category  = x_fac[keep]
    # no useNA here -> NA completely excluded
  )
  
  # community size for this attribute = number of non-NA vertices per community
  comm_size <- rowSums(tab_counts)
  
  # row-wise percentages (only over non-NA counts)
  prop_tab <- prop.table(tab_counts, 1) * 100
  tabp     <- round(prop_tab, 1)
  tabdf    <- as.data.frame(tabp)
  
  df_wide <- tabdf %>%
    mutate(category = paste0(attr_name, "_", category)) %>%
    tidyr::pivot_wider(
      names_from  = category,
      values_from = Freq,
      values_fill = 0
    ) %>%
    arrange(community) %>%
    as.data.frame()
  
  # add community_size (non-NA for this attribute)
  df_wide$community_size <- as.integer(
    comm_size[match(df_wide$community, names(comm_size))]
  )
  
  # how many categories present in each community? (non-zero % columns)
  cols_cat <- grep(paste0("^", attr_name, "_"), names(df_wide))
  df_wide[[paste0("N_", attr_name, "_nonzero")]] <-
    rowSums(df_wide[, cols_cat] != 0, na.rm = TRUE)
  
  df_wide[[paste0(attr_name, "_prop")]] <-
    round(df_wide[[paste0("N_", attr_name, "_nonzero")]] / n_lvls, 2)
  
  openxlsx::write.xlsx(df_wide, outfile_xlsx, rowNames = TRUE)
  
  invisible(list(
    N_comm    = length(unique(V(g)$comm_id)),
    mean_prop = round(mean(df_wide[[paste0(attr_name, "_prop")]]), 2),
    df_wide   = df_wide
  ))
}


# ============================
# Apply to three networks - stress
# ============================
gorder(g1_u) # 186
sum(is.na(V(g1_u)$stress_LPA_mod1)) #  119

gorder(g2_u) # 72
sum(is.na(V(g2_u)$stress_LPA_mod1)) #  40

gorder(g3_u) # 162
sum(is.na(V(g3_u)$stress_LPA_mod1)) #  95
# g1_u with 10-category stress_LPA_mod1


##set up the correct colours

stress_LPA_order_levels<-c(3, 5, 9, 4, 11, 8, 2, 6, 10, 12, 12, 12)

LPA_colours<-c(palette.colors(palette = "Okabe-Ito"), "red", "black", "brown")

ordered_LPA_colours<-LPA_colours[stress_LPA_order_levels]

pdf(file="fig_6_network_stress_comms.pdf", width=10)#, units = "in", res = NA)

res1 <- plot_and_tab(
  g = g1_u,
  attr_name = "stress_LPA_mod1",
  palN <- ordered_LPA_colours, 
  legend_title = "Stress LPA for School year 1",
  outfile_xlsx = "Prop_per_community_LPAstress_g1.xlsx",
  lpa_labels <- c("Mod. all situs",
                  "Mod. courtyard social",
                  "Low exam only",
                  "Mod. exam, toilet & peer",
                  "Very high all situs",
                  "Low courtyard only",
                  "High all situs",
                  "Mod. exam only", 
                  "Low plus exams",
                  "Low exam,toilet,parent,PE")
)

dev.off()



res1$N_comm; res1$mean_prop   # quick check
# [1] 11
# [1] 0.52

# mean_prop goes from 0 to 1

# Larger values → more mixed/diverse communities in terms of stress profile.
# 
# Smaller values → more homogeneous communities (members mostly share the same stress_LPA_mod1 category).
# g2_u with LPA2

res2 <- plot_and_tab(
  g = g2_u,
  attr_name = "stress_LPA_mod1",
  palN <- ordered_LPA_colours,
  legend_title = "Stress LPA for School year 3",
  outfile_xlsx = "Prop_per_community_LPAstress_g2.xlsx",
  lpa_labels <- c("Mod. all situs",
                  "Mod. courtyard social",
                  "Low exam only",
                  "Mod. exam, toilet & peer",
                  "Very high all situs",
                  "Low courtyard only",
                  "High all situs",
                  "Mod. exam only", 
                  "Low plus exams",
                  "Low exam,toilet,parent,PE"
  )
  
)

res2$N_comm; res2$mean_prop 
# [1] 11
# [1] 0.36


# png(file="fig_6_network_stress_comms.png")

# g3_u with LPA1
res3 <- plot_and_tab(
  g = g3_u,
  attr_name = "stress_LPA_mod1",
  palN <- ordered_LPA_colours,#c("#007","#D55E00","#009E73","#CC79A7","darkgreen","red","grey","black","#56B4E9","#F0E442"),
  legend_title = "Stress LPA for School year 5",
  outfile_xlsx = "Prop_per_community_LPAstress_g3.xlsx",
  # lpa_labels <- c(
  #   "Reference: Moderate Stress",
  #   "Stress During Social Interactions",
  #   "Stress Related Academic Work",
  #   "Below-Moderate Stress Levels",
  #   "Frequently Stressed",
  #   "Stressed in the Court-yard",
  #   "Moderately Frequent Stress",
  #   "High Exam-Related Stress",
  #   "Low Stress Except During Exams",
  #   "Stress During Negative Interactions"
  # )
  
  lpa_labels <- c("Mod. all situs",
  "Mod. courtyard social",
  "Low exam only",
  "Mod. exam, toilet & peer",
  "Very high all situs",
  "Low courtyard only",
  "High all situs",
  "Mod. exam only", 
  "Low plus exams",
  "Low exam,toilet,parent,PE"
  )
  
)

# dev.off()

res3$N_comm; res3$mean_prop 
# [1] 13
# [1] 0.4



#######################################################################
#  new code for LPA 1 loneliness (3 categories)
#####################################################################

# ============================
# Apply to three networks
# ============================
gorder(g1_u) # 186
sum(is.na(V(g1_u)$loneliness_LPA_mod1)) #  119

gorder(g2_u) # 72
sum(is.na(V(g2_u)$loneliness_LPA_mod1)) #  40

gorder(g3_u) # 162
sum(is.na(V(g3_u)$loneliness_LPA_mod1)) #  95
# g1_u with 10-category stress_LPA_mod1


loneliness_LPA_order_levels<-c(3, 2, 11, 5, 9, 4, 8, 6, 10, 12, 12, 12)

ordered_LPA_colours<-LPA_colours[loneliness_LPA_order_levels]

pdf(file="fig_7_network_loneliness_comms.pdf", width=10)#, units = "in", res = NA)

res1l <- plot_and_tab(
  g = g1_u,
  attr_name = "loneliness_LPA_mod1",
  palN <- ordered_LPA_colours,
  legend_title = "Loneliness LPA for School year 1",
  outfile_xlsx = "Prop_per_community_LPAloneliness_g1.xlsx",
  # lpa_labels <- c(
  #   "Often Lonely",
  #   "Rarely Lonely",
  #   "Lonely in Academic contexts"
  # )
  lpa_labels <- c("Mod. loneliness",
  "Never lonely",
  "Exam & subject"
  )
)
res1l$N_comm; res1l$mean_prop   # quick check
# [1] 11
# [1] 0.77

dev.off()

# mean_prop goes from 0 to 1

# Larger values → more mixed/diverse communities in terms of stress profile.
# 
# Smaller values → more homogeneous communities (members mostly share the same LPA_mod1 category).
# g2_u with LPA2
res2l <- plot_and_tab(
  g = g2_u,
  attr_name = "loneliness_LPA_mod1",
  palN <- c("#007","#D55E00","red"),
  legend_title = "Loneliness LPA for School year 3",
  outfile_xlsx = "Prop_per_community_LPAloneliness_g2.xlsx",
  lpa_labels <- c(
    "Often Lonely",
    "Rarely Lonely",
    "Lonely in Academic contexts"
  )
)
res2l$N_comm; res2l$mean_prop 
# [1] 11
# [1] 0.63

# g3_u with LPA1
res3l <- plot_and_tab(
  g = g3_u,
  attr_name = "loneliness_LPA_mod1",
  palN <- c("#007","#D55E00","red"),
  legend_title = "Loneliness LPA for School year 5",
  outfile_xlsx = "Prop_per_community_LPAloneliness_g3.xlsx",
  lpa_labels <- c(
    "Often Lonely",
    "Rarely Lonely",
    "Lonely in Academic contexts"
  )
)

res3l$N_comm; res3l$mean_prop 
# [1] 13
# [1] 0.61


# Interpretation of table output

# N_stress_LPA_mod1_nonzero - this column is a count of unique categories present in each community.
# 
#  What it means:
#   The number of distinct stress_LPA_mod1 categories actually present in that community.
# 
# The function builds a table of percentages of each category per community (10 categories total in our case).
# 
# Then it counts how many of those 10 categories have nonzero values — i.e., appear at least once.

# stress_LPA_mod1_prop
# 
#  What it means:
#   The proportion of all possible categories (out of 10) that are represented in the community.
# 
# It’s computed as:
#   
#   stress_LPA_mod1_prop = N_stress_LPA_mod1_nonzero / total_number_of_categories
# 
# 
# Since we have 10 possible categories:
#   
#   A value of 1.00 = all 10 categories present (maximum diversity).
# 
# A value of 0.50 = only half (5 of 10) categories represented.

# A value of 0.10 = only one category present (complete homogeneity).


#####################################################################################

##run multilevel models with the communities too

##first we need to find the community membership for each individual

all_comms_df<-findat_model %>% dplyr::select(id_1, lo_uniqueID_2)

##now select the socits IDs and stress data from the big dataframe

stress_df_wide<-df3 %>% dplyr::select(socits_ID, grep("stress.s", names(df3)))

names(all_comms_df)<-c("socits_ID", "community")

stress_comms_df_wide<-merge(stress_df_wide, all_comms_df)

stress_comms_df<-stress_comms_df_wide %>% gather(key="situation", value="stress", -c(socits_ID, community))

stress_comms_df$situation<-NULL

############################

##now run our multilevel models

level_2_mod<-"stress~1+(1|socits_ID)"

M2 <-lmer(level_2_mod, # 
          data   = stress_comms_df,
          REML   = TRUE,
          control = lmerControl(optimizer ="Nelder_Mead")
)  

summary(M2)
icc(M2)

##

level_3_mod<-"stress~1+(1|socits_ID)+(1|community)"

M3 <-lmer(level_3_mod, # 
          data   = stress_comms_df,
          REML   = TRUE,
          control = lmerControl(optimizer ="Nelder_Mead")
)  

summary(M3)
icc(M3)

AIC(M2, M3)


