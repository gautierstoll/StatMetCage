setwd("~/Git/StatMetCage")
library(tcltk)
library(tidyverse)
library(StatMetCage)
library(foreach)
library(doParallel)
source("R/RawMetaboData.R")
source("R/AnalysisMetaboData.R")
source("R/ResDailyMeanStatMetabo.R")
library(MKmisc)
library(nlme)

nbcore <- parallel::detectCores()
# manual_remove <- c(29, 30)
# manual_remove <- c(61, 62)

# load tables #####
FileList <- tk_choose.files()
# FileList <- c(
#   "~/Desktop/test/Round123/26082026.csv",
#   "~/Desktop/test/Round123/07042026.csv",
#   "~/Desktop/test/Round123/20042026.csv",
#   "~/Desktop/test/Round123/19032026.csv",
#   "~/Desktop/test/Round123/19082026.csv",
#   "~/Desktop/test/Round123/06052025.csv",
#   "~/Desktop/test/Round123/22042025.csv",
#   "~/Desktop/test/Round123/13052025.csv",
#   "~/Desktop/test/Round123/29042025.csv",
#   "~/Desktop/test/Round123/11032026.csv"
# )
# Injections ####
# inj_time <- list(dmy_hm("27-10-2025 17:40"),dmy_hm("27-10-2025 17:40"),dmy_hm("27-10-2025 17:40"),dmy_hm("27-10-2025 17:46"),
#                  dmy_hm("27-10-2025 17:47"),dmy_hm("27-10-2025 17:47"),dmy_hm("27-10-2025 17:47"),dmy_hm("27-10-2025 17:47"),
#                  dmy_hm("31-10-2025 17:55"),dmy_hm("31-10-2025 17:55"),dmy_hm("31-10-2025 17:55"),dmy_hm("31-10-2025 17:50"),
#                  dmy_hm("31-10-2025 18:00"),dmy_hm("31-10-2025 18:00"),dmy_hm("31-10-2025 18:00"),dmy_hm("31-10-2025 17:52"),
#                  dmy_hm("02-11-2025 17:45"),dmy_hm("02-11-2025 17:45"),dmy_hm("02-11-2025 17:45"),dmy_hm("02-11-2025 17:52"),
#                  dmy_hm("02-11-2025 17:54"),dmy_hm("02-11-2025 17:54"),dmy_hm("02-11-2025 17:54"),dmy_hm("02-11-2025 17:53"),
#                  dmy_hm("04-11-2025 17:48"),dmy_hm("04-11-2025 17:48"),dmy_hm("04-11-2025 17:48"),dmy_hm("04-11-2025 17:45"),
#                  dmy_hm("04-11-2025 17:52"),dmy_hm("04-11-2025 17:52"),dmy_hm("04-11-2025 17:52"),dmy_hm("04-11-2025 17:47"))

# inj_time <- list(dmy_hm("18-10-2025 18:38"),dmy_hm("18-10-2025 18:38"),dmy_hm("18-10-2025 18:38"),dmy_hm("18-10-2025 18:44"),
#                  dmy_hm("18-10-2025 18:46"),dmy_hm("18-10-2025 18:46"),dmy_hm("18-10-2025 18:46"),dmy_hm("18-10-2025 18:45"),
#                  dmy_hm("21-10-2025 17:55"),dmy_hm("21-10-2025 17:55"),dmy_hm("21-10-2025 17:55"),dmy_hm("21-10-2025 18:02"),
#                  dmy_hm("21-10-2025 18:05"),dmy_hm("21-10-2025 18:05"),dmy_hm("21-10-2025 18:05"),dmy_hm("21-10-2025 18:04"),
#                  dmy_hm("23-10-2025 18:00"),dmy_hm("23-10-2025 18:00"),dmy_hm("23-10-2025 18:00"),dmy_hm("23-10-2025 18:05"),
#                  dmy_hm("23-10-2025 18:08"),dmy_hm("23-10-2025 18:08"),dmy_hm("23-10-2025 18:08"),dmy_hm("23-10-2025 18:07"),
#                  dmy_hm("25-10-2025 18:00"),dmy_hm("25-10-2025 18:00"),dmy_hm("25-10-2025 18:00"),dmy_hm("25-10-2025 18:05"),
#                  dmy_hm("25-10-2025 18:07"),dmy_hm("25-10-2025 18:07"),dmy_hm("25-10-2025 18:07"),dmy_hm("25-10-2025 18:06"))
# 
# names(inj_time) <- as.character(seq(1,length(inj_time)))
#####
Folder <- paste0(str_split(FileList[1], "/")[[1]][1:length(str_split(FileList[1], "/")[[1]])-1],collapse = "/")
Folder_res <- paste0(Folder,"/Results_", format(now(), format = c("%Y-%m-%d_%H:%M:%S")))
dir.create(Folder_res)
setwd(Folder_res)

RawMetaboData <- sapply(FileList, function(File){
  tmp <- new("RawMetaboData",fileName = File,sepCSV = ";")
  tmp@data <- tmp@data[which(tmp@data$RER != "-"),]
  return(tmp)
})

# Combine tables #####
# RawMetaFull <- new("RawMetaboData") #Empty file generation on RawMetaboData format
RawMetaFull <- new("RawMetaboData")
RawMetaFull@header <- do.call("rbind", lapply(RawMetaboData, function(data) data@header))
RawMetaFull@data <- do.call("rbind", lapply(RawMetaboData, function(data) data@data))

# ## Filter raw cage ####
# RawMetaFull@header <- RawMetaFull@header %>% filter(!(OriginFile == "20042026.csv" & Box %in% c(5,6)))
# RawMetaFull@data <- RawMetaFull@data %>% filter(!(OriginFile == "20042026.csv" & Box %in% c(5,6)))

## Combine annotation
if (any(duplicated(RawMetaFull@header$`Animal No.`))){
  RawMetaFull@header <- RawMetaFull@header %>% mutate(Animal_old = `Animal No.`, `Animal No.` = row_number())
  RawMetaFull@data <- RawMetaFull@data %>% merge(x = RawMetaFull@header,
                                                 by.y = c("OriginPath", "OriginFile", "Box", "Animal No."),
                                                 by.x = c("OriginPath", "OriginFile", "Box", "Animal_old"))
  # RawMetaFull@data <- RawMetaFull@data %>% mutate(Animal_old = `Animal No.`, `Animal No.` = as.factor(paste(OriginDate, `Animal No.`)))
  # levels(RawMetaFull@data$`Animal No.`) <- seq(1:length(levels(RawMetaFull@data$`Animal No.`)))
}



RawMetaFull@data = RawMetaFull@data %>%
  mutate_at(vars(!contains("Date") & !contains("Time") & !starts_with("Origin") & !starts_with("Text")), function(x) as.numeric(gsub(",",".",x)))
RawMetaFull@data <- RawMetaFull@data %>%
  group_by(`Animal No.`) %>%
  mutate(deltaDrink = if("Drink" %in% names(.)){Drink - lag(Drink)}) %>%
  mutate(deltaFeed = if("Feed" %in% names(.)) {Feed - lag(Feed)})

## extract annotation table from tables
colnames(RawMetaFull@header) <- c("Box","Animal","Weight","Treat","Text2","Text3", "Date", "Time", "OriginPath","OriginFile","Animal_old")
AnnotFull = RawMetaFull@header


## Define fields of interest
# FieldsOfInterest = names(RawMetaFull@data)[c(14,17,20,21,40,41,24:39)]
# FieldsOfInterest <- c("Date","Time",FieldsOfInterest,"deltaFeed","deltaDrink")
FieldsOfInterest <- c("Date","Time","VO2(1)","VCO2(1)", "RER", "H(1)", "Drink", "Feed", "XT+YT", "XT", "XA", "XF", "YT", "YA", "YF", "CenT", "CenA",   
                      "CenF", "PerT", "PerA", "PerF", "DistK", "DistD", "Speed","deltaFeed","deltaDrink")

## Instanciate an analysis object
AnalysisFull = new("AnalysisMetaboData",rawData = RawMetaFull,
                   obs = FieldsOfInterest,annotation = AnnotFull,
                   annotGroups = c("Treat"),actSwitchHour = 7)

AnalysisFull@data <- AnalysisFull@data %>% mutate(UTC = dmy_hm(paste(Date, Time))) 
# if(!is.null(inj_time)) {AnalysisFull@data <- AnalysisFull@data %>% mutate(UTC_rel = difftime(UTC, inj_time[`Animal No.`][[1]])/dminutes(x=5))}

time <- data.frame(AnalysisFull@data$MyTime, AnalysisFull@data$RelDay)
print("Full Analysis")

# metaboRawPlot2(AnalysisFull, observation = "Feed", group = "Treat",label = "Animal No.", Time_scale = "UTC_rel")
# metaboRawPlot2(AnalysisFull, observation = "Feed", group = "Treat",label = "Animal No.", Time_scale = "RelDay")
# try(metaboRawPlot2(AnalysisFull, observation = "Feed", group = "Treat",label = "Animal No.", Time_scale = "UTC_rel"))
AnalysisFull_filter <- AnalysisFull

# automatic filter 
mice_rm <- AnalysisFull_filter@data %>% ungroup() %>% summarize(Feed = max(Feed), .by = c(`Animal No.`, Treat))
mice_rm <- subset(mice_rm, mice_rm$Feed < min((mice_rm %>% filter(Treat == "ct"))$Feed))$`Animal No.`

if(exists("manual_remove") && length(manual_remove) !=0){mice_rm <- c(mice_rm, manual_remove)}

time_lim <- AnalysisFull@data %>%
  ungroup() %>%
  select(`Animal No.`, RelDay) %>%
  summarise(time = max(RelDay, na.rm = TRUE), .by = `Animal No.`) %>% select(time) %>% min()

# filtered plot
AnalysisFull_filter@data <- AnalysisFull_filter@data %>% filter(RelDay <= time_lim & RelDay >= 5)
AnalysisFull_filter@data <- subset(AnalysisFull_filter@data, subset = !(`Animal No.` %in% mice_rm))
# metaboRawPlot2(AnalysisFull_filter, observation = "Feed", group = "Treat",label = "Animal No.", Time_scale = "RelDay")
# try(metaboRawPlot2(AnalysisFull_filter, observation = "Feed", group = "Treat",label = "Animal No.", Time_scale = "UTC_rel"))

# ACP.data <- AnalysisFull_filter@data %>% pivot_wider(names_from = RelDay, values_from = FieldsOfInterest)

# cl <- makeCluster(24)
# registerDoParallel(cl)


# Run scripts in parallel
result <- foreach(Field = FieldsOfInterest[-c(1,2)], .packages = c('tidyverse', 'directlabels', 'rstatix', 'ggpubr')) %do% {
  print(Field)
  
  try(tmp1 <- metaboRawPlot2(AnalysisFull_filter, observation = Field, group = "Treat",label = "Animal No.", Time_scale = "RelDay"))
  # try(tmp2 <- metaboRawPlot2(AnalysisFull_filter, observation = Field, group = "Treat",label = "Animal No.", Time_scale = "UTC_rel"))
  
  
  tmpResDaily = new("ResDailyMeanStatMetabo",anMetData = AnalysisFull_filter,observation = Field,
                    group = "Treat",hourWin = c(19,7),timWind=c(0,0.5),control = "ct",
                    cumul = ifelse((Field == "Feed") | (Field == "Drink"), TRUE,FALSE))
  
  AUC_summary <- AnalysisFull_filter@data %>% ungroup() %>%
    summarize(AUC = DescTools::AUC(RelDay, get(Field), na.rm = TRUE), .by = c(`Animal No.`, Treat))
  
  gg <- ggplot(AUC_summary, aes(x = Treat,  y= AUC, colour =  Treat))+
    geom_boxplot(outliers = FALSE)+
    geom_point()+
    ggtitle(Field)+
    theme_bw()
  
  print(gg)
  
  AUC_summary <- AnalysisFull_filter@data %>% ungroup() %>%
    summarize(AUC = DescTools::AUC(RelDay, get(Field), na.rm = TRUE), .by = c(`Animal No.`, Treat)) %>%
    rstatix::dunn_test(AUC ~ Treat, p.adjust.method = "fdr")

  sink("AUC_results.txt", append = TRUE )
  print(Field)
  print(AUC_summary)
  sink()
  
  # test <- AnalysisFull_filter@data
  # names(test)[1] <- "Animal"
  # test %>% mutate_at(c("Animal"), factor)

  # mod1 <- lm(Feed ~ RelDay * Animal, data = test, subset = Treat == "ct")
  # mod2 <- lm(Feed ~ RelDay * Animal, data = test, subset = Treat == "dia")
  # mod3 <- lm(Feed ~ RelDay * Animal, data = test, subset = Treat == "r07")
  # 
  # test %>% 
  #   modelr::gather_residuals(Control = mod1, dia = mod2, r07 = mod3) %>% 
  #   ggplot(aes(RelDay, resid, colour = model)) +
  #   geom_line(alpha = 0.50)
  # 
  # anova(lme_summary, lme_summary2)
  # summary(lme_summary)
  
  AUC_matrix <- AnalysisFull_filter@data %>% select("Animal","RelDay",Field) %>%
    pivot_wider(names_from = RelDay, values_from = Field)

  AUC_test <- statmod::compareGrowthCurves(as.factor((AnalysisFull_filter@data %>% aggregate(as.formula("Treat ~ `Animal No.`"), unique))$"Treat"),
                                           AUC_matrix[,-c(1,2)], nsim = 50)


  sink("GrowthCurveCompare.txt", append = TRUE)
  print(Field)
  print(AUC_test)
  sink()
  
  # print(AUC_test)
  # AUC_value <- gridExtra::grid.table(AUC_test)
  AUC_value <- insight::export_table(AUC_test)
  
  tmp2 <- metaboDailyPlot2(x = tmpResDaily, mainTitle = paste(Field, "Complet"))
  
  tmp3_test <- tmpResDaily@lmeRes2$data %>% summarize(meanObs = mean(meanObs), .by = c(Group,Animal)) %>% filter(!is.na(meanObs)) %>% tukey_hsd(meanObs ~ Group) %>% add_y_position
  tmp3 <- ggplot(tmpResDaily@lmeRes2$data %>% summarize(meanObs = mean(meanObs), .by = c(Group,Animal)), aes(x = Group, y = meanObs, color = Group))+
    geom_boxplot(outliers = FALSE)+
    geom_point(position = position_jitterdodge())+
    # facet_wrap(~ RelDay) +
    stat_compare_means(method = "kruskal", label.y.npc = 0.9) +
    stat_pvalue_manual(tmp3_test) +
    theme_bw() +
    ggtitle(paste(Field, "mean by mouse"))
  
  
  # metaboDailyPlot(tmpResDaily,mainTitle = paste(Field," night",
  #                                               "\npval_d=",format(summary(tmpResDaily@lmeRes)$tTable[2,5],digit=2),
  #                                               ", pval_r=",format(summary(tmpResDaily@lmeRes)$tTable[3,5],digit=2)))
  
  # tmp <- tmpResDaily
  # tmp@rawdata <- tmp@rawdata %>% filter(Sun == "night")
  # tmp3 <- metaboDailyPlot2(x = tmp, mainTitle = paste(Field, "night"))
  # 
  # 
  # tmp <- tmpResDaily
  # tmp@rawdata <- tmp@rawdata %>% filter(Sun == "day")
  # tmp4 <- metaboDailyPlot2(x = tmp, mainTitle = paste(Field, "day"))
  
  return(list(tmp1, tmp2, tmp3))
}

# Cleanup
# stopCluster(cl)
# registerDoSEQ()  # Reset to sequential mode


pdf(file=paste0(today(), "_", "ResFull_all_split","_filter_test",".pdf"), width = 12, height = 12)
print(result)
dev.off()









