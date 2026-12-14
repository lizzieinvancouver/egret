# Started Feb 9 by Deirdre 

# Aim of this code is to prep the egret data for running in the USDA model
# amended on Dec 14, 2026 to apply a ambient treatment of 25/20 day/night germination temperature regime  to studies with NA; see git issue #120 for details
# rm(list=ls()) 
# options(stringsAsFactors = FALSE)
# 
# if(length(grep("deirdre", getwd()) > 0)) {
#   setwd("~/Documents/github/egret/analyses")
# } else if(length(grep("lizzie", getwd()) > 0)) {
#   setwd("/Users/lizzie/Documents/git/projects/egret/analyses")
# } else if(length(grep("Xiaomao", getwd()) > 0)) {
#   setwd("C:/PhD/Project/egret/analyses")
# } else if(length(grep("Ken", getwd())) > 0){
#   setwd("/Users/Ken Michiko Samson/Documents/Temporal Ecology Lab/egret/analyses")
# } else if(length(grep("christophe_rouleau-desrochers", getwd())) > 0){
#   setwd("/Users/christophe_rouleau-desrochers/github/egret/analyses")
# } else if(length(grep("victor", getwd())) > 0){
#   setwd('~/projects/egret/analyses')
# } 

# packages
require(dplyr)

# cleaning egret data---will use the same decision rules as used to the abundant 0's model:
egret <- TRUE
if(egret){
source('studyDesign/decisionRules_abundant0s.R')
# Process data 
# (1) - removing rows where we do not have any info on forcing) 
modeld <- newd[!is.na(newd$germDuration) & !is.na(newd$germTempGen) & newd$germDuration != 'unknown' & newd$germTempGen != "ambient",] 
# (2) - separating warm and cold strat. durations
modeld$warmStratDur <- as.numeric(sapply(1:nrow(modeld), function(i){
  seq <-  unlist(stringr::str_split(modeld$stratSequence_condensed[i], ' then '))
  temp <-  unlist(stringr::str_split(modeld$stratDur_condensed[i], ' then '))
  id <- which(seq == 'warm')
  return(ifelse(is.null(id), NA, temp[id]))
}))
modeld$coldStratDur <- as.numeric(sapply(1:nrow(modeld), function(i){
  seq <-  unlist(stringr::str_split(modeld$stratSequence_condensed[i], ' then '))
  temp <-  unlist(stringr::str_split(modeld$stratDur_condensed[i], ' then '))
  id <- which(seq == 'cold')
  return(ifelse(is.null(id), NA, temp[id]))
}))
# (3) - assuming NA strat. mean 0
modeld$warmStratDur <- ifelse(is.na(modeld$warmStratDur), 0, modeld$warmStratDur)
modeld$coldStratDur <- ifelse(is.na(modeld$coldStratDur), 0, modeld$coldStratDur)
# (4) - removing species not present in the phylo tree
modeld$genusspecies <- sapply(modeld$genusspecies, function(i) stringr::str_split_i(i, ' ', 1))
# test <- modeld[!(modeld$genusspecies %in% phylo$tip.label), ]
# unique(test$genusspecies) # check only Gymno!
# modeld <- modeld[(modeld$genusspecies %in% phylo$tip.label), ]
# (4) - transform response to proportion and germ. covariates to numeric
modeld$responseValueNum <- as.numeric(modeld$responseValueNum)/100
modeld$germDuration <- as.numeric(modeld$germDuration)
modeld$germTempGen <- as.numeric(modeld$germTempGen)
# temporary - need to check whether odd values (>>> scrapping uncertainty) have been corrected
# modeld[modeld$responseValueNum < 1.05,] # not needed anymore!
# (5) - transform values a bit above or below 0 (due to scrapping uncertainty)
modeld$responseValueNum <- ifelse(modeld$responseValueNum > 1, 1, modeld$responseValueNum)
modeld$responseValueNum <- ifelse(modeld$responseValueNum < 0, 0, modeld$responseValueNum)
modeld$germDuration <- ifelse(modeld$germDuration < 0, 0, modeld$germDuration)
modeld <- subset(modeld, !is.na(chillDuration))
modeld <- subset(modeld, !is.na(germTempGen))

# mdlEgret <- modeld[, c('datasetID', 'study', 'genusspecies', 'responseValueNum', 'coldStratDur', 'germTempGen',"germDuration")]

modeld$keep <- paste(modeld$datasetID, modeld$study, modeld$genusspecies, 
                     modeld$coldStatDur, modeld$chillTemp, modeld$chillDuration, modeld$germTemp,
                     modeld$germPhotoperiod, modeld$scarifTypeSpe, modeld$provLatLonAlt,
                     sep = "_")

noPts <- aggregate(modeld[c("germDuration")], modeld[c("keep")], FUN = function(x)length(unique(x)))
noPts$germDuration <- as.numeric(noPts$germDuration)
timeSeries <- subset(noPts, germDuration > 1)

trtVar <- sort(unique(timeSeries$keep))
singlePerG <- vector()
for(i in 1:length(trtVar)){
  temp <- subset(modeld, keep == trtVar[i])
  singlePerG <- rbind(singlePerG,temp[which(temp$germDuration == max(temp$germDuration)),])
}
singlePerG

onePt <- modeld[!modeld$keep %in% trtVar, ]

egretData <- rbind(onePt, singlePerG)

egretData <- egretData[, c("datasetID", "genusspecies", "coldStratDur","chillTemp","responseVar",  "responseValueNum","germTempGen", "germTempDay","germTempNight")]

colnames(egretData)[colnames(egretData) == "genusspecies"] <- "latbi"
colnames(egretData)[colnames(egretData) == "responseVar"] <- "responseVarClean"
colnames(egretData)[colnames(egretData) == "responseValueNum"] <- "responseValue"
colnames(egretData)[colnames(egretData) == "coldStratDur"] <- "chillDuration"
}

egretData$chillTemp[which(is.na(egretData$chillTemp))] <- "4"
egretData$germTempNight[which(is.na(egretData$germTempNight))] <- "20"
egretData$germTempDay[which(is.na(egretData$germTempDay))] <- "25"
egretData$germTempGen[which(egretData$germTempNight == "20" & egretData$germTempDay == "25")] <- "21.66"

#####################################################
# Prep the usda data using the same cleaning rules 
d <- read.csv("output/usdaGerminationCleaned.csv")

d$datasetID <- paste(d$pdf_page_number, d$pdf_table_number, sep = "_")


# we want data on: chilling, germ temps, light

keep <- c("datasetID", "latbi", "cold_stratification_temp_C", "cold_stratification_days", "dailyl_light_hours", "photoperiodCor",
          "day_temp_celsius", "night_temp_celsius", "temp_unspecified_time_of_day_celsius", "test_duration_in_days",
          "pretreatmentChill", "chillTempMax","chillTempMin","pretreatmentChillDuration", "responseType", "responseVarClean", "responseValue")

min <- c("datasetID", "latbi", "photoperiodCor","chillDurationMin", "chillTempMin" , "responseType", "responseVarClean", "responseValueMin", "tempDayMin", "tempNightMin","unspecTempMin")

dMin <- d[,min]
dMin <- dMin[complete.cases(dMin$responseValueMin),]
dMin$minMax <- "min"
names(dMin) <- c("datasetID" ,"latbi","photoperiodCor","chillDuration", "chillTemp", "responseType", "responseVarClean", "responseValue", "tempDay", "tempNight", "unspecTemp","minMax")   

max <- c("datasetID", "latbi", "photoperiodCor","chillDurationMax", "chillTempMax" , "responseType", "responseVarClean", "responseValueMax", "tempDayMax", "tempNightMax","unspecTempMax")

dMax <- d[,max]
dMax <- dMax[complete.cases(dMax$responseValueMax),]
dMax$minMax <- "max"
names(dMax) <- c("datasetID" ,"latbi","photoperiodCor","chillDuration", "chillTemp", "responseType", "responseVarClean", "responseValue", "tempDay", "tempNight", "unspecTemp","minMax")   

dMaxMin <- rbind(dMax, dMin)

dMaxMin$tempDay[which(is.na(dMaxMin$tempDay))] <- dMaxMin$unspecTemp[is.na(dMaxMin$tempDay)]
dMaxMin$tempDay[which(dMaxMin$tempDay == "20 and 10 then 20")] <- 16.67
dMaxMin$tempDay[which(dMaxMin$tempDay == "10 then 25")] <- 17.5
dMaxMin$tempDay[which(dMaxMin$tempDay == "10 then 20")] <- 15
dMaxMin$tempDay[which(dMaxMin$tempDay == "20 then 30")] <- 25
dMaxMin$tempDay[which(dMaxMin$tempDay == "5 then 15")] <- 10

dMaxMin$tempDay <- as.numeric(dMaxMin$tempDay)
# The weighted average is the sum of tempDay and tempNight multiplied by their corresponding ratio of day or night hours out of 24
dMaxMin$germTempGen <- NA
for(i in 1:nrow(d)){
  if(!is.na(dMaxMin$tempDay[i]) && !is.na(dMaxMin$tempNight[i])){
    dMaxMin$germTempGen[i] <- (dMaxMin$tempDay[i]*12)/24+(dMaxMin$tempNight[i]*12/24)
  }
  }
# Now what about the columns in which there's constant temperature and therefore only values in tempDay and not in tempNight?
# We can do regular mean average in these ones then
for(i in 1:nrow(dMaxMin)){
  
  if(is.na(dMaxMin$tempNight[i] && !is.na(dMaxMin$tempDay[i]))){
    dMaxMin$germTempGen[i] <- (dMaxMin$tempDay[i])
  }
}

# These for loops might assume that darkness treatments where photoperiod is 0 will always be cool, but this is not true, because sometimes seeds incubated in darkness 
# were still exposed to alternating temperatures

# dMaxMin <- dMaxMin[complete.cases(c(dMaxMin$chillDuration)),] 

# percent germination:
dPer <- subset(dMaxMin, responseVarClean == "percent.germ")

usdaData <- dPer[, c("datasetID", "latbi", "chillDuration", "chillTemp","responseVarClean",  "responseValue","germTempGen","tempDay","tempNight")]

length(unique(usdaData$latbi)) # if keep data with NA for chill duration and germTempGen---362 spp in usda

#Take only the max value for rows with same chilling and forcing, keep the ones with only one value
usdaData <- usdaData %>%
  dplyr::group_by(datasetID, latbi,responseVarClean, chillDuration, germTempGen) %>%
  dplyr::filter(
    n_distinct(responseValue) == 1 | 
      responseValue == max(responseValue, na.rm = TRUE)
  ) %>%
  ungroup()

usdaData$latbi[which(usdaData$latbi == "Aronia_x prunifolia")] <-"Aronia_x_prunifolia"

usdaData$responseValue <- usdaData$responseValue/100

# defining ambient/unspecified germination temperatures as 25 day and 20 night; 4 degrees default for chilling
usdaData$chillTemp[which(is.na(usdaData$chillTemp))] <- "4"
usdaData$tempNight[which(is.na(usdaData$tempNight))] <- "20"
usdaData$tempDay[which(is.na(usdaData$tempDay))] <- "25"
usdaData$germTempGen[which(usdaData$tempNight == "20" & usdaData$tempDay == "25")] <- "21.66"

colnames(usdaData)[colnames(usdaData) == "tempDay"] <- "germTempDay"
colnames(usdaData)[colnames(usdaData) == "tempNight"] <- "germTempNight"

## merge

d <- rbind(usdaData, egretData)
head(d)


write.csv(d,"output/egretUSDA.csv", row.names = FALSE)

#length(unique(d$latbi)) #568 spp if left incomplete


# what is the average day/night temp:
# e <- read.csv("output/egretclean.csv")
# 
# subby <- e[,c("latbi","datasetIDstudy","provLatLon","chillTemp", "chillDuration","chillTempUnc", "chillTempCycle",
#               "chillLightCycle","germTempGen","germTemp", "germDuration", "germTempClass", "germTempDay","germTempNight",
#               "germPhotoperiod", "germPhotoperiodDay","germPhotoperiodNight", "scarifTypeGen","scarifTypeSpe","chemicalCor","storageType",         
#               "storageDetails","storageTemp","storageDuration")]
# 
# subby <- subby[complete.cases(subby[, c("germTempDay","germTempNight")]),]
# 
# subby$label <- paste(subby$latbi, subby$datasetIDstudy, subby$provLatLon, subby$chillTemp, subby$chillDuration, subby$chillTempUnc, subby$chillTempCycle, 
# subby$chillLightCycle, subby$germTempGen, subby$germTemp, subby$germDuration, subby$germTempClass, subby$germPhotoperiod, subby$germPhotoperiodDay, 
# subby$germPhotoperiodNight, subby$scarifTypeGen, subby$scarifTypeSpe, subby$chemicalCor, subby$storageType, subby$storageDetails, subby$storageTemp, subby$storageDuration)
# 
# egretAvgDay <- aggregate(subby[c("germTempDay","germTempNight")], 
#                         subby[c("label")], FUN = mean)
# 
# mean(egretAvgDay$germTempDay) #22.5951
# mean(egretAvgDay$germTempNight, na.rm = T) #15.95634
# 
# hist(egretAvgDay$germTempDay)
# 
# get_modes <- function(x) {
#   ux <- unique(x)
#   tab <- tabulate(match(x, ux))
#   ux[tab == max(tab)]
# }
# 
# get_modes(egretAvgDay$germTempDay) # 30
# get_modes(egretAvgDay$germTempNight) # 20
# 
# ### USDA
# 
#  d <- read.csv("output/usdaGerminationCleaned.csv")
# 
# subby <- d[,c("latbi","pregermination_treatment_time_minutes", "pregermination_treatment_hot_water_soak_C", "pretreatment",
#               "cold_stratification_temp_C", "warm_stratification_days", "cold_stratification_days",
#               "dailyl_light_hours", "day_temp_celsius", "night_temp_celsius","temp_unspecified_time_of_day_celsius","test_duration_in_days",
#               "tempDayAvg","tempNightAvg")]
# 
# subby <- subby[complete.cases(subby[, c("tempDayAvg", "tempNightAvg")]),]
# 
# subby$label <- paste(subby$latbi, subby$pregermination_treatment_time_minutes, subby$pregermination_treatment_hot_water_soak_C, subby$pretreatment, 
#                       subby$cold_stratification_temp_C, subby$warm_stratification_days, subby$cold_stratification_days, subby$dailyl_light_hours, 
#                       subby$day_temp_celsius, subby$night_temp_celsius, subby$temp_unspecified_time_of_day_celsius, subby$test_duration_in_days)
# 
# usdaAvgDay <- aggregate(subby[c("tempDayAvg","tempNightAvg")], 
#                         subby[c("label")], FUN = mean)
# 
# mean(usdaAvgDay$tempDayAvg) #25.03533
# mean(usdaAvgDay$tempNightAvg, na.rm = T) #17.90043
# 
# get_modes(usdaAvgDay$tempDayAvg) # 30
# get_modes(usdaAvgDay$tempNightAvg) # 20
