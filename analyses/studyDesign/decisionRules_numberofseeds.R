# Started Feb 10, 2025 - last updated March 2026
# Aim: selecting some treatments/experiments to include in the model, following various decision rules
# by Victor

rm(list=ls()) 

if(length(grep("deirdre", getwd()) > 0)) {
  setwd("~/Documents/github/egret/analyses")
} else if(length(grep("lizzie", getwd()) > 0)) {
  setwd("/Users/lizzie/Documents/git/projects/egret/analyses")
} else if(length(grep("sapph", getwd()) > 0)) {
  setwd("/Users/sapph/Documents/ubc things/work/egret/analyses")
} else if(length(grep("danielbuonaiuto", getwd()) > 0)) {
  setwd("/Users/danielbuonaiuto/Documents/git/egret/analyses")
} else if(length(grep("Xiaomao", getwd()) > 0)) {
  setwd("C:/PhD/Project/egret/analyses")
} else if(length(grep("britanywuuu", getwd()) > 0)) {
  setwd("/Documents/ubc/year5/TemporalEcologyLab/egret/analyses")
} else if(length(grep("Ken", getwd())) > 0){
  setwd("/Users/Ken Michiko Samson/Documents/Temporal Ecology Lab/egret/analyses")
} else if(length(grep("christophe_rouleau-desrochers", getwd())) > 0){
  setwd("/Users/christophe_rouleau-desrochers/Documents/github/egret/analyses")
} else if(length(grep("victor", getwd())) > 0){
  setwd('~/projects/egret/analyses')
} 

# 0. Get the cleaned data
source('cleaning/cleanAll.R')
originald <- d

# forbes09: chill.duration missing for one row? TO MOVE SOMEWHERE
specific_cases <- d$datasetID %in% "forbes09" & d$figure %in% "Table 3" & d$chillTemp %in% "5" & is.na(d$chillDuration)
d$chillDuration[specific_cases] <- "21"

# tylkowski91: I don't know WTF happened in the cleaning
specific_cases <- d$datasetID %in% "tylkowski91" & d$study %in% "exp1" & d$treatment %in% "thermal stratification (cold phase)"
d$chillTemp[specific_cases] <- paste(d$chillTemp[specific_cases], "then 3")
d$chillDuration[specific_cases] <- paste(d$chillDuration[specific_cases], "then", d$chill.duration[specific_cases])
d$chillTempCycle[specific_cases] <- "24 and 24 then NA"
d$germDuration[specific_cases] <- "0"

specific_cases <- d$datasetID %in% "tylkowski91" & d$study %in% "exp1" & d$germTemp %in% "15/3" &
  !(d$treatment %in% "thermal stratification (cold phase)") & d$responseVar %in% "percent.germ"
# d$responseValueNum[specific_cases & d$chillTemp %in% "15 and 25 then 3" & d$chillDuration %in% "126 then 126"] <- 69.3
d$responseValueNum[specific_cases & d$chillTemp %in% "15 and 25 then 3" & d$chillDuration %in% "126 then 168"] <- 69.3
d$responseValueNum[specific_cases & d$chillTemp %in% "15 and 25 then 3" & d$chillDuration %in% "168 then 126"] <- 58.7
d$responseValueNum[specific_cases & d$chillTemp %in% "15 and 25 then 3" & d$chillDuration %in% "168 then 168"] <- 61.7
d$responseValueNum[specific_cases & d$chillTemp %in% "10 and 20 then 3" & d$chillDuration %in% "126 then 126"] <- 5.3
d$responseValueNum[specific_cases & d$chillTemp %in% "10 and 20 then 3" & d$chillDuration %in% "126 then 168"] <- 1.3

# the two curves are one experiment
specific_cases <- d$datasetID %in% "mattana16" & d$figure %in% "Figure 1"
during <- specific_cases & d$germTemp %in% "5"
d$germDuration[during] <- as.numeric(d$germDuration[during]) - 90
d$germTemp[during] <- "10"
d$germTempGen[during] <- "10"
d$germTempDay[during] <- "10"
d$chillTemp[specific_cases] <- "5"
d$chillDuration[specific_cases] <- "90"

source('analyseSeedCues/summarizeStrat.R')
#d <- read.csv('output/egretclean.csv')
rm(list=ls()[which(!(ls() %in% c('originald', 'd', 'idsnotcorrected')))])

d$nseeds_total <- as.numeric(d$n.per.rep)*as.numeric(d$reps)

treats <- c('datasetID', 'study',
            'genus', 'species', 'variety',
            
            'provLatLonAlt', # seems useful
            
            "treatment", # I guess it's a summary?
            
            # STORAGE-RELATED (without conditions equivalent to strat., if last)
            'storageType', 'storageNoStratTemp', "storageNoStratDur", "storageDetails",
            
            # SCARIFICATION-RELATED
            "scarifTypeGen", "scarifTypeSpe", #scarifType was discarded?(without any notice...)
            
            # CHEMICAL-RELATED 
            "chemicalCor", "chemicalConcent",
            
            # SOAKING-RELATED (IMBIBITION)
            "soaking", "soaked.in", "soaking.duration", # I guess it's not cleaned?
            
            # STRATIFICATION-RELATED
            "chillTemp", "chillDuration", "chillTempUnc", "chillTempCycle", "chillLightCycle",
            'stratSequence_condensed', # new fancy column
            
            # STRAT + STORAGE
            "stratTemp_condensed", "stratDur_condensed",
            
            # GERMINATION-RELATED
            "germTempGen", "germTemp", "germDuration", "germTempClass", "germTempDay", "germTempNight",
            "germPhotoperiod", "germPhotoperiodDay", "germPhotoperiodNight", # "photoperiodCor",
            
            # MISC (e.g. sowing depth)
            "other.treatment"
            
)

#-------------------------------------------------------------------------------------------------------#
# Here, there is some silent cleaning that I've been doing for a while...
# And that should be double-checked by someone else (and likely move somewhere else)
# I mentioned this at least once in a retreat, but I will wait a bit more because
# I feel people are tired of cleaning (and je comprends pourquoi)
# (and I do more cleaning later on in this script...)

# Here I'm building a new colum that is important only for some studies
# This the "seed lot" ID. Sometimes it's the year that differ for example, and it was ignored until now (I think?)
# and so this should represent two different "experiments" in the model (otherwise it's weirdly mixing)
d$lotID <- paste(trimws(gsub("\\s+", " ", d$source.population)), d$year.collected, sep = "_")
specific_cases <- d$datasetID %in% "tylkowski07"
shrub <- ifelse(grepl("Shrub [A-Z]", d$Notes[specific_cases]), sub(".*(Shrub [A-Z]).*", "\\1", d$Notes[specific_cases]), NA)
d$lotID[specific_cases] <- paste(d$lotID[specific_cases], shrub, sep = "_")
specific_cases <- d$datasetID %in% "crank92"
d$lotID[specific_cases] <- paste(d$lotID[specific_cases], d$other.treatment[specific_cases], sep = "_")
treats <- c(treats, "lotID")

# Moisture content only given in notes
specific_cases <- d$datasetID %in% c("yang10", "yang18c") & grepl("Moisture content: [0-9.]+%", d$Notes)
d$other.treatment[specific_cases] <- sub(".*(Moisture content: [0-9.]+%).*", "\\1", d$Notes[specific_cases])

# Acid scarification duration lost in cleaning (but not for hot water?)
specific_cases <- d$datasetID %in% "al-absi10" & d$scarifTypeSpe %in% "chemical - H2SO4"
d$scarifTypeSpe[specific_cases] <- paste(d$scarifTypeSpe[specific_cases], sub(".*\\.([0-9]+)min$", "\\1 min", d$scarif.type[specific_cases]))

# idem, treatment duration is nowhere?
specific_cases <- d$datasetID %in% "rouhi13" & d$scarifTypeSpe %in% "chemical - H2SO4"
d$scarifTypeSpe[specific_cases] <- paste(d$scarifTypeSpe[specific_cases], round(as.numeric(d$trt.duration[specific_cases]) * 24 * 60, 1), "min")

# Here I think 2-year storage entered as 365 days in storage.time?
specific_cases <- d$datasetID %in% "forbes09" & d$trt.duration %in% "730"
d$storageNoStratDur[specific_cases] <- "730"

# kolodziejek18 exp1: light treatment "dry stored, dark" 
specific_cases <- d$datasetID %in% "kolodziejek18" & d$study %in% "exp1" &
  d$treatment %in% "dry stored, dark" & d$photoperiodCor %in% "light"
d$treatment[specific_cases] <- "dry stored, light "

# nurse08: soil water potential was nowhere
specific_cases <- d$datasetID %in% "nurse08" & d$figure %in% c("Fig 4a", "Fig 4e")
d$other.treatment[specific_cases] <- paste0(d$other.treatment[specific_cases], " soil at 0kPa")
specific_cases <- d$datasetID %in% "nurse08" & d$figure %in% c("Fig 4b", "Fig 4f")
d$other.treatment[specific_cases] <- paste0(d$other.treatment[specific_cases], " soil at -0.32kPa")
specific_cases <- d$datasetID %in% "nurse08" & d$figure %in% c("Fig 4c", "Fig 4g")
d$other.treatment[specific_cases] <- paste0(d$other.treatment[specific_cases], " soil at -10kPa")
specific_cases <- d$datasetID %in% "nurse08" & d$figure %in% c("Fig 4d", "Fig 4h")
d$other.treatment[specific_cases] <- paste0(d$other.treatment[specific_cases], " soil at -500kPa")

# chemical duration only in trt.duration
specific_cases <- d$datasetID %in% "lo19" & d$chemical %in% "Control"
d$chemicalCor[specific_cases] <- NA
specific_cases <- d$datasetID %in% "lo19" & grepl("plasma", d$chemicalCor)
d$chemicalCor[specific_cases] <- paste(d$chemicalCor[specific_cases], d$trt.duration[specific_cases])

# again, duration was lost?
specific_cases <- d$datasetID %in% "keshtkar08" & d$chemicalCor %in% "H2SO4"
d$chemicalCor[specific_cases] <- paste(d$chemicalCor[specific_cases], round(as.numeric(d$trt.duration[specific_cases]) * 24 * 60), "min")

# forbes09 Table 3: the 7 shrubs were all entered as exp3 (in the order of the table)
specific_cases <- which(d$datasetID %in% "forbes09" & d$figure %in% "Table 3" & d$responseVar %in% "percent.germ")
d$study[specific_cases] <- paste0("exp", rep(c(1, 3, 9, 11, 16, 22, 26), 4))
d$other.treatment[specific_cases] <- "Table 3 experiment"

# forbes09: exp1 to exp27 are the 27 shrubs, not different experiments
specific_cases <- d$datasetID %in% "forbes09"
d$lotID[specific_cases] <- paste(d$lotID[specific_cases], "shrub", sub("exp", "", d$study[specific_cases]), sep = "_")
d$study[specific_cases] <- "exp1"

# ren04: alaschanicum and potaninii entered as mongolicum 
specific_cases <- d$datasetID %in% "ren04" & d$species %in% "mongolicum" & as.numeric(d$responseValueNum) %in% c(25.54, 37.31)
d$species[specific_cases] <- "alaschanicum"
specific_cases <- d$datasetID %in% "ren04" & d$species %in% "mongolicum" & as.numeric(d$responseValueNum) %in% c(33.32, 46.35)
d$species[specific_cases] <- "potaninii"

# basbag09 figure 1: 0-100 degC are pretreatments but germination is at 25 degC like in table 1
specific_cases <- d$datasetID %in% "basbag09" & d$figure %in% "Figure 1"
d$other.treatment[specific_cases] <- paste("Figure 1:", ifelse(d$treatment[specific_cases] %in% "control", "control", paste0(d$germTemp[specific_cases], "C")))
d$germTemp[specific_cases] <- "25"
d$germTempGen[specific_cases] <- "25"
d$germTempDay[specific_cases] <- "25"

# the control seemed also to have been measured once in each pre-treatment
specific_cases <- d$datasetID %in% "basbag09" & grepl("Table 1", d$figure) & d$treatment %in% "control"
d$other.treatment[specific_cases] <- paste("control,", c("10", "20", "30")[match(as.numeric(d$responseValueNum[specific_cases]), c(8.43, 9.00, 7.74))], "min block")

# schutz02: it seems chill.temp and germTemp were mixed? somehow
specific_cases <- d$datasetID %in% "schutz02" & d$figure %in% "Figure 1"
d$germTemp[specific_cases] <- d$chill.temp[specific_cases]
d$germTempGen[specific_cases] <- ifelse(d$chill.temp[specific_cases] %in% "22/10", "15", d$chill.temp[specific_cases])
d$germTempDay[specific_cases] <- ifelse(d$chill.temp[specific_cases] %in% "22/10", "22", d$chill.temp[specific_cases])
d$germTempNight[specific_cases] <- ifelse(d$chill.temp[specific_cases] %in% "22/10", "10", d$chill.temp[specific_cases])

# fresh vs dried seeds only in notes
specific_cases <- d$datasetID %in% "tylkowski91" & grepl("fresh seeds|dried seeds", d$Notes)
d$other.treatment[specific_cases] <- sub(".*(fresh seeds|dried seeds).*", "\\1", d$Notes[specific_cases])

# seed moisture content in notes
specific_cases <- d$datasetID %in% "pipinis20" & grepl("Seed moisture content", d$Notes)
d$other.treatment[specific_cases] <- sub(".*(Seed moisture content = [0-9.]+%).*", "\\1", d$Notes[specific_cases])

# time and germination swapped
specific_cases <- d$datasetID %in% "harrington09" & d$study %in% "exp1" & d$figure %in% "figure1" & d$germTemp %in% "10/15"
newtime <- d$responseValueNum[specific_cases]
newvalue <- d$germDuration[specific_cases]
d$germDuration[specific_cases] <- newtime
d$responseValueNum[specific_cases] <- as.numeric(newvalue)

# chien10 exp4: storage relative humidity only in storage.humidity
specific_cases <- d$datasetID %in% "chien10" & d$study %in% "exp4"
d$other.treatment[specific_cases] <- paste0("Storage RH ", d$storage.humidity[specific_cases], "%")

# muller03: table 1a is the average of table 2 
d <- d[!(d$datasetID %in% "muller03" & d$figure %in% "Table1a"), ]
specific_cases <- d$datasetID %in% "muller03"
d$other.treatment[specific_cases] <- paste0("moisture content ", d$storage.humidity[specific_cases], "%")

# table 2 is too complex for my brain
d <- d[!(d$datasetID %in% "zardari19" & d$study %in% "exp1" & d$figure %in% "Table 2"), ]
# scrapping issue below
d <- d[!(d$datasetID %in% "zardari19" & d$study %in% "exp1" & d$figure %in% "Figure 3" & d$germTemp %in% "15" &
           d$chillDuration %in% "60" & as.numeric(d$responseValueNum) > 70), ]

#-------------------------------------------------------------------------------------------------------#

# Save initial number of unique IDs
oldids <- unique(data.frame(datasetID = d$datasetID, study = d$study, genusspecies = paste0(d$genus, '_', d$species)))

# Here, some vetos! I don't want to clean data I will not use
# First veto: chemical we absolutely want to remove
vetochems <- 'GA|BAP|ABA|hormone|regulator|kinetin|fertilizer|probiotic|herbicide|fungicide|captan|PEG|KNO3|IBA|thiourea|benzyladenine|Tween'
chem.toremove <- unique(d[grepl(vetochems, d$chemicalCor),'chemicalCor'])
d <- d[!(d$chemicalCor %in% chem.toremove),]

# First veto updated: chemical --- during soaking --- we absolutely want to remove
vetochems_soaking <- 'GA|BA|ABA|Tween|fungicide|Benomyl|captan|Ethephon|ACC|cytokinin|paclobutrazol|KNO3|KN'
chem.toremove <- unique(d[grepl(vetochems_soaking, d$soaked.in),'soaked.in'])
d <- d[!(d$soaked.in %in% chem.toremove),]

# Second veto: misc. treatment we absolutely want to remove
misc.toremove <- unique(d[grepl('stress', d$other.treatment),'other.treatment'])
d <- d[!(d$other.treatment %in% misc.toremove),]

# Third veto: no info on germination temperature or duration
d <- d[!(d$germTempGen %in% c(NA, 'NA', 'ambient')) & !(d$germDuration %in% c(NA, 'unknown')),]

# Fourth veto: no seed number
d <- d[!is.na(d$nseeds_total) & d$nseeds_total != 0, ]

#-------------------------------------------------------------------------------------------------------#

# RESPONSE
resp <- c("responseVar", "responseValueNum", "nseeds_total")

# Unique treatments per study
dtreat <- unique(d[,treats])
dtreat$uniqueID <- 1:nrow(dtreat)
d <- unique(d[, c(treats, resp, 'figure')])
d <- merge(x = d, y = dtreat, by = treats, all = TRUE)
d$genusspecies <- paste0(d$genus, '_', d$species)

#-------------------------------------------------------------------------------------------------------#
# Here, deal with some repetition

# ma03: table 2 repeats the daY 30 of the figure 1
specific_cases <- d$datasetID %in% "ma03" & d$figure %in% "Table 2" &
  d$uniqueID %in% d$uniqueID[d$datasetID %in% "ma03" & d$figure %in% "Figure 1"]
d <- d[!specific_cases, ]

# hatzilazarou21: table 2 repeats day 91 of fig 4
specific_cases <- d$datasetID %in% "hatzilazarou21" & d$figure %in% "table2" &
  d$uniqueID %in% d$uniqueID[d$datasetID %in% "hatzilazarou21" & d$figure %in% c("figure4a", "figure4b", "figure4c", "fig4d")]
d <- d[!specific_cases, ]

# idem, repetition
d <- d[!(d$datasetID %in% "harrington09" & d$study %in% "exp1" & d$figure %in% "table1"), ]

# parmenter96: it seems that there is a duplicate
specific_cases <- d$datasetID %in% "parmenter96" & d$responseVar %in% "percent.germ" & duplicated(paste(d$uniqueID, d$responseVar))
d <- d[!specific_cases, ]

# table 1 repeat some points
d <- d[!(d$datasetID %in% "zardari19" & d$study %in% "exp1" & d$figure %in% "Table 1"), ]

#-------------------------------------------------------------------------------------------------------#
# HERE: WEIRD STUFF WHERE I WOULD NEED TO GO BACK TO THE PAPERS
specific_cases <- d$datasetID %in% "tang21" &
  ((d$treatment %in% "after-ripening (30 days)" & d$germDuration %in% "30" & as.numeric(d$responseValueNum) %in% 0) |
     (d$treatment %in% "after-ripening (60 days)" & d$germDuration %in% "0" & as.numeric(d$responseValueNum) %in% 57.8))
d <- d[!specific_cases, ]
#-------------------------------------------------------------------------------------------------------#


# Check: several percent.germ values for the same treatment combination (at the same time)
# Which would mean several curves that the treatments don't tell apart, and !duplicated() below would keep only one (randomly I think)
germ <- unique(d[d$responseVar %in% "percent.germ", c("uniqueID", "responseValueNum")])
dupid <- unique(germ$uniqueID[duplicated(germ$uniqueID)])
if (length(dupid) > 0) {
  warning(length(dupid), " treatment combinations have several different percent.germ values (see 'dupcheck')")
  dupcheck <- d[d$uniqueID %in% dupid & d$responseVar %in% "percent.germ",
                c("datasetID", "study", "genusspecies", "lotID", "other.treatment", "figure",
                  "chillTemp", "chillDuration", "germTemp", "germDuration", "responseValueNum", "uniqueID")]
  print(aggregate(uniqueID ~ datasetID + study + genusspecies, data = dupcheck, function(x) length(unique(x))))
}

# For now: remove the study x species that still have conflicting data (to check later)
if (length(dupid) > 0) {
  toremove <- unique(paste(dupcheck$datasetID, dupcheck$study, dupcheck$genusspecies))
  d <- d[!(paste(d$datasetID, d$study, d$genusspecies) %in% toremove), ]
}

# Veto on response variable: keep one row per treatment combination, percent.germ first
priority <- c("percent.germ") # here, just in case, we could set several responses variables we want to prioritize
d <- d[order(d$uniqueID, match(d$responseVar, priority)), ]
d <- d[!duplicated(d$uniqueID), ]
filteredd <- d[d$responseVar == 'percent.germ',]
filteredd$responseValueNum <- as.numeric(filteredd$responseValueNum)

# Transform to number of seeds
filteredd <- filteredd[filteredd$nseeds_total != 0 & !is.na(filteredd$nseeds_total),]
filteredd$nseeds <- filteredd$nseeds_total*(filteredd$responseValueNum)/100


# Here I'm discarding studies where I knopw the germTempGen could not be corrected earlier (~ 300 rows, who cares?!)
for(i in 1:nrow(idsnotcorrected)){
  filteredd <- filteredd[which(!(filteredd$datasetID %in% idsnotcorrected[i, 'datasetID'] & filteredd$study %in% idsnotcorrected[i, 'study'] &
                                   filteredd$genus %in% idsnotcorrected[i, 'genus'] & filteredd$species %in% idsnotcorrected[i, 'species'])),]
}

ids <- unique(filteredd[c('datasetID', 'study', 'genusspecies')])
# ids <- ids[!(ids$datasetID == 'forbes09' & ids$study == 'exp20'),]
ids <- ids[!(ids$datasetID == 'kolodziejek19' & ids$study == 'exp0'),] # I don't understand photoperiodCor in this study, nor cleanPhotoperiod.R, so I don't want to make any mistake (TO CHECK!)

ids$misc.tokeep <- ids$misc.check <- NA
ids$scarif.tokeep <- ids$scarif.check <- NA
ids$chem.tokeep <- ids$chem.check <- NA
ids$soak.tokeep <- ids$soak.check <- NA
ids$stor.tokeep <- ids$stor.check <- NA
ids$photo.tokeep <- ids$photo.check <- NA

filteredd$other.treatment.details <- NA

## A particular case of misc. treatment: the color of the seeds
# We want to keep both brown and black, so we're dealing with this (but we still want to save the info somewhere)
# before entering the loop (it's easier, I'm lazy)
specific_cases <- filteredd$datasetID == 'nurse08' & grepl('brown seeds|black seeds', filteredd$other.treatment)
soil <- ifelse(grepl('soil at', filteredd$other.treatment[specific_cases]),
               sub('.*( soil at .*kPa)$', '\\1', filteredd$other.treatment[specific_cases]), '')
filteredd$other.treatment.details[specific_cases] <- sub(' soil at .*kPa$', '', filteredd$other.treatment[specific_cases])
filteredd$other.treatment[specific_cases] <- paste0('brown/black seeds', soil)


## Another particular case of misc. treatment: the color of the seeds
filteredd[filteredd$other.treatment %in% c('Brown seed', 'Black seed') &
            filteredd$datasetID == 'li11', 'other.treatment.details'] <- 
  filteredd[filteredd$other.treatment %in% c('Brown seed', 'Black seed') &
              filteredd$datasetID == 'li11', 'other.treatment']
filteredd[filteredd$other.treatment %in% c('Brown seed', 'Black seed') &
            filteredd$datasetID == 'li11', 'other.treatment'] <- 'brown/black seeds'

## Another particular case of misc. treatment: some locations that should not be here
# It's also in the source.population
filteredd[filteredd$datasetID == 'airi09', 'other.treatment'] <- NA

## Another particular case of misc. treatment: some locations that should not be here
filteredd[filteredd$datasetID == 'crank92', 'other.treatment'] <- NA

## Another particular case of misc. treatment: strat. should not be here
filteredd[filteredd$datasetID == 'battaglia93' & filteredd$study == 'exp4', 'other.treatment'] <- NA

## Another particular case of misc. treatment: scarification should not be here
filteredd[filteredd$datasetID == 'wytsalucy21' & filteredd$study == 'exp1', 'other.treatment'] <- NA

## Another particular case of misc. treatment: cold stratification should not be here
filteredd[filteredd$datasetID == 'barros12' & filteredd$study == 'exp1', 'other.treatment'] <- NA

## Another particular case of misc. treatment: cold stratification should not be here
filteredd[filteredd$datasetID == 'veiga-barbosa14' & filteredd$study == 'exp1', 'other.treatment'] <- NA

## But 'after-ripening' should also be in other.treatment
filteredd[filteredd$datasetID %in% 'tang21'& filteredd$study %in% 'exp1' & grepl('ripening', filteredd$treatment),'other.treatment'] <- 
  filteredd[filteredd$datasetID %in% 'tang21'& filteredd$study %in% 'exp1' & grepl('ripening', filteredd$treatment),'treatment']

## In this study, there is a problem of thermoperiod vs. photoperiod, so doing this for now
filteredd[filteredd$datasetID %in% 'alhelal96' & filteredd$study %in% 'exp1', 'other.treatment'] <- filteredd[filteredd$datasetID == 'alhelal96' & filteredd$study == 'exp1', 'treatment'] 

## This should be in other.treatment
filteredd[filteredd$datasetID %in% 'ochuodho08' & filteredd$study %in% 'exp3' & 
            filteredd$treatment %in% c('seed.dark.control', 'seed.dark.strat'), 'other.treatment'] <- 'light/dark seeds'
filteredd[filteredd$datasetID %in%  'ochuodho08' & filteredd$study %in% 'exp3' & 
            filteredd$treatment %in% c('seed.dark.control', 'seed.dark.strat'), 'other.treatment.details'] <- 'dark seeds'
filteredd[filteredd$datasetID %in%  'ochuodho08' &filteredd$study %in% 'exp3' & 
            filteredd$treatment %in% c('seed.light.control', 'seed.light.strat'), 'other.treatment'] <- 'light/dark seeds'
filteredd[filteredd$datasetID %in%  'ochuodho08' & filteredd$study %in% 'exp3' & 
            filteredd$treatment %in% c('seed.light.control', 'seed.light.strat'), 'other.treatment.details'] <- 'light seeds'

# This also should be in other.treatment
filteredd[filteredd$datasetID %in% 'ren15' & filteredd$study %in% 'exp1' & filteredd$treatment %in% 'strong light', 'other.treatment'] <-
  'strong light'
filteredd[filteredd$datasetID %in% 'ren15' & filteredd$study %in% 'exp1' & filteredd$treatment %in% 'weak light', 'other.treatment'] <-
  'weak light'
filteredd[filteredd$datasetID %in% 'ren15' & filteredd$study %in% 'exp1' & filteredd$treatment %in% 'darkness', 'other.treatment'] <-
  'darkness'

# This also should be in other.treatment (I think? Or maybe not, but that's an easy fix)
filteredd[filteredd$datasetID %in% 'kolodziejek18' & filteredd$study %in% 'exp0' & filteredd$treatment %in% 'untreated, light ', 'other.treatment'] <- 
  'light'
filteredd[filteredd$datasetID %in% 'kolodziejek18' & filteredd$study %in% 'exp0' & filteredd$treatment %in% 'untreated, dark', 'other.treatment'] <- 
  'darkness'
filteredd[filteredd$datasetID %in% 'kolodziejek18' & filteredd$study %in% 'exp1' & filteredd$treatment %in% 'dry stored, light ', 'other.treatment'] <- 
  'light'
filteredd[filteredd$datasetID %in% 'kolodziejek18' & filteredd$study %in% 'exp1' & filteredd$treatment %in% 'dry stored, dark', 'other.treatment'] <- 
  'darkness'
filteredd[filteredd$datasetID %in% 'kolodziejek18' & filteredd$study %in% 'exp2' & filteredd$treatment %in% 'cold stratification,light', 'other.treatment'] <- 
  'light'
filteredd[filteredd$datasetID %in% 'kolodziejek18' & filteredd$study %in% 'exp2' & filteredd$treatment %in% 'cold stratification, dark', 'other.treatment'] <- 
  'darkness'

# Added March 17
filteredd[filteredd$datasetID %in% 'jang22' & filteredd$study %in% 'exp7' & filteredd$treatment %in% 'Light', 'other.treatment'] <- 
  'light'
filteredd[filteredd$datasetID %in% 'jang22' & filteredd$study %in% 'exp7' & filteredd$treatment %in% 'Dark', 'other.treatment'] <-
  'dark'

# Add Sept 18 (2026) scrapping mistake in harrington09
times <- c("0", "2.958", "4.133", "4.804")
filteredd[filteredd$datasetID == 'harrington09' & filteredd$study == 'exp2' & filteredd$figure == 'figure2' & is.na(filteredd$chillDuration) &
            filteredd$germDuration %in% times, 'responseValueNum'] <- rep(0, 4)
filteredd[filteredd$datasetID == 'harrington09' & filteredd$study == 'exp2' & filteredd$figure == 'figure2' & is.na(filteredd$chillDuration) &
            filteredd$germDuration %in% times, 'nseeds'] <- rep(0, 4)


# -----------------------------
# FOR PEOPLE CHECKING: MODIFY HERE
allids <- 1:nrow(ids)
# example: Lizzie is doing 1:100
# allids <- 201:250

for(i in allids){
  
  di <- filteredd[paste0(filteredd$datasetID,filteredd$study,filteredd$genusspecies) == paste0(ids[i,c('datasetID', 'study', 'genusspecies')], collapse = ''),]
  cat(paste0("\nID: ", i, ' | ',paste0(ids[i,c('datasetID', 'study', 'genusspecies')], collapse = ' '), "\n"))
  # if(unique(di$datasetID) %in% 'seng20'){
  #   stop(i)
  # }
  
  # MISC. TREATMENT
  ids[i, 'misc.check']  <- FALSE
  if(length(unique(di$other.treatment)) > 1){
    
    cat(paste0(" > Number of misc. treat.: ", length(unique(di$other.treatment)), "\n"))
    cat('   - [');cat(paste(unique(di$other.treatment)), sep = ', ');cat(']\n')
    
    di$nstrat <- paste0(di$stratTemp_condensed, di$stratDur_condensed)
    di$ngerm <- paste0(di$germTempGen, di$germDuration)
    ntreati <- merge(
      aggregate(nstrat ~ factor(other.treatment, exclude = NULL), data = di, function(x) length(unique(x))),
      aggregate(ngerm ~ factor(other.treatment, exclude = NULL), data = di, function(x) length(unique(x)))
    )
    ntreati$ninterest <- ntreati$nstrat + ntreati$ngerm
    names(ntreati)[1] <- 'other.treatment'
    
    # we keep misc. with max. no. of chill/forc treatments
    treat.tokeep <- ntreati[ntreati$ninterest == max(ntreati$ninterest),'other.treatment'] 
    
    if(length(treat.tokeep) > 1){ # then, if needed, we keep the one with max. resp.
      
      maxresp <- max(di[di$other.treatment %in% treat.tokeep, 'responseValueNum'], na.rm = TRUE)
      treat.tokeep <- unique(di[di$other.treatment %in% treat.tokeep & di$responseValueNum %in% maxresp, 'other.treatment']) 
      
      if(length(treat.tokeep) > 1 & any(is.na(treat.tokeep))){ # if still not enough, we keep the control (if there is one)
        
        treat.tokeep <- NA
        cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat. + max. resp. + control)\n'))
        
      }else if(length(treat.tokeep) > 1 & !any(is.na(treat.tokeep))){ # if still not enough, we keep the one with max. average resp.
        
        avgrespi <- aggregate(responseValueNum ~ factor(other.treatment, exclude = NULL), data = di[di$other.treatment %in% treat.tokeep,], mean)
        names(avgrespi)[1] <- 'other.treatment'
        
        treat.tokeep <- avgrespi[avgrespi$responseValueNum == max(avgrespi$responseValueNum), 'other.treatment']
        if(length(treat.tokeep) > 1){
          
          stop('Missing conditions (line 219)')
          
        }
        
        cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat. + max. resp. + control + max. avg. resp.)\n'))
        
      }else if(length(treat.tokeep) == 1){
        
        cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat. + max. resp.)\n'))
        
      }else{
        stop('Missing conditions (line 184)')
      }
      
    }else if(length(treat.tokeep) == 1){
      
      cat(paste0('   - Keeping: ', treat.tokeep,' (max. no. of strat./forc. treat.)\n'))
      
    }else{
      stop('Missing conditions (line 192)')
    }
    
    ids[i, 'misc.tokeep'] <- as.character(treat.tokeep)
    ids[i, 'misc.check']  <- TRUE
    
    
  }else if(length(unique(di$other.treatment)) == 1){
    
    cat(paste0(" > No misc. treat.\n"))
    treat.tokeep <- unique(di$other.treatment)
    ids[i, 'misc.tokeep'] <- as.character(treat.tokeep)
    ids[i, 'misc.check']  <- TRUE
    
  }else{
    stop('Missing conditions (line 207)') # check
  }
  
  # Summary
  if(any(!ids$misc.check, na.rm = TRUE)){stop()} # check
  nrow.before <- nrow(di)
  di <- di[di$other.treatment %in% ids[i, 'misc.tokeep'], ]
  if(length(unique(di$other.treatment)) > 1){stop()} # check
  nrow.after <- nrow(di)
  if(nrow.before!=nrow.after){
    message(paste0('   => Loosing ', nrow.before-nrow.after,' rows (out of ',nrow.before,')'))
  }
  
  # SCARIFICATION
  ids[i, 'scarif.check']  <- FALSE
  if(length(unique(di$scarifTypeSpe)) > 1){
    
    cat(paste0(" > Number of scarif. treat.: ", length(unique(di$scarifTypeSpe)), "\n"))
    cat('   - [');cat(paste(unique(di$scarifTypeSpe)), sep = ', ');cat(']\n')
    
    di$nstrat <- paste0(di$stratTemp_condensed, di$stratDur_condensed)
    di$ngerm <- paste0(di$germTempGen, di$germDuration)
    ntreati <- merge(aggregate(nstrat ~ factor(scarifTypeSpe, exclude = NULL), data = di, function(x) length(unique(x))),
                     aggregate(ngerm ~ factor(scarifTypeSpe, exclude = NULL), data = di, function(x) length(unique(x))))
    ntreati$ninterest <- ntreati$nstrat + ntreati$ngerm
    names(ntreati)[1] <- 'scarifTypeSpe'
    
    if(length(unique(ntreati$ninterest)) == 1){
      
      cat('   - Same number of strat./forc. treat. across scarif. treat.\n')
      
      if(length(unique(di$scarifTypeSpe)) == 2 & any(is.na(unique(di$scarifTypeSpe)))){ # if only two scarif., and one is control
        
        treat.tokeep <- unique(di$scarifTypeSpe)[which(!is.na(unique(di$scarifTypeSpe)))] # we keep scarified
        cat(paste0('   - Keeping: ', treat.tokeep,' (instead of control)\n'))
        
        ids[i, 'scarif.tokeep'] <- as.character(treat.tokeep)
        ids[i, 'scarif.check']  <- TRUE
        
        
      }else if(length(unique(di$scarifTypeSpe)) > 2){
        
        treat.tokeep <- unique(di[di$responseValueNum == max(di$responseValueNum), 'scarifTypeSpe']) # we keep scarif. with max. germ. rate
        
        if(length(treat.tokeep) > 1){
          
          stop('Missing conditions (line 219)')
          
        }
        cat(paste0('   - Keeping: ', treat.tokeep,' (max. germ. rate observed)\n'))
        
        ids[i, 'scarif.tokeep'] <- as.character(treat.tokeep)
        ids[i, 'scarif.check']  <- TRUE
        
      }else{
        stop('Missing conditions (line 262)') # check
      }
      
    }else if(length(unique(ntreati$ninterest)) > 1){
      
      cat('   - Different number of strat./forc. treat. across scarif. treat.\n')
      treat.tokeep <- ntreati[ntreati$ninterest == max(ntreati$ninterest),'scarifTypeSpe'] # we keep scarif. with max. no. of chill/forc treatments
      
      if(length(treat.tokeep) > 1){ # then, if needed, we choose the treatment with max. germ. rate
        
        treat.tokeep <- treat.tokeep[which(!is.na(treat.tokeep))]
        cat(paste0('  - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat. + scarified)\n'))
        
        if(length(treat.tokeep) > 1){ # if still not enough, we keep the scarified treatment...
          
          maxresp <- max(di[di$scarifTypeSpe %in% treat.tokeep, 'responseValueNum'])
          treat.tokeep <- unique(di[di$scarifTypeSpe %in% treat.tokeep & di$responseValueNum == maxresp, 'scarifTypeSpe']) 
          cat(paste0('  - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat. + scarified + max. resp.)\n'))
          
        }
        
      }else if(length(treat.tokeep) == 1){
        
        cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat.)\n'))
        
      }
      
      ids[i, 'scarif.tokeep'] <- as.character(treat.tokeep)
      ids[i, 'scarif.check']  <- TRUE
      
    }else{
      stop('Missing conditions (line 293)') # check
    }
    
  }else if(length(unique(di$scarifTypeSpe)) == 1){
    
    cat(paste0(" > Only one scarif. treat.\n"))
    treat.tokeep <- unique(di$scarifTypeSpe)
    ids[i, 'scarif.tokeep'] <- as.character(treat.tokeep)
    ids[i, 'scarif.check']  <- TRUE
    
  }else{
    stop('Missing conditions?') # check
  }
  
  # Summary
  if(any(!ids$scarif.check, na.rm = TRUE)){stop()} # check
  nrow.before <- nrow(di)
  di <- di[di$scarifTypeSpe %in% ids[i, 'scarif.tokeep'], ]
  if(length(unique(di$scarifTypeSpe)) > 1){stop()} # check
  nrow.after <- nrow(di)
  if(nrow.before!=nrow.after){
    message(paste0('   => Loosing ', nrow.before-nrow.after,' rows (out of ',nrow.before,')'))
  }
  
  # CHEMICAL (updated 26 July 2025, we don't care about control anymore)
  ids[i, 'chem.check']  <- FALSE
  di$chemicalTreat <- paste0(di$chemicalCor, di$chemicalConcent)
  if(length(unique(di$chemicalTreat)) > 1){
    
    cat(paste0(" > Number of chem. treat.: ", length(unique(di$chemicalTreat)), "\n"))
    cat('   - [');cat(paste(unique(di$chemicalTreat)), sep = ', ');cat(']\n')
    
    di$nstrat <- paste0(di$stratTemp_condensed, di$stratDur_condensed)
    di$ngerm <- paste0(di$germTempGen, di$germDuration)
    ntreati <- merge(
      aggregate(nstrat ~ factor(chemicalTreat, exclude = NULL), data = di, function(x) length(unique(x))),
      aggregate(ngerm ~ factor(chemicalTreat, exclude = NULL), data = di, function(x) length(unique(x)))
    )
    ntreati$ninterest <- ntreati$nstrat + ntreati$ngerm
    names(ntreati)[1] <- 'chemicalTreat'
    
    if(length(unique(ntreati$ninterest)) == 1){ # same no. of chill/forc treatments
      
      cat('   - Same number of strat./forc. treat. across chem. treat.\n')
      
      # we can just keep the chemical treat. with max. germ. rate?
      maxresp <- max(di$responseValueNum)
      treat.tokeep <- unique(di[di$responseValueNum == maxresp, 'chemicalTreat']) 
      cat(paste0('   - Keeping: [', treat.tokeep,'] (max. resp.)\n'))
      
      if(length(treat.tokeep) > 1){
        stop('Missing conditions (line 366)') # check
      }
      
      
    }else if(length(unique(ntreati$ninterest)) > 1){ # different no. of chill/forc treatments
      
      cat('   - Different number of strat./forc. treat. across chem. treat.\n')
      treat.tokeep <- ntreati[ntreati$ninterest == max(ntreati$ninterest),'chemicalTreat'] # chem. treat. with max. no. of chill/forc treatments
      
      if(length(treat.tokeep) > 1){
        maxresp <- max(di[di$chemicalTreat %in% treat.tokeep, 'responseValueNum'])
        treat.tokeep <- unique(di[di$chemicalTreat %in% treat.tokeep & di$responseValueNum == maxresp, 'chemicalTreat']) 
        
        if(length(treat.tokeep) > 1){
          
          stop("Missing conditions (line 468)") # check
          
        }
        
        cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat. + max. resp.)\n'))
      }else if(length(treat.tokeep) == 1){
        cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat.)\n'))
      }else{
        stop("Missing conditions (line 410)") # check
      }
      
    }
    
    ids[i, 'chem.tokeep'] <- as.character(treat.tokeep)
    ids[i, 'chem.check'] <- TRUE
    
  }else if(length(unique(di$chemicalTreat)) == 1){
    
    cat(paste0(" > Only one chemical. treat.\n"))
    treat.tokeep <- unique(di$chemicalTreat)
    ids[i, 'chem.tokeep'] <- as.character(treat.tokeep)
    ids[i, 'chem.check'] <- TRUE
    
  }else{
    stop("Missing conditions (line 426)") # check
  }
  
  # Summary
  if(any(!ids$chem.check, na.rm = TRUE)){stop()} # check
  nrow.before <- nrow(di)
  di <- di[di$chemicalTreat %in% ids[i, 'chem.tokeep'], ]
  if(length(unique(di$chemicalTreat)) > 1){stop()} # check
  nrow.after <- nrow(di)
  if(nrow.before!=nrow.after){
    message(paste0('   => Loosing ', nrow.before-nrow.after,' rows (out of ',nrow.before,')'))
  }
  
  # SOAKING (update in May 2025: keep control) (reupdated in July 2025: we now keep the max. germ. + take into account duration)
  ids[i, 'soak.check']  <- FALSE
  di$soakedTreat <- paste0(di$soaked.in, di$soaking.duration)
  if(length(unique(di$soakedTreat)) > 1){
    
    cat(paste0(" > Number of soak. treat.: ", length(unique(di$soakedTreat)), "\n"))
    cat('   - [');cat(paste(unique(di$soakedTreat)), sep = ', ');cat(']\n')
    
    di$nstrat <- paste0(di$stratTemp_condensed, di$stratDur_condensed)
    di$ngerm <- paste0(di$germTempGen, di$germDuration)
    ntreati <- merge(
      aggregate(nstrat ~ factor(soakedTreat, exclude = NULL), data = di, function(x) length(unique(x))),
      aggregate(ngerm ~ factor(soakedTreat, exclude = NULL), data = di, function(x) length(unique(x)))
    )
    ntreati$ninterest <- ntreati$nstrat + ntreati$ngerm
    names(ntreati)[1] <- 'soakedTreat'
    
    if(length(unique(ntreati$ninterest)) == 1){ # same no. of chill/forc treatments
      
      cat('   - Same number of strat./forc. treat. across chem. treat.\n')
      
      # we can just keep the chemical treat. with max. germ. rate?
      maxresp <- max(di$responseValueNum)
      treat.tokeep <- unique(di[di$responseValueNum == maxresp, 'soakedTreat']) 
      cat(paste0('   - Keeping: [', treat.tokeep,'] (max. resp.)\n'))
      
      if(length(treat.tokeep) > 1){
        stop("Boulbiboulba") # check
      }
      
    }else if(length(unique(ntreati$ninterest)) > 1){ # different no. of chill/forc treatments
      
      cat('   - Different number of strat./forc. treat. across chem. treat.\n')
      treat.tokeep <- ntreati[ntreati$ninterest == max(ntreati$ninterest),'soakedTreat'] # chem. treat. with max. no. of chill/forc treatments
      
      if(length(treat.tokeep) > 1){ 
        
        maxresp <- max(di[di$soakedTreat %in% treat.tokeep, 'responseValueNum'])
        treat.tokeep <- unique(di[di$soakedTreat %in% treat.tokeep & di$responseValueNum == maxresp, 'soakedTreat']) 
        cat(paste0('  - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat. + max. resp.)\n'))
        
        if(length(treat.tokeep) > 1){
          stop("Boulbiboulba2") # check
        }
        
      }else if(length(treat.tokeep) == 1){
        cat(paste0('  - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat.)\n'))
      }
    }
    
    ids[i, 'soak.tokeep'] <- as.character(treat.tokeep)
    ids[i, 'soak.check'] <- TRUE
    
  }else if(length(unique(di$soakedTreat)) == 1){
    cat(paste0(" > Only one soak. treat.\n"))
    treat.tokeep <- unique(di$soakedTreat)
    ids[i, 'soak.tokeep'] <- as.character(treat.tokeep)
    ids[i, 'soak.check'] <- TRUE
  }else{
    stop("Boulbiboulba2") # check
  }
  
  # Summary
  if(any(!ids$soak.check, na.rm = TRUE)){stop()} # check
  nrow.before <- nrow(di)
  di <- di[di$soakedTreat %in% ids[i, 'soak.tokeep'], ]
  if(length(unique(di$soakedTreat)) > 1){stop()} # check
  nrow.after <- nrow(di)
  if(nrow.before!=nrow.after){
    message(paste0('   => Loosing ', nrow.before-nrow.after,' rows (out of ',nrow.before,')'))
  }
  
  # STORAGE
  ids[i, 'stor.check']  <- FALSE
  
  di$storConditions <- paste(di$storageType, di$storageNoStratTemp, di$storageNoStratDur)
  if(length(unique(di$storConditions)) > 1){
    
    cat(paste0(" > Number of stor. treat.: ", length(unique(di$storConditions)), "\n"))
    cat('   - [');cat(paste(unique(di$storConditions)), sep = ', ');cat(']\n')
    
    di$nstrat <- paste0(di$stratTemp_condensed, di$stratDur_condensed)
    di$ngerm <- paste0(di$germTempGen, di$germDuration)
    ntreati <- merge(
      aggregate(nstrat ~ factor(storConditions, exclude = NULL), data = di, function(x) length(unique(x))),
      aggregate(ngerm ~ factor(storConditions, exclude = NULL), data = di, function(x) length(unique(x)))
    )
    ntreati$ninterest <- ntreati$nstrat + ntreati$ngerm
    names(ntreati)[1] <- 'storConditions'
    
    # we keep misc. with max. no. of chill/forc treatments
    treat.tokeep <- ntreati[ntreati$ninterest == max(ntreati$ninterest),'storConditions']
    
    if(length(treat.tokeep) == 1){
      
      cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat.)\n'))
      
    }else if(length(treat.tokeep) > 1){ # if not enough...
      
      maxresp <- max(di[di$storConditions %in% treat.tokeep, 'responseValueNum'], na.rm = TRUE)
      treat.tokeep <- unique(di[di$storConditions %in% treat.tokeep & di$responseValueNum %in% maxresp, 'storConditions']) 
      
      if(length(treat.tokeep) > 1){
        
        avgrespi <- aggregate(responseValueNum ~ factor(storConditions, exclude = NULL), data = di[di$storConditions %in% treat.tokeep,], mean)
        names(avgrespi)[1] <- 'storConditions'
        
        treat.tokeep <- avgrespi[avgrespi$responseValueNum == max(avgrespi$responseValueNum), 'storConditions']
        cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat. + max. resp. + max. avg. resp.)\n'))
        
        if(length(treat.tokeep) > 1){
          stop("Missing conditions (line 627)") # check
        }
        
      }else if(length(treat.tokeep) == 1){
        cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat. + max. resp.)\n'))
      }
      
    }else{
      stop("Missing conditions (line 633)") # check
    }
    
    ids[i, 'stor.tokeep'] <- as.character(treat.tokeep)
    ids[i, 'stor.check'] <- TRUE
    
    
  }else if(length(unique(di$storConditions)) == 1){
    
    cat(paste0(" > Only one stor. treat.\n"))
    treat.tokeep <- unique(di$storConditions)
    ids[i, 'stor.tokeep'] <- as.character(treat.tokeep)
    ids[i, 'stor.check'] <- TRUE
    
  }else{
    stop("Missing conditions (line 648)") # check
  }
  
  # Summary
  if(any(!ids$stor.check, na.rm = TRUE)){stop()} # check
  nrow.before <- nrow(di)
  di <- di[di$storConditions %in% ids[i, 'stor.tokeep'], ]
  if(length(unique(di$storConditions)) > 1){stop()} # check
  nrow.after <- nrow(di)
  if(nrow.before!=nrow.after){
    message(paste0('   => Loosing ', nrow.before-nrow.after,' rows (out of ',nrow.before,')'))
  }
  
  # PHOTOPERIOD
  ids[i, 'photo.check']  <- FALSE
  if(length(unique(di$germPhotoperiod)) > 1){
    
    cat(paste0(" > Number of photo. treat.: ", length(unique(di$germPhotoperiod)), "\n"))
    cat('   - [');cat(paste(unique(di$germPhotoperiod)), sep = ', ');cat(']\n')
    
    di$nstrat <- paste0(di$stratTemp_condensed, di$stratDur_condensed)
    di$ngerm <- paste0(di$germTempGen, di$germDuration)
    ntreati <- merge(
      aggregate(nstrat ~ factor(germPhotoperiod, exclude = NULL), data = di, function(x) length(unique(x))),
      aggregate(ngerm ~ factor(germPhotoperiod, exclude = NULL), data = di, function(x) length(unique(x)))
    )
    ntreati$ninterest <- ntreati$nstrat + ntreati$ngerm
    names(ntreati)[1] <- 'germPhotoperiod'
    
    # we keep misc. with max. no. of chill/forc treatments
    treat.tokeep <- ntreati[ntreati$ninterest == max(ntreati$ninterest),'germPhotoperiod']
    
    if(length(treat.tokeep) == 1){
      
      cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of chill./forc. treat.)\n'))
      
    }else if(length(treat.tokeep) > 1){ # if not enough...
      
      maxresp <- max(di[di$germPhotoperiod %in% treat.tokeep, 'responseValueNum'], na.rm = TRUE)
      treat.tokeep <- unique(di[di$germPhotoperiod %in% treat.tokeep & di$responseValueNum %in% maxresp, 'germPhotoperiod']) 
      
      if(length(treat.tokeep) > 1){
        
        avgrespi <- aggregate(responseValueNum ~ factor(germPhotoperiod, exclude = NULL), data = di[di$germPhotoperiod %in% treat.tokeep,], mean)
        names(avgrespi)[1] <- 'germPhotoperiod'
        
        treat.tokeep <- avgrespi[avgrespi$responseValueNum == max(avgrespi$responseValueNum), 'germPhotoperiod']
        cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat. + max. resp. + max. avg. resp.)\n'))
        
        if(length(treat.tokeep) > 1){
          stop("Missing conditions") # check
        }
        
      }else if(length(treat.tokeep) == 1){
        
        cat(paste0('   - Keeping: [', treat.tokeep,'] (max. no. of strat./forc. treat. + max. resp.)\n'))
        
      }else{
        stop("Missing conditions (line 706)") # check
      }
      
    }else{
      stop("Missing conditions (line 710)") # check
    }
    
    ids[i, 'photo.tokeep'] <- as.character(treat.tokeep)
    ids[i, 'photo.check'] <- TRUE
    
    
  }else if(length(unique(di$germPhotoperiod)) == 1){
    
    cat(paste0(" > Only one photo. treat.\n"))
    treat.tokeep <- unique(di$germPhotoperiod)
    ids[i, 'photo.tokeep'] <- as.character(treat.tokeep)
    ids[i, 'photo.check'] <- TRUE
    
  }else{
    stop("Missing conditions (line 725)") # check
  }
  
  # Summary
  if(any(!ids$photo.check, na.rm = TRUE)){stop()} # check
  nrow.before <- nrow(di)
  di <- di[di$germPhotoperiod %in% ids[i, 'photo.tokeep'], ]
  if(length(unique(di$germPhotoperiod)) > 1){stop()} # check
  nrow.after <- nrow(di)
  if(nrow.before!=nrow.after){
    message(paste0('   => Loosing ', nrow.before-nrow.after,' rows (out of ',nrow.before,')'))
  }
  
}

# Create the new dataset
# Commented for now, so people checking the loop iterations don't panick - 26 July
newd <- data.frame()
for(i in 1:nrow(ids)){
  
  di <- filteredd[paste0(filteredd$datasetID,filteredd$study,filteredd$genusspecies) == paste0(ids[i,c('datasetID', 'study', 'genusspecies')], collapse = ''),]
  di <- di[di$other.treatment %in% ids[i, 'misc.tokeep'], ]
  di <- di[di$scarifTypeSpe %in% ids[i, 'scarif.tokeep'], ]
  di <- di[paste0(di$chemicalCor, di$chemicalConcent) %in% ids[i, 'chem.tokeep'], ]
  di <- di[paste0(di$soaked.in, di$soaking.duration) %in% ids[i, 'soak.tokeep'], ]
  
  di$storConditions <- paste(di$storageType, di$storageNoStratTemp, di$storageNoStratDur)
  di <- di[di$storConditions %in% ids[i, 'stor.tokeep'], ]
  di <- di[di$germPhotoperiod %in% ids[i, 'photo.tokeep'], ]
  newd <- rbind(newd, di)
  
}

rm(list=ls()[which(!(ls() %in% c('originald','d', 'newd', 'oldids')))])
newids <- unique(newd[c('datasetID', 'study', 'genusspecies')])
