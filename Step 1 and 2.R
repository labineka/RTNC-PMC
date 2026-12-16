# put together metadata with pmc time file
# need to:
#     pull time series licor data
#     find final 5ish measurements before time gap
#     average them
#     save avg as ppm for pause #
#     match pause # with metadata file


library(dplyr)
library(ggplot2)

#Run1
getwd()
dir() #what files are in my wd?
# tst=read.table(file.choose())#lets you pull files from folders

meta = read.csv("RTNC 2026.csv", header=TRUE)
#sample data and approx times, sep="," for csv

str(meta)

licor = read.table("RTNC 2026.txt", header = TRUE,
                   sep="\t", #tab-delim
                   skip = 1, #skip the first two lines
                   col.names = c("date", "time", "ppm", "temp","press",
                                 "abs", "voltage", "flow", "junk"))


str(licor)#what kind of data? structure
## get date
licor$date=as.Date(licor$date, "%Y-%m-%d")
licor$time = as.POSIXct(licor$time, format = "%H:%M:%S")


smple_cnt = 1
for (i in 1:nrow(licor)){
  print(paste("Working on",i)) #print the name of the row
  if (i == nrow(licor)){ #on the last row, do something different
    print("  Last one...")
    print(paste("pause #", smple_cnt))
    ppm_avg = mean(licor$ppm[(i-5):i])
    #ppm_avg is the major output of this code
    #it tells you, what did  the licor find the average ppm right beforethe pause
    
    meta[smple_cnt, 'time'] = substr(as.character(licor$time[i]), 12, 19)
    meta[smple_cnt, 'ppm'] = ppm_avg
    next
  }
  no_pause = as.numeric(difftime(licor$time[i+1], licor$time[i], units="secs"))
  #line above , "no_pause", calculates the difference between each line
  if (no_pause<=4) { #if () is trure, then the action {} happens
    print(paste("  No pause yet..."))
    next #go to next line
  } 
  print("Found a pause!")
  if (i<5){
    print("But its less than five")
    next #go to next line
  }
  print(paste("Pause #", smple_cnt))
  
  ppm_avg = mean(licor$ppm[(i-5):i]) # calculates average of previous 5 lines
  
  meta[smple_cnt, 'time'] = substr(as.character(licor$time[i]), 12, 19)
  meta[smple_cnt, 'ppm'] = ppm_avg
  meta[smple_cnt, 'line'] = i
  
  smple_cnt = smple_cnt + 1
}

meta$ppm.corr = meta$ppm-mean(meta$ppm[which(meta$Plot=="blank")])
# mean(meta$ppm[which(meta$soilmass==0)])#
#correct for blank
#replace "plot' with the column id name that you use if necessary
str(meta)

#calculate actual time elapsed
meta$start = as.POSIXct(meta$start, format = "%H:%M")
meta$end = as.POSIXct(meta$end, format = "%H:%M")

meta$days = (meta$end-meta$start)/(24*60*60)+1
meta$ugC.L <- NA
meta$ugC.L =as.numeric(meta$ugC.L)
meta$days = as.numeric(meta$days)

meta$ugC.L = (meta$ppm.corr*12*1)/(.082058*298.15)
#calculate in ug CO2-C per L using PV=nRT


meta$ugC.g.day = ((meta$ugC.L*.932))/as.numeric(meta$soilmass)
#calculate in ug CO2-C per g soil,
#which = mg C/kg soil
#.932 = L in jar
(meta$ugC.L*.932)/meta$soilmass/meta$days
(meta$ugC.L*.932)/meta$soilmass
((meta$ugC.L*.932))/ meta$soil.mass
meta$ugC.g.day = ((meta$ugC.L*.932))/ meta$soil.mass


head(meta)

write.csv(meta, "RTNC PMC 2026 calcs full.csv",
          row.names = FALSE)

#####   Step 2
###Combinging all complete .csv's into one document with treatment columns

####################Start Here#####################



Run1=read.csv("RTNC PMC 2026 calcs full.csv")
#Run2=read.csv("RTNC PMC 2025 run2 calcs full.csv")


trtcode = read.csv("List of samples RTNC 2026.csv") 
str(trtcode)
str(Run1)    


mergeAll=rbind(Run1)
head(mergeAll)
mergeClean=select(mergeAll,Location,Plot,depth.in,sample.id,ugC.g.day)


write.csv(mergeClean, "PMC_RTNC_all_calcs_16Dec26.csv",
          row.names = FALSE)


#### Adapting Hava's PMC variablity, and coefficient of variation (CV)

#read in cleaned data from main directory 
all.data<-read.csv("PMC_RTNC_all_calcs_16Dec26.csv", stringsAsFactors = FALSE) 

num <- all.data$number 

#Calculate mean ugC.g.day per sample 
#Calculates mean of 3 technical replicates, which now share the same sample.id for easy grouping. 
full.means <- all.data %>% 
  group_by(sample.id) %>%
  summarize(mean.resp = mean(ugC.g.day, na.rm = T))

no.NA = all.data[!is.na(all.data$ugC.g.day),]


#Calculate coefficient of variation (CV) 
#CV is standard deviation divided by mean, expressesed as a percent. 
add.cv <- no.NA %>% 
  group_by(sample.id) %>% 
  summarize(sample.cv = sd(ugC.g.day, na.rm = TRUE)/mean(ugC.g.day, na.rm = TRUE)*100)

#merge sample mean and cv data 
mean.cv <- merge(full.means, add.cv) 

#bring in full sample names from the name master. 
sample.id <- read.csv("List of samples RTNC 2026.csv", 
                      stringsAsFactors = FALSE)

#Join the mean and variability dataset with the sample name key 
pmc.var <- full_join(sample.id, mean.cv, by = "sample.id")

#keep only samples that have CV > 0. 
pmc.var <- subset(pmc.var, sample.cv > 0) 

write.csv(pmc.var, "PMC_RTNC_all_calcs_CV_16Dec26.csv")

##now look at the document for sampels that need to be looked into further. 
###example
###if CV > 20, maybe one of the samples is an outlire, once deleted no longer on the list 




