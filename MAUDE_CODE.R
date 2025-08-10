setwd("C:/Users/harri/Downloads/MAUDE TRAINDATA") #Customized to where I worked on this data

#Necessary Libraries
library(readr)
library(data.table)
library(stringr)
library(knitr)
library(MASS)


#READING IN THE MASTER RECORD DIFFERENTLY DUE TO A TEXT STRING ISSUE#
f2 = readLines("mdrfoiThru2024.txt")
fix = f2[str_count(f2, "\\|") == 83]

#File writing it#
temp_file <- tempfile()
writeLines(fix, temp_file)

#Reading it into R#
rm(f2, fix)  
gc()
FixedDat = fread(temp_file, select = c("MDR_REPORT_KEY", "DATE_OF_EVENT", "EVENT_TYPE", "MANUFACTURER_NAME", "DATE_RECEIVED", "REPORTER_COUNTRY_CODE", "NUMBER_DEVICES_IN_EVENT", "REPORT_SOURCE_CODE", "REPORTER_OCCUPATION_CODE", "PMA_PMN_NUM", "DATE_REPORT_TO_FDA"), quote = "")

#Date Adjusting for 2015 to 2020#
FixedDat$DATE_RECEIVED <- as.Date(FixedDat$DATE_RECEIVED, format = "%m/%d/%Y")
FixedDat = subset(FixedDat, DATE_RECEIVED >= as.Date("2015-01-01") & DATE_RECEIVED <= as.Date("2020-12-31"))

#Device Data, pulled by individual years#
DeviceDat1 = read_delim("DEVICE2015.txt", delim = "|", quote = "", col_select = c("MDR_REPORT_KEY", "DEVICE_REPORT_PRODUCT_CODE", "COMBINATION_PRODUCT_FLAG", "BRAND_NAME"))
DeviceDat2 = read_delim("DEVICE2016.txt", delim = "|", quote = "", col_select = c("MDR_REPORT_KEY", "DEVICE_REPORT_PRODUCT_CODE", "COMBINATION_PRODUCT_FLAG", "BRAND_NAME"))
DeviceDat3 = read_delim("DEVICE2017.txt", delim = "|", quote = "", col_select = c("MDR_REPORT_KEY", "DEVICE_REPORT_PRODUCT_CODE", "COMBINATION_PRODUCT_FLAG", "BRAND_NAME"))
DeviceDat4 = read_delim("DEVICE2018.txt", delim = "|", quote = "", col_select = c("MDR_REPORT_KEY", "DEVICE_REPORT_PRODUCT_CODE", "COMBINATION_PRODUCT_FLAG", "BRAND_NAME"))
DeviceDat5 = read_delim("DEVICE2019.txt", delim = "|", quote = "", col_select = c("MDR_REPORT_KEY", "DEVICE_REPORT_PRODUCT_CODE", "COMBINATION_PRODUCT_FLAG", "BRAND_NAME"))
DeviceDat6 = read_delim("DEVICE2020.txt", delim = "|", quote = "", col_select = c("MDR_REPORT_KEY", "DEVICE_REPORT_PRODUCT_CODE", "COMBINATION_PRODUCT_FLAG", "BRAND_NAME"))
DeviceDat = rbind(DeviceDat1, DeviceDat2, DeviceDat3, DeviceDat4, DeviceDat5, DeviceDat6)
rm(DeviceDat1, DeviceDat2, DeviceDat3, DeviceDat4, DeviceDat5, DeviceDat6)
PatDat = fread("PatientThru2024.txt", sep = "|", quote = "", select = c("MDR_REPORT_KEY", "SEQUENCE_NUMBER_OUTCOME"))
gc()

#PATIENT PROBLEM CODE AND DATA MATCHING#
PatProbCode = as.data.frame(read_csv("patientproblemdata.csv"))
colnames(PatProbCode) = c("FDA_CODE", "PAT_PROB")
PatProbCode = PatProbCode[,1:2]
DevProbCode = as.data.frame(read_csv("deviceproblemcodes.csv"))
DevProbCode = DevProbCode[,1:2]
colnames(DevProbCode) = c("FDA_CODE", "DEV_PROB")
DevProbDat = fread("foidevproblem.txt", sep = "|", quote = "")
DevProbDat$FDA_CODE = as.numeric(DevProbDat$FDA_CODE)
colnames(DevProbDat) = c("MDR_REPORT_KEY", "FDA_CODE")
PatProbDat = fread("patientproblemcode.txt", sep = "|", quote = "")
colnames(PatProbDat) = c("MDR_REPORT_KEY", NA, "FDA_CODE", NA, NA)
PatProbDat = PatProbDat[,c(1,3)]
FullPatProbs = merge(x = PatProbDat, y = PatProbCode, by = "FDA_CODE", all.x = T)
FullDevProbs = merge(x = DevProbDat, y = DevProbCode, by = "FDA_CODE", all.x = T)
head(FullPatProbs)
head(FullDevProbs)
rm(PatProbDat, DevProbDat, PatProbCode, DevProbCode)

#FINAL MERGING PROCESS#
MastPat = merge(x = FixedDat, y = PatDat, by = "MDR_REPORT_KEY", all.x = T)
rm(FixedDat, PatDat)
MastPatDev = merge(x = MastPat, y= DeviceDat, by = "MDR_REPORT_KEY", all.x = T)
rm(MastPat, DeviceDat)
MastPatPDev = merge(x = MastPatDev, y = FullPatProbs, by = "MDR_REPORT_KEY", all.x = T)
rm(MastPatDev, FullPatProbs)
FinalDat = merge(x = MastPatPDev, y = FullDevProbs, by = "MDR_REPORT_KEY", all.x = T)
rm(MastPatPDev, FullDevProbs)
gc()

SuperSmallSamp = FinalDat[1:100000,]
write_delim(SuperSmallSamp, "MAUDE_Samp.txt", delim = "|")
write_delim(FinalDat, "MAUDE_Full.txt", delim = "|")

smallsamp = fread("MAUDE_Samp.txt", sep = "|")
bigone = fread("MAUDE_Full.txt", sep = "|")
transpose = t(smallsamp$DEV_PROB)

gc()
fulltranspose <- bigone %>%
  group_by(MDR_REPORT_KEY) %>%
  summarise(DATE_OF_EVENT = first(DATE_OF_EVENT),
            EVENT_TYPE = first(EVENT_TYPE),
            MANUFACTURER_NAME = first(MANUFACTURER_NAME),
            DATE_RECEIVED = first(DATE_RECEIVED),
            REPORTER_COUNTRY_CODE = first(REPORTER_COUNTRY_CODE),
            NUMBER_DEVICES_IN_EVENT = first(NUMBER_DEVICES_IN_EVENT),
            REPORT_SOURCE_CODE = first(REPORT_SOURCE_CODE),
            REPORTER_OCCUPATION_CODE = first(REPORTER_OCCUPATION_CODE),
            PMA_PMN_NUM = first(PMA_PMN_NUM),
            DATE_REPORT_TO_FDA = first(DATE_REPORT_TO_FDA),
            SEQUENCE_NUMBER_OUTCOME = first(SEQUENCE_NUMBER_OUTCOME),
            DEVICE_REPORT_PRODUCT_CODE = first(DEVICE_REPORT_PRODUCT_CODE),
            COMBINATION_PRODUCT_FLAG = first(COMBINATION_PRODUCT_FLAG),
            BRAND_NAME = first(BRAND_NAME),
            PAT_CODES = paste(unique(FDA_CODE.x), collapse = ", "),
            DEV_CODES = paste(unique(FDA_CODE.y), collapse = ", "),
            PAT_PROBS = paste(unique(PAT_PROB), collapse = ", "),
            DEV_PROBS = paste(unique(DEV_PROB), collapse = ", "))


# Convert to data.table
dt <- as.data.table(bigone)
rm(bigone)
gc()
# Perform grouped aggregation
transposed <- dt[, .(DATE_OF_EVENT = first(DATE_OF_EVENT),
                     EVENT_TYPE = first(EVENT_TYPE),
                     MANUFACTURER_NAME = first(MANUFACTURER_NAME),
                     DATE_RECEIVED = first(DATE_RECEIVED),
                     REPORTER_COUNTRY_CODE = first(REPORTER_COUNTRY_CODE),
                     NUMBER_DEVICES_IN_EVENT = first(NUMBER_DEVICES_IN_EVENT),
                     REPORT_SOURCE_CODE = first(REPORT_SOURCE_CODE),
                     REPORTER_OCCUPATION_CODE = first(REPORTER_OCCUPATION_CODE),
                     PMA_PMN_NUM = first(PMA_PMN_NUM),
                     DATE_REPORT_TO_FDA = first(DATE_REPORT_TO_FDA),
                     SEQUENCE_NUMBER_OUTCOME = first(SEQUENCE_NUMBER_OUTCOME),
                     DEVICE_REPORT_PRODUCT_CODE = first(DEVICE_REPORT_PRODUCT_CODE),
                     COMBINATION_PRODUCT_FLAG = first(COMBINATION_PRODUCT_FLAG),
                     BRAND_NAME = first(BRAND_NAME),
                     PAT_CODES = paste(unique(FDA_CODE.x), collapse = ", "),
                     DEV_CODES = paste(unique(FDA_CODE.y), collapse = ", "),
                     PAT_PROBS = paste(unique(PAT_PROB), collapse = ", "),
                     DEV_PROBS = paste(unique(DEV_PROB), collapse = ", ")),
                 by = MDR_REPORT_KEY]

print(transposed$PAT_PROBS[4])
rm(dt)
fwrite(transposed, "MAUDE_Transposed.csv")
tran2 = fread("MAUDE_Transposed.csv")
table(tran2$PAT_CODES)
tail(bigone)
bigone[order(bigone$DATE_RECEIVED)]
head(tran2$SEQUENCE_NUMBER_OUTCOME)

all_values = as.numeric(unlist(strsplit(tran2$PAT_CODES, ",")))
unique_values = unique(all_values)
unique_values_sorted = sort(unique_values)

a = as.data.frame(table(all_values))
b = subset(a, Freq > 100000)

tran2$PAT1905 = ifelse(str_count(tran2$PAT_CODES, "1905") == 1, 1, 0)
tran2$PAT1924 = ifelse(str_count(tran2$PAT_CODES, "1924") == 1, 1, 0)
tran2$PAT1930 = ifelse(str_count(tran2$PAT_CODES, "1930") == 1, 1, 0)
tran2$PAT1994 = ifelse(str_count(tran2$PAT_CODES, "1994") == 1, 1, 0)
tran2$PAT2104 = ifelse(str_count(tran2$PAT_CODES, "2104") == 1, 1, 0)
tran2$PAT2199 = ifelse(str_count(tran2$PAT_CODES, "2199") == 1, 1, 0)
tran2$PAT2348 = ifelse(str_count(tran2$PAT_CODES, "2348") == 1, 1, 0)
tran2$PAT2645 = ifelse(str_count(tran2$PAT_CODES, "2645") == 1, 1, 0)
tran2$PAT2692 = ifelse(str_count(tran2$PAT_CODES, "2692") == 1, 1, 0)
tran2$PAT3190 = ifelse(str_count(tran2$PAT_CODES, "3190") == 1, 1, 0)
tran2$PAT3191 = ifelse(str_count(tran2$PAT_CODES, "3191") == 1, 1, 0)
tran2$PAT4582 = ifelse(str_count(tran2$PAT_CODES, "4582") == 1, 1, 0)


all_values = as.numeric(unlist(strsplit(tran2$DEV_CODES, ",")))
a = as.data.frame(table(all_values))
b = subset(a, Freq > 100000)

tran2$DEV1069 = ifelse(str_count(tran2$DEV_CODES, "1069") == 1, 1, 0)
tran2$DEV1250 = ifelse(str_count(tran2$DEV_CODES, "1250") == 1, 1, 0)
tran2$DEV1307 = ifelse(str_count(tran2$DEV_CODES, "1307") == 1, 1, 0)
tran2$DEV1435 = ifelse(str_count(tran2$DEV_CODES, "1435") == 1, 1, 0)
tran2$DEV1863 = ifelse(str_count(tran2$DEV_CODES, "1863") == 1, 1, 0)
tran2$DEV2408 = ifelse(str_count(tran2$DEV_CODES, "2408") == 1, 1, 0)
tran2$DEV2591 = ifelse(str_count(tran2$DEV_CODES, "2591") == 1, 1, 0)
tran2$DEV2913 = ifelse(str_count(tran2$DEV_CODES, "2913") == 1, 1, 0)
tran2$DEV2993 = ifelse(str_count(tran2$DEV_CODES, "2993") == 1, 1, 0)
tran2$DEV3190 = ifelse(str_count(tran2$DEV_CODES, "3190") == 1, 1, 0)
tran2$DEV3191 = ifelse(str_count(tran2$DEV_CODES, "3191") == 1, 1, 0)
tran2$DEV3283 = ifelse(str_count(tran2$DEV_CODES, "3283") == 1, 1, 0)
tran2$DEV4001 = ifelse(str_count(tran2$DEV_CODES, "4001") == 1, 1, 0)

tran3 = tran2[,c(-16,-17,-18,-19)]
fwrite(tran3, "MAUDE_REDONE.csv")
mdat = fread("MAUDE_REDONE.csv")
table(mdat$NUMBER_DEVICES_IN_EVENT)
mdat = mdat[,c(-4,-7,-11)]

mdat$DATE_OF_EVENT = as.numeric(as.POSIXct(mdat$DATE_OF_EVENT,format="%m/%d/%Y"))
mdat$DATE_RECEIVED = as.numeric(as.POSIXct(mdat$DATE_RECEIVED))

mdat_work = subset(mdat, EVENT_TYPE != "*")
mdat_work = subset(mdat_work, EVENT_TYPE != "") #This makes it only that recorded types are shown
table(mdat_work$EVENT_TYPE) #Death, Injury, Malfunction, and Other#

table(mdat_work$REPORTER_OCCUPATION_CODE)
mdat_work$REPORTER_OCCUPATION_CODE = as.factor(mdat_work$REPORTER_OCCUPATION_CODE)

#Factorization of character variables
levels(mdat_work$REPORTER_OCCUPATION_CODE)[48:50] = "999"
levels(mdat_work$REPORTER_OCCUPATION_CODE)[11:28] = "1XX" #Keeping integrity of data structure but combining
levels(mdat_work$REPORTER_OCCUPATION_CODE)[13:19] = "3XX" #Keeping integrity of data structure but combining
levels(mdat_work$REPORTER_OCCUPATION_CODE)[14:19] = "4XX"
levels(mdat_work$REPORTER_OCCUPATION_CODE)[3:4] = "000" #Assumed to both be 000, one is written 0
levels(mdat_work$REPORTER_OCCUPATION_CODE)[c(3,8)] = "000" #Reducing small category to comparable larger category
levels(mdat_work$REPORTER_OCCUPATION_CODE)[8:9] = "1XX" 
levels(mdat_work$REPORTER_OCCUPATION_CODE)[c(5,9)] = "002"
levels(mdat_work$REPORTER_OCCUPATION_CODE)[1:2] = "" 

table(mdat_work$REPORTER_COUNTRY_CODE)

#Factorization/combination of various codes
count_fix = fread("all.csv")
count_codes = as.data.frame(as.character(mdat_work$REPORTER_COUNTRY_CODE))
count_codes$Index = c(1:6599590)
colnames(count_codes) = c("LET2", "Index")
upper_fix2 = merge(count_codes, count_fix[, .(`alpha-2`, region)], by.x = "LET2", by.y = "alpha-2", all.x = TRUE)
realfix = setorder(upper_fix2, Index)  # Reorder merged set by mdat_work order
REPORTER_REGION_CODE = realfix$region
REPORTER_REGION_CODE = as.factor(REPORTER_REGION_CODE)
mdat_work$REPORTER_COUNTRY_CODE = REPORTER_REGION_CODE
colnames(mdat_work)[5] = "REPORTER_REGION_NAME"
levels(mdat_work$BRAND_NAME)
brandstrings = as.data.frame(as.character(mdat_work$BRAND_NAME))
colnames(brandstrings) = "MANUFACTURER NAME (SUB)"
brandstrings$`MANUFACTURER NAME (SUB)` <- iconv(
  brandstrings$`MANUFACTURER NAME (SUB)`, 
  from = "", to = "UTF-8", 
  sub = "byte"
)

#rms scattered to help with memory cluttering
rm(count_fix, data.default, data.test2, data.train2, fitted, l, newpred, realfix, subbrand, upper_fix, upper_fix2)
rm(brandstrings, count_codes)
gc()

#Fixing SEQUENCE_NUMBER_OUTCOME
mdat_work$LifeThreat = ifelse(str_count(mdat_work$SEQUENCE_NUMBER_OUTCOME, "L") == 1, 1, 0)
mdat_work$Hosp = ifelse(str_count(mdat_work$SEQUENCE_NUMBER_OUTCOME, "H") == 1, 1, 0)
mdat_work$Disability = ifelse(str_count(mdat_work$SEQUENCE_NUMBER_OUTCOME, "S") == 1, 1, 0)
mdat_work$Congenital = ifelse(str_count(mdat_work$SEQUENCE_NUMBER_OUTCOME, "C") == 1, 1, 0)
mdat_work$ReqInt = ifelse(str_count(mdat_work$SEQUENCE_NUMBER_OUTCOME, "R") == 1, 1, 0)
mdat_work$Death = ifelse(str_count(mdat_work$SEQUENCE_NUMBER_OUTCOME, "D") == 1, 1, 0)
mdat_work = mdat_work[,-9]

table(mdat_work$DEVICE_REPORT_PRODUCT_CODE)
devstuff = fread("foiclass.txt", sep = "|")
count_codes = as.data.frame(as.character(mdat_work$DEVICE_REPORT_PRODUCT_CODE))
count_codes$Index = c(1:6599590)
colnames(count_codes) = c("LET2", "Index")
upper_fix2 = merge(count_codes, devstuff[, .(PRODUCTCODE, DEVICECLASS)], by.x = "LET2", by.y = "PRODUCTCODE", all.x = TRUE)
realfix = setorder(upper_fix2, Index)  # Reorder merged set by mdat_work order
DEVICE_CLASS = realfix$DEVICECLASS
DEVICE_CLASS = as.factor(DEVICE_CLASS)
table(DEVICE_CLASS)
mdat_work$DEVICE_REPORT_PRODUCT_CODE = DEVICE_CLASS

#Failed Brand Fix
#subbrand = strsplit(brandstrings$`MANUFACTURER NAME (SUB)`,c("[ \\\\]"))[[1]][1]
#View(subbrand)
#warnings()
#subbrand = sapply(
#  strsplit(brandstrings$`MANUFACTURER NAME (SUB)`, "[ \\\\]"), 
#  `[`, 1)
#subbrand = as.data.frame(subbrand)
#View(subbrand)
#l = as.data.frame(table(subbrand))
#sub2 = subset(l, Freq > 100000)

mdat_work = fread("MAUDE_FINAL.csv")
mdat_work = as.data.frame(mdat_work)
set.seed(1)
for (i in 1:ncol(mdat_work)) {
  if (is.character(mdat_work[,i])==T) {
    mdat_work[,i]<-as.factor(mdat_work[,i])
  }
}
timetest = subset(mdat_work, DATE_RECEIVED > 1577854800)
timetrain = subset(mdat_work, DATE_RECEIVED <= 1577854800)
gc()
data.ttrain = timetrain[,c(-1,-2,-4, -8, -11)]
data.ttrain2 = data.ttrain[complete.cases(data.ttrain),]
data.ttest = timetest[,c(-1,-2,-4, -8, -11)]
data.ttest2 = data.ttest[complete.cases(data.ttest),]
rm(data.ttrain, data.ttest)
gc()

#Setting up the true 70-30 split#
a = sample(nrow(mdat_work), ceiling(nrow(mdat_work)*.7))
datestrip = mdat_work[,c(-1,-2,-4, -8, -11)]
data.train2<-datestrip[a,]
data.train2 = data.train2[complete.cases(data.train2),]
data.test2<-datestrip[-a,]
data.test2 = data.test2[complete.cases(data.test2),]

rm(count_codes, mdat, notfatdat, realfix, timetest, upper_fix2, mdat_work)
gc()

library(randomForest)
maude.rf =randomForest(EVENT_TYPE~.,data.train2,
                       mtry=7, importance=T,method="class",ntree =5)
rf.pred = predict(maude.rf,data.test2)
mean(rf.pred!=data.test2$EVENT_TYPE)
rftab = table(rf.pred, data.test2$EVENT_TYPE)

#Multinomial Logistic Regression
library(nnet)
log.fit<-multinom(EVENT_TYPE~.,data=data.train2)
gc()
predict(log.fit,newdata=data.test2)->log.pred
logtab = table(log.pred,data.test2$EVENT_TYPE)
mean(log.pred!=data.test2$EVENT_TYPE) #0.047

#nbe
library(e1071)
nbe.fit<-naiveBayes(EVENT_TYPE~.,data=data.train2)
gc()
predict(nbe.fit,data.test2)->nbe.pred
summary(nbe.pred)
bayestab = table(nbe.pred,data.test2$EVENT_TYPE)
mean(nbe.pred!=data.test2$EVENT_TYPE)

lda.fit<-lda(EVENT_TYPE~.,data=data.train2) #still troubles w/ these vars
predict(lda.fit,data.test2)->lda.pred
ldatab = table(lda.pred$class,data.test2$EVENT_TYPE)
mean(lda.pred$class!=data.test2$EVENT_TYPE) #0.049

#qda
qda.fit<-qda(EVENT_TYPE~.,data=data.train2)
predict(qda.fit,data.test2)->qda.pred
table(qda.pred$class,data.test2$EVENT_TYPE)
mean(qda.pred$class!=data.test2$EVENT_TYPE) #0.09

#svm
svm.fit<-svm(EVENT_TYPE~.,data=data.train2[1:20000,c(1,7:37)],family="C", kernel = "linear", scale = F)
predict(svm.fit,data.test2[,c(1,7:37)])->svm.pred
svmtab = table(svm.pred,data.test2$EVENT_TYPE)
mean(svm.pred!=data.test2$EVENT_TYPE) 
gc()


#IGNORE THIS SECTION, MAINLY FOR DATA EXPORT INTO CSV FORMAT
tinytex::reinstall_tinytex(repository = "illinois")
tablelist = list(rftab, logtab, bayestab, svmtab, ldatab)
save(tablelist, file = "tables.RData")
names(tablelist) = c("RF", "LOG","NB","SVM", "LDA")
tablelist$RF <- confusionMatrix(tablelist$RF)
str(ind.table)
str(tablelist)
fwrite(mdat_work, "MAUDE_FINAL.csv")
confRF = confusionMatrix(rf.pred, data.test2$EVENT_TYPE)
confLOG = confusionMatrix(logtab)
confNB = confusionMatrix(bayestab)
confSVM = confusionMatrix(svmtab)
confLDA = confusionMatrix(ldatab)
cm <- confusionMatrix(pred_rf, true_labels)

#Saving the Specificity and such
str(confRF$byClass)
sensspeclist = list(confRF$byClass[1:4, 1:2], confLOG$byClass[1:4, 1:2], confNB$byClass[1:4, 1:2], confSVM$byClass[1:4, 1:2], confLDA$byClass[1:4, 1:2])
save(sensspeclist, file = "sens.RData")
confRF$byClass[1:4, 1:2]
confNB$byClass[1:4, 1:2]
confLDA$byClass[1:4, 1:2]
confLOG$byClass[1:4, 1:2]
confSVM$byClass[1:4, 1:2]
confRF$byClass[,"Specificity"]
