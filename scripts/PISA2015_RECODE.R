#*-----------------------------------------------*
#* KK created 07 / 11 / 2022 --------------------*
#* KK updated 20 / 01 / 2024 --------------------* 
#*-----------------------------------------------*

#This R-script recodes key variables in PISA 2015

#Kirtana Working Directory
setwd("~/Desktop/Folders/EDU_EXP/data/PISA")

#*-----------------------------------------------*
#* Libraries ---------------------------------* 
#*-----------------------------------------------*


#install.packages('statar')
#install.packages('insight')

library("haven")
require(haven)
library(plyr)
require(plyr)
library(insight)
library(intsvy)



#*-----------------------------------------------*
#* 1. Open Data ---------------------------------* 
#*-----------------------------------------------*


df_15 <- read_sav('PISA2015_SPSS/CY6_MS_CMB_STU_QQQ.sav')

#pisa.var.label(folder = "~/OneDrive - University College London/Dissertation/Dissertation Data/PISA2015_SPSS",
#               student.file="CY6_MS_CMB_STU_QQQ.sav", name="PISA 2015 variable labels", output=getwd())


#Subset data to needed variables

data_15 <- df_15 %>% dplyr::select(CNT, OECD, HISCED, ESCS, CNTSCHID, CNTSTUID, STRATUM,
                                    PARED, ST004D01T, IMMIG, MISCED, FISCED, 
                                    HEDRES, ST111Q01TA, PROGN, ISCEDD, ISCEDO, PV1MATH, 
                                    PV2MATH, PV3MATH, PV4MATH, PV5MATH, PV6MATH, 
                                    PV7MATH, PV8MATH, PV9MATH, PV10MATH, PV1READ, 
                                    PV2READ, PV3READ, PV4READ, PV5READ, PV6READ, 
                                    PV7READ, PV8READ, PV9READ, PV10READ, PV1SCIE,
                                    PV2SCIE, PV3SCIE, PV4SCIE, PV5SCIE, PV6SCIE, 
                                    PV7SCIE, PV8SCIE, PV9SCIE, PV10SCIE, W_FSTUWT, SENWT,
                                    WVARSTRR, starts_with('W_FSTURWT'))


sum(data_15[data_15$CNT == 'BRA',]$SENWT)
sum(data_15[data_15$CNT == 'CAN',]$SENWT)



#*-----------------------------------------------*
#* 2. Keep OECD Countries only ------------------* 
#*-----------------------------------------------*


data_15 <- subset(data_15, OECD == 1)

#Convert CNT to character
class(data_15$CNT)
data_15$CNT <- as.character(data_15$CNT)
length(unique(data_15$CNT)) #34 countries  - must change to 30


### 2003 Countries
#*"AUS" "AUT" "BEL" "CAN" 
#*"CZE" "DNK" "FIN" "FRA" 
#*"DEU" "GRC" "HUN" "ISL"
#*"IRL" "ITA" "JPN" "KOR" 
#*"LUX" "MEX" "NLD" "NZL" 
#*"NOR" "POL" "PRT" "SVK"
#*"ESP" "SWE" "CHE" "TUR" 
#*"GBR" "USA"


### 2015 Countries (removed CHL, EST, ISR, SVN)
# "AUS" "AUT" "BEL" "CAN" 
# *"CHL"* "CZE" "DNK" *"EST"* 
# "FIN" "FRA" "DEU" "GRC" 
# "HUN" "ISL" "IRL" *"ISR"* 
# "ITA" "JPN" "KOR" *"LVA"* 
# "LUX" "MEX" "NLD" "NZL" 
# "NOR" "POL" "PRT" "SVK"
# *"SVN"* "ESP" "SWE" "CHE" 
# "TUR" "GBR" "USA"

#New added country is LVA apart from CHL, EST, ISR, SVN, remove these

data_15 <- subset(data_15, CNT != "CHL" & 
                    CNT != "EST" &
                    CNT != "ISR" &
                    CNT != "SVN" &
                    CNT != "LVA")

length(unique(data_15$CNT))

#*-----------------------------------------------*
#* 3. Socio-economic status variables -----------* 
#*-----------------------------------------------*

#*------> Parental Education

#Cleaning all three variables & if no difference in modeling, will exclude mother and father individual values

#Make all variables numeric (they're haven_labelled now)
data_15$FISCED <- as.numeric(data_15$FISCED)
data_15$MISCED <- as.numeric(data_15$MISCED)
data_15$HISCED <- as.numeric(data_15$HISCED)

#*Currently coded as numeric variables:
#* 0 None
#* 1 ISCED 1
#* 2 ISCED 2
#* 3 ISCED 3B, C
#* 4 ISCED 3A, ISCED 4
#* 5 ISCED 5B
#* 6 ISCED 5A, 6
#* NA Missing


### Convert to binary of tertiary degree holder
summary(data_15$FISCED)
summary(data_15$MISCED)
summary(data_15$HISCED)


data_15$Father_Degree <- ifelse(data_15$FISCED == 6, 1, 0)
data_15$Mother_Degree <- ifelse(data_15$MISCED == 6, 1, 0)
data_15$Parent_Degree <- ifelse(data_15$HISCED == 6, 1, 0)


#Missing data
sum(is.na(data_15$FISCED)) / length(data_15$FISCED) * 100 #7.03% missing values
sum(is.na(data_15$MISCED)) / length(data_15$MISCED) * 100 #4.41%missing values
sum(is.na(data_15$HISCED)) / length(data_15$HISCED) * 100 #3.03% missing values



#*------> Index of Socio-Economic and Cultural Status

#Create categorical quintiles for ESCS
# National quintiles column is categorical split of data into 5 groups within each country

#First make numeric
data_15$ESCS <- as.numeric(data_15$ESCS)
summary(data_15$ESCS)
#min -7.05
#max 4.183

#Create National Quintiles

data_15$ESCS_NQ <- NA
for(i in unique(data_15$CNT)){ # loop across all unique group indices
  oo <- which(data_15$CNT == i) # choose subsample of group equal index g
  data_15$ESCS_NQ[oo] <- xtile(data_15$ESCS[oo], # xtiles on variables with index for group==g
                               n = 5,
                               wt = data_15$W_FSTUWT[oo])
}

#Create binary variables for highest and lowest percentiles
data_15$lower20 <- ifelse(data_15$ESCS_NQ == 1, 1, 0)
data_15$upper20 <- ifelse(data_15$ESCS_NQ == 5, 1, 0)


#*-----------------------------------------------*
#* 4. Demographic variable ----------------------* 
#*-----------------------------------------------*

#*------> Immigrant Status

#First make numeric
class(data_15$IMMIG)
data_15$IMMIG <- as.numeric(data_15$IMMIG)
summary(data_15$IMMIG)

#*Currently coded as numeric variables:
#* 1 Native students
#* 2 Second-Generation students
#* 3 First-Generation students

data_15$Immigrant_Status <- ifelse(data_15$IMMIG == 2 | data_15$IMMIG == 3, 1, 0)

#*------> Gender

#First make numeric
class(data_15$ST004D01T)
data_15$ST004D01T <- as.numeric(data_15$ST004D01T)
summary(data_15$ST004D01T)

#* Currently coded as numeric variables:
#* 1 Female
#* 2 Male

data_15$Female <- ifelse(data_15$ST004D01T == 1, 1, 0)


#*-----------------------------------------------*
#* 5. Educational aspirations variable ----------* 
#*-----------------------------------------------*

#First make numeric
class(data_15$ST111Q01TA)
data_15$ST111Q01TA <- as.numeric(data_15$ST111Q01TA)
summary(data_15$ST111Q01TA)


#* 1 ISCED 2
#* 2 ISCED 3B, C
#* 3 ISCED 3A, 
#* 4 ISCED 4
#* 5 ISCED 5B
#* 6 ISCED 5A, 6

data_15$uni_asp <- ifelse(data_15$ST111Q01TA == 6, 1, 0)

#data_15$Asp <- ifelse(data_15$ST111Q01TA == 6, 2, 0)
#data_15$Asp <- ifelse(data_15$ST111Q01TA == 5, 1, data_15$Asp)

#summary(data_15$Asp)

#Did all countries have respondents for vocational in 2015?
#table(data_15$CNT[data_15$Asp == 1])

# AUS  AUT  BEL  CAN  CHE  CZE  DEU  DNK  ESP  FIN  FRA  GBR  GRC  HUN  IRL  ISL  ITA  JPN  KOR  LUX  MEX 
# 452  538 2523 2833  614  458   82  224  849  784  678 1527  520  375 1070  543 2396 1215  797  585 1213 
# NLD  NOR  NZL  POL  PRT  SWE  TUR  USA 
# 1469 1967  378   42 1473 1072  315  410 

#table(data_15$CNT[data_15$Asp == 2])
# AUS   AUT   BEL   CAN   CHE   CZE   DEU   DNK   ESP   FIN   FRA   GBR   GRC   HUN   IRL   ISL   ITA   JPN 
# 6923  1812  2949 11939  1576  3985  1048  2399  3584  1567  1939  5712  3845  2103  2613  1276  3780  3838 
# KOR   LUX   MEX   NLD   NOR   NZL   POL   PRT   SWE   TUR   USA 
# 4175  2119  4596   903  1275  1980  2154  2522  2034  4059  4266 


#*****For descriptive statistics later
#data_15$perc_tert <- length(data_15$CNT[data_15$Uni_Asp == 1]) / length(data_15$Uni_Asp)


#*-----------------------------------------------*
#* 6. Vocational v. General variable ------------* 
#*-----------------------------------------------*

#First make numeric
class(data_15$ISCEDD)
data_15$ISCEDD <- as.numeric(data_15$ISCEDD)
summary(data_15$ISCEDD)

class(data_15$ISCEDO)
data_15$ISCEDO <- as.numeric(data_15$ISCEDO)
summary(data_15$ISCEDO)


#ISCED Designation
# 1 A
# 2 B
# 3 C
# 4 M

# ISCED Orientation
# 1 General
# 2 Pre-Vocational
# 3 Vocational
# 4 Modular 


data_15$Voc_School <- ifelse(data_15$ISCEDD == 2 | data_15$ISCEDD == 3 | 
                               data_15$ISCEDO == 2 | data_15$ISCEDO == 3, 1, 0)

#Check this just in case
# head(data_15$Voc_School)
# head(data_15$ISCEDO)
# head(data_15$ISCEDD)

#***** Vocational adjustments based on PROGN
# reference: 
# Chmielewski, A. K. (2017). Social Inequality in Educational Transitions 
# under Different Types of Secondary School Curricular Differentiation. 
# In I. Schoon & R. K. Silbereisen (Eds.), Pathways to Adulthood: Educational 
# Opportunities, Motivation and Attainment in Times of Social Change (pp. 51-72). 
# London: UCL IoE Press.

data_15$PROGN <- as.character(data_15$PROGN)

# Checks
# table(data_15$Voc_School[data_15$CNT == "LUX"])
# data_15$Voc_School[which(data_15$CNT == "SVK" & data_15$PROGN == "07030006")]
# data_15$Voc_School[which(data_15$CNT == "CHE" & data_15$PROGN == "07560002")]



data_15$Voc_School <- ifelse(data_15$CNT == "AUT" & data_15$PROGN == "00400001", 1, data_15$Voc_School)
data_15$Voc_School <- ifelse(data_15$CNT == "CHE" & data_15$PROGN == "07560002", 1, data_15$Voc_School)
data_15$Voc_School <- ifelse(data_15$CNT == "DEU" &
                               data_15$PROGN == "02760001" | 
                               data_15$PROGN == "02760002" |
                               data_15$PROGN == "02760003" |
                               data_15$PROGN == "02760008" |
                               data_15$PROGN == "02760009" | 
                               data_15$PROGN == "02760012" |
                               data_15$PROGN == "02760013" |
                               data_15$PROGN == "02760014" |
                               data_15$PROGN == "02760015" , 1, data_15$Voc_School)

data_15$Voc_School <- ifelse(data_15$CNT == "GBR" & data_15$PROGN == "08270001" | data_15$PROGN == "08280001", 0, data_15$Voc_School)
data_15$Voc_School <- ifelse(data_15$CNT == "IRL" & data_15$PROGN == "03720002", 0, data_15$Voc_School)
data_15$Voc_School <- ifelse(data_15$CNT == "IRL" & data_15$PROGN == "03720005", 1, data_15$Voc_School)
data_15$Voc_School <- ifelse(data_15$CNT == "LUX" & data_15$PROGN == "04420001" | data_15$PROGN == "04420002", 1, data_15$Voc_School)
data_15$Voc_School <- ifelse(data_15$CNT == "MEX" & data_15$PROGN == "04840002", 1, data_15$Voc_School)
data_15$Voc_School <- ifelse(data_15$CNT == "NLD" & data_15$PROGN == "05280006" |  data_15$PROGN == "05280008", 1, data_15$Voc_School)
data_15$Voc_School <- ifelse(data_15$CNT == "SVK" & data_15$PROGN == "07030006", 1, data_15$Voc_School)


#*-----------------------------------------------*
#* 7. Check School & Student IDs Numeric ---------* 
#*-----------------------------------------------*

class(data_15$CNTSCHID)
class(data_15$CNTSTUID) 

#*-----------------------------------------------*
#* 8. Year Variable -----------------------------* 
#*-----------------------------------------------*

data_15$year <- "2015"

#*-----------------------------------------------*
#* 9. Include cleaned needed variables ----------* 
#*-----------------------------------------------*

#First make all variable names lowercse
colnames(data_15) <- tolower(colnames(data_15))

#Subset to new cleaned df 
pisa_15 <- data_15 %>% dplyr::select(cnt, oecd, mother_degree, father_degree, 
                              parent_degree, escs, escs_nq, lower20, upper20,
                              female, immigrant_status, uni_asp, voc_school, progn, 
                              pv1math, pv2math, pv3math, pv4math, pv5math, pv6math, 
                              pv7math, pv8math, pv9math, pv10math, pv1read, 
                              pv2read, pv3read, pv4read, pv5read, pv6read, 
                              pv7read, pv8read, pv9read, pv10read, pv1scie, 
                              pv2scie, pv3scie, pv4scie, pv5scie, pv6scie, 
                              pv7scie, pv8scie, pv9scie, pv10scie, w_fstuwt, senwt, wvarstrr, 
                              starts_with('w_fsturwt'), cntschid, cntstuid, stratum, year)


#*-----------------------------------------------*
#* 10. Save cleaned dataframe as new file -------* 
#*-----------------------------------------------*

write.csv(pisa_15, "~/Desktop/Folders/EDU_EXP/data/clean_data/PISA2015.csv", row.names=FALSE)


