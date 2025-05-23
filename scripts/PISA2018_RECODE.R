#*-----------------------------------------------*
#* KK created 07 / 11 / 2022 --------------------*
#* KK updated 23 / 05 / 2025 --------------------* 
#*-----------------------------------------------*

#This R-script recodes key variables in PISA 2018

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
library(statar)



#*-----------------------------------------------*
#* 1. Open Data ---------------------------------* 
#*-----------------------------------------------*


df_18 <- read_sas('PISA2018_SAS/PISA2018.sas7bdat')

# pisa.var.label(folder = "~/OneDrive - University College London/Dissertation/Dissertation Data/PISA2018_SAS",
#                student.file="", name="PISA 2018 variable labels", output=getwd())
#DIDN'T WORK

####CHANGES FROM 2015 COPIED BELOW TO ALTER FOR 2018!! NOTE WHERE LEFT OFF
#Each variable's levels have to be checked 
#Change gender variable name and uni aspirations recoding 


#Subset data to needed variables

data_18 <- df_18 %>% dplyr::select(CNT, OECD, HISCED, ESCS, STRATUM, CNTSCHID, CNTSTUID,
                                PARED, ST004D01T, IMMIG, MISCED, FISCED, 
                                HEDRES, ST225Q01HA, ST225Q02HA, ST225Q03HA,
                                ST225Q04HA, ST225Q05HA, ST225Q06HA, PROGN, 
                                ISCEDD, ISCEDO, PV1MATH, PV2MATH, PV3MATH, 
                                PV4MATH, PV5MATH, PV6MATH, PV7MATH, PV8MATH, 
                                PV9MATH, PV10MATH, PV1READ, PV2READ, PV3READ, 
                                PV4READ, PV5READ, PV6READ, PV7READ, PV8READ, 
                                PV9READ, PV10READ, PV1SCIE, PV2SCIE, PV3SCIE, 
                                PV4SCIE, PV5SCIE, PV6SCIE, PV7SCIE, PV8SCIE, 
                                PV9SCIE, PV10SCIE, W_FSTUWT, SENWT, WVARSTRR, 
                                starts_with('W_FSTURWT'))

#*-----------------------------------------------*
#* 2. Keep OECD Countries only ------------------* 
#*-----------------------------------------------*


data_18 <- subset(data_18, OECD == 1)


length(unique(data_18$CNT)) #37 countries  - must change to 30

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

### 2018 Countries (removed LVA, CHL, EST, ISR, SVN)
# "AUS" "AUT" "BEL" "CAN" 
# *"CHL"* *"COL"* "CZE" "DNK" 
# *"EST"* "FIN" "FRA" "DEU" 
# "GRC" "HUN" "ISL" "IRL"
# *"ISR"* "ITA" "JPN" "KOR" 
# *"LVA"* *"LTU"* "LUX" "MEX" 
# "NLD" "NZL" "NOR" "POL" 
# "PRT" "SVK" *"SVN"* "ESP"
# "SWE" "CHE" "TUR" "GBR" "USA"

#New added countries are COL & LTU apart from LVA, CHL, EST, ISR, SVN, remove these

data_18 <- subset(data_18, CNT != "CHL" & 
                    CNT != "EST" &
                    CNT != "ISR" &
                    CNT != "SVN" &
                    CNT != "LVA" &
                    CNT != "COL" &
                    CNT != "LTU")

length(unique(data_18$CNT))

#*-----------------------------------------------*
#* 3. Socio-economic status variables -----------* 
#*-----------------------------------------------*

#*------> Parental Education

#Cleaning all three variables & if no difference in modeling, will exclude mother and father individual values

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
summary(data_18$FISCED)
summary(data_18$MISCED)
summary(data_18$HISCED)


data_18$Father_Degree <- ifelse(data_18$FISCED == 6, 1, 0)
data_18$Mother_Degree <- ifelse(data_18$MISCED == 6, 1, 0)
data_18$Parent_Degree <- ifelse(data_18$HISCED == 6, 1, 0)


#Missing data
sum(is.na(data_18$FISCED)) / length(data_18$FISCED) * 100 #7.03% missing values
sum(is.na(data_18$MISCED)) / length(data_18$MISCED) * 100 #4.41%missing values
sum(is.na(data_18$HISCED)) / length(data_18$HISCED) * 100 #3.03% missing values



#*------> Index of Socio-Economic and Cultural Status

#Create categorical quintiles for ESCS
# National quintiles column is categorical split of data into 5 groups within each country

summary(data_18$ESCS)
#min -7.60
#max 4.037

#Create National Quintiles

data_18$ESCS_NQ <- NA
for(i in unique(data_18$CNT)){ # loop across all unique group indices
  oo <- which(data_18$CNT == i) # choose subsample of group equal index g
  data_18$ESCS_NQ[oo] <- xtile(data_18$ESCS[oo], # xtiles on variables with index for group==g
                               n = 5,
                               wt = data_18$W_FSTUWT[oo])
}

#Create binary variables for highest and lowest percentiles
data_18$lower20 <- ifelse(data_18$ESCS_NQ == 1, 1, 0)
data_18$upper20 <- ifelse(data_18$ESCS_NQ == 5, 1, 0)


#*-----------------------------------------------*
#* 4. Demographic variable ----------------------* 
#*-----------------------------------------------*

#*------> Immigrant Status

summary(data_18$IMMIG)

#*Currently coded as numeric variables:
#* 1 Native students
#* 2 Second-Generation students
#* 3 First-Generation students

data_18$Immigrant_Status <- ifelse(data_18$IMMIG == 2 | data_18$IMMIG == 3, 1, 0)

#*------> Gender

#First make numeric
summary(data_18$ST004D01T)

#* Currently coded as numeric variables:
#* 1 Female
#* 2 Male

data_18$Female <- ifelse(data_18$ST004D01T == 1, 1, 0)


#*-----------------------------------------------*
#* 5. Educational aspirations variable ----------* 
#*-----------------------------------------------*

data_18$uni_asp <- ifelse(data_18$ST225Q06HA == 1, 1, 0)

summary(data_18$ST225Q05HA)
summary(data_18$ST225Q06HA)


#Education aspirations here is only coded as separate numeric variables ST225Q0[1-6]HA
#Each is coded as numeric variables:
# 0 Not checked
# 1 Checked 
#ST225Q05HA is ISCED level 5B and ST225Q06HA is ISCED level 5A or 6

table(data_18$ST225Q05HA)
table(data_18$ST225Q06HA)

#INCLUDING VOCATIONAL ASP

#data_18$asp <- NA
#data_18$asp <- ifelse((is.na(data_18$ST225Q05HA) == TRUE & data_18$ST225Q06HA == 0) |
#                      (is.na(data_18$ST225Q06HA) == TRUE & data_18$ST225Q05HA == 0), 0, data_18$asp)
#data_18$asp <- ifelse(data_18$ST225Q05HA == 1, 1, data_18$asp)
#data_18$asp <- ifelse(data_18$ST225Q06HA == 1, 2, 0)


table(data_18$CNT[data_18$uni_asp == 0])


#Did all countries have respondents for vocational in 2018?
#table(data_18$CNT[data_18$asp == 1])
# AUS   AUT   BEL   CAN   CHE   CZE   DEU   DNK   ESP   FRA   GBR   HUN   IRL   ISL 
# 1745  1368  3157  9211  1361  1261   327   876 10282  2914  3400   633  2443  1018
# ITA   JPN   KOR   LUX   MEX   NOR   NZL   POL   PRT   SVK   SWE   TUR   USA 
# 1395  1421  1419  1302 2949  3011  2081   265  1063  1898  1911   844  1998 


#table(data_18$CNT[data_18$asp == 2])

# AUS   AUT   BEL   CAN   CHE   CZE   DEU   DNK   ESP   FIN   FRA   GBR   GRC   HUN   IRL   ISL   ITA   JPN 
# 7723  2306  3704 14608  2104  4378  1436  3854 21186  3489  3580  6550  4793  2388  3170  1443  6044  3501 
# KOR   LUX   MEX   NLD   NOR   NZL   POL   PRT   SVK   SWE   TUR   USA 
# 5226  2507  4294  2645  1648  3181  3127  3570  3213  2558  5714  3816 


#*****For descriptive statistics later
#data_18$perc_tert <- length(data_18$cnt[data_18$Uni_Asp == 1]) / length(data_18$Uni_Asp)



#*-----------------------------------------------*
#* 6. Vocational v. General variable ------------* 
#*-----------------------------------------------*


summary(data_18$ISCEDD)
summary(data_18$ISCEDO)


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


data_18$Voc_School <- ifelse(data_18$ISCEDD == 2 | data_18$ISCEDD == 3 | 
                               data_18$ISCEDO == 2 | data_18$ISCEDO == 3, 1, 0)

#Check this just in case
head(data_18$Voc_School)
head(data_18$ISCEDO)
head(data_18$ISCEDD)

#***** Vocational adjustments based on PROGN
# reference: 
# Chmielewski, A. K. (2017). Social Inequality in Educational Transitions 
# under Different Types of Secondary School Curricular Differentiation. 
# In I. Schoon & R. K. Silbereisen (Eds.), Pathways to Adulthood: Educational 
# Opportunities, Motivation and Attainment in Times of Social Change (pp. 51-72). 
# London: UCL IoE Press.


data_18$Voc_School <- ifelse(data_18$CNT == "AUT" & data_18$PROGN == "00400001", 1, data_18$Voc_School)
data_18$Voc_School <- ifelse(data_18$CNT == "CHE" & data_18$PROGN == "07560002", 1, data_18$Voc_School)
data_18$Voc_School <- ifelse(data_18$CNT == "DEU" &
                               data_18$PROGN == "02760001" | 
                               data_18$PROGN == "02760002" |
                               data_18$PROGN == "02760003" |
                               data_18$PROGN == "02760008" |
                               data_18$PROGN == "02760009" | 
                               data_18$PROGN == "02760012" |
                               data_18$PROGN == "02760013" |
                               data_18$PROGN == "02760014" |
                               data_18$PROGN == "02760015" , 1, data_18$Voc_School)

data_18$Voc_School <- ifelse(data_18$CNT == "GBR" & data_18$PROGN == "08270001" | data_18$PROGN == "08280001", 0, data_18$Voc_School)
data_18$Voc_School <- ifelse(data_18$CNT == "IRL" & data_18$PROGN == "03720002", 0, data_18$Voc_School)
data_18$Voc_School <- ifelse(data_18$CNT == "IRL" & data_18$PROGN == "03720005", 1, data_18$Voc_School)
data_18$Voc_School <- ifelse(data_18$CNT == "LUX" & data_18$PROGN == "04420001" | data_18$PROGN == "04420002", 1, data_18$Voc_School)
data_18$Voc_School <- ifelse(data_18$CNT == "MEX" & data_18$PROGN == "04840002", 1, data_18$Voc_School)
data_18$Voc_School <- ifelse(data_18$CNT == "NLD" & data_18$PROGN == "05280006" |  data_18$PROGN == "05280007", 1, data_18$Voc_School)
data_18$Voc_School <- ifelse(data_18$CNT == "SVK" & data_18$PROGN == "07030006", 1, data_18$Voc_School)

# Checks
# table(data_18$Voc_School[data_18$CNT == "LUX"])
# data_18$Voc_School[which(data_18$CNT == "GBR" & data_18$PROGN == "08280001")]
# data_18$Voc_School[which(data_18$CNT == "CHE" & data_18$PROGN == "07560002")]

#*-----------------------------------------------*
#* 7. Check School & Student IDs Numeric ---------* 
#*-----------------------------------------------*

class(data_18$CNTSCHID)
class(data_18$CNTSTUID) 

#*-----------------------------------------------*
#* 8. Year Variable -----------------------------* 
#*-----------------------------------------------*

data_18$year <- "2018"

#*-----------------------------------------------*
#* 9. Include cleaned needed variables ----------* 
#*-----------------------------------------------*

#First make all variable names lowercse
colnames(data_18) <- tolower(colnames(data_18))

#Subset to new cleaned df 
pisa_18 <- data_18 %>% dplyr::select(cnt, oecd, mother_degree, father_degree, 
                              parent_degree, escs, escs_nq, lower20, upper20,
                              female, immigrant_status, uni_asp, voc_school, progn, 
                              pv1math, pv2math, pv3math, pv4math, pv5math, pv6math, 
                              pv7math, pv8math, pv9math, pv10math, pv1read, 
                              pv2read, pv3read, pv4read, pv5read, pv6read, 
                              pv7read, pv8read, pv9read, pv10read, pv1scie, 
                              pv2scie, pv3scie, pv4scie, pv5scie, pv6scie, 
                              pv7scie, pv8scie, pv9scie, pv10scie, w_fstuwt, senwt,
                              wvarstrr, starts_with('w_fsturwt'), cntschid, cntstuid, 
                              stratum, year)

#View(pisa_18)

#*-----------------------------------------------*
#* 10. Save cleaned dataframe as new file -------* 
#*-----------------------------------------------*

write.csv(pisa_18, "~/Desktop/Folders/EDU_EXP/data/clean_data/PISA2018.csv", row.names=FALSE)

