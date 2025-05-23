#*-----------------------------------------------*
#* KK created 07 / 11 / 2022 --------------------*
#* KK updated 23 / 05 / 2025 --------------------* 
#*-----------------------------------------------*

#This R-script recodes key variables in PISA 2003

#Kirtana Working Directory
setwd("~/Desktop/Folders/EDU_EXP/data/PISA")

#*-----------------------------------------------*
#* Libraries ---------------------------------* 
#*-----------------------------------------------*

library("haven")
require(haven)
library(dplyr)
library(plyr)
require(plyr)
library(insight)
library(intsvy)
library(stargazer)
library(statar)

#*-----------------------------------------------*
#* 1. Open Data ---------------------------------* 
#*-----------------------------------------------*

df_03 <- read_sas('PISA2003/PISA2003.sas7bdat')

#Get variable labels
# pisa.var.label(folder = "~/OneDrive - University College London/Dissertation/Dissertation Data/PISA2003", 
#                student.file="", name="PISA 2003 variable labels", output= getwd())
# ##DIDN'T WORK

#Subset data to needed variables
data_03 <- df_03 %>% dplyr::select(cnt, OECD, MISCED, FISCED, HISCED, PARED, 
                                    HEDRES, ESCS, ST03Q01, IMMIG, SISCED, ProgN, 
                                    ISCEDD, ISCEDL, ISCEDO, pv1math, pv2math, 
                                    pv3math, pv4math, pv5math, pv1read, pv2read, 
                                    pv3read, pv4read, pv5read, pv1scie, pv2scie, 
                                    pv3scie, pv4scie, pv5scie, SCHOOLid, 
                                    STIDSTD, STRATUM, w_fstuwt, CNTFAC1, CNTFAC2,
                                   WVARSTRR, starts_with('W_FSTR'))


#*-----------------------------------------------*
#* 2. Calculate Senate Weights ------------------* 
#*-----------------------------------------------*

data_03 = data_03 %>% dplyr::group_by(cnt) %>% dplyr::mutate(cnt_pop = sum(w_fstuwt, na.rm = TRUE))

data_03$SENWT = data_03$w_fstuwt/data_03$cnt_pop*5000

#*-----------------------------------------------*
#* 2. Keep OECD Countries only ------------------* 
#*-----------------------------------------------*

data_03 <- subset(data_03, OECD == 1)

#length(unique(data_03$cnt)) #30 countries

#*"AUS" "AUT" "BEL" "CAN" 
#*"CZE" "DNK" "FIN" "FRA" 
#*"DEU" "GRC" "HUN" "ISL"
#*"IRL" "ITA" "JPN" "KOR" 
#*"LUX" "MEX" "NLD" "NZL" 
#*"NOR" "POL" "PRT" "SVK"
#*"ESP" "SWE" "CHE" "TUR" 
#*"GBR" "USA"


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
data_03$Father_Degree <- ifelse(data_03$FISCED == 6, 1, 0)
data_03$Mother_Degree <- ifelse(data_03$MISCED == 6, 1, 0)
data_03$Parent_Degree <- ifelse(data_03$HISCED == 6, 1, 0)


#Missing data
sum(is.na(data_03$FISCED)) / length(data_03$FISCED) * 100 #7.60% missing values
sum(is.na(data_03$MISCED)) / length(data_03$MISCED) * 100 #4.74%missing values
sum(is.na(data_03$HISCED)) / length(data_03$HISCED) * 100 #3.60% missing values



#*------> Index of Socio-Economic and Cultural Status

#Create categorical quintiles for ESCS
# National quintiles column is categorical split of data into 5 groups within each country


#summary(data_03$ESCS)

#min(na.omit(data_03$ESCS))
#max is 2.96
#min is -4.61
#sum(is.na(data_03$ESCS)) / length(data_03$ESCS) * 100 #1.66

#Create National Quintiles

data_03$ESCS_NQ <- NA
for(i in unique(data_03$cnt)){ # loop across all unique group indices
  oo <- which(data_03$cnt == i) # choose sub sample of group equal index g
  data_03$ESCS_NQ[oo] <- xtile(data_03$ESCS[oo], # xtiles on variables with index for group==g
                       n = 5,
                       wt = data_03$w_fstuwt[oo])
}
#Note that 1 is lowest quintile and 5 is highest quintile

#Create binary variables for highest and lowest percentiles
data_03$lower20 <- ifelse(data_03$ESCS_NQ == 1, 1, 0)
data_03$upper20 <- ifelse(data_03$ESCS_NQ == 5, 1, 0)

#*-----------------------------------------------*
#* 4. Demographic variable ----------------------* 
#*-----------------------------------------------*

#*------> Immigrant Status

#*Currently coded as numeric variables:
#* 1 Native students
#* 2 First-Generation students
#* 3 Non-native students
#* 9 Missing

summary(data_03$IMMIG)
data_03$Immigrant_Status <- ifelse(data_03$IMMIG == 2 | data_03$IMMIG == 3, 1, 0)

#*------> Gender

#* Currently coded as numeric variables:
#* 1 Female
#* 2 Male

summary(data_03$ST03Q01)
data_03$Female <- ifelse(data_03$ST03Q01 == 1, 1, 0)

#*-----------------------------------------------*
#* 5. Educational aspirations variable ----------* 
#*-----------------------------------------------*

class(data_03$SISCED)
# 0 - ISCED 1
# 1 - ISCED 2
# 2 - ISCED 3B, C
# 3 - ISCED 3A, ISCED 4
# 4 - ISCED 5B
# 5 - ISCED 5A, 6
# 9 - Missing
summary(data_03$SISCED)

data_03$uni_asp <- ifelse(data_03$SISCED == 5, 1, 0)

#data_03$asp <- ifelse(data_03$SISCED == 5, 2, 0)
#data_03$asp <- ifelse(data_03$SISCED == 4, 1, data_03$Asp)

#summary(data_03$Asp)

#Did all countries have respondents for vocational in 2003?
#table(data_03$cnt[data_03$Asp == 1])

# AUS  AUT  BEL  CAN  CHE  CZE  DEU  DNK  ESP  FRA  GBR  GRC  HUN  IRL  ISL  ITA  JPN  KOR  LUX  MEX  NOR  NZL 
# 1017  724 1935 4971  594  626   82  745 1373  685  746  908  411  540  515  642 1014  936  502 4641 1190  593 
# POL  SVK  SWE  TUR  USA 
# 603  404 1122  465  643 

#table(data_03$cnt[data_03$Asp == 2])

# AUS   AUT   BEL   CAN   CHE   CZE   DEU   DNK   ESP   FIN   FRA   GBR   GRC   HUN   IRL   ISL   ITA   JPN 
# 7646  1142  2935 16940  1420  2653   876  1033  5416  2916  1404  3401  2880  2491  2049  1193  5504  2314 
# KOR   LUX   MEX   NLD   NOR   NZL   POL   PRT   SVK   SWE   TUR   USA 
# 4206  1578 16733  1656  1021  1757  1308  2289  3259  1500  3760  3468 


#*****For descriptive statistics later
#data_03$perc_tert <- length(data_03$cnt[data_03$SISCED == "5"]) / length(data_03$SISCED)


#*-----------------------------------------------*
#* 6. Vocational v. General variable ------------* 
#*-----------------------------------------------*

#ISCED Designation
# 1 A
# 2 B
# 3 C
# 4 M

# ISCED Orientation
# 1 General
# 2 Pre-Vocational
# 3 Vocational

summary(data_03$ISCEDD)
summary(data_03$ISCEDO)
data_03$Voc_School <- NA
data_03$Voc_School <- ifelse(data_03$ISCEDD == 2 | data_03$ISCEDD == 3 | data_03$ISCEDO == 2 | data_03$ISCEDO == 3, 1, 0)

# Checks
# head(data_03$Voc_School)
# head(data_03$ISCEDO)
# head(data_03$ISCEDD)

#***** Vocational adjustments based on PROGN
# reference: 
# Chmielewski, A. K. (2017). Social Inequality in Educational Transitions 
# under Different Types of Secondary School Curricular Differentiation. 
# In I. Schoon & R. K. Silbereisen (Eds.), Pathways to Adulthood: Educational 
# Opportunities, Motivation and Attainment in Times of Social Change (pp. 51-72). 
# London: UCL IoE Press.


data_03$Voc_School <- ifelse(data_03$cnt == "AUT" & data_03$ProgN == "040002" | data_03$ProgN == "040004", 1, data_03$Voc_School)
data_03$Voc_School <- ifelse(data_03$cnt == "CHE" & data_03$ProgN == "756002", 1, data_03$Voc_School)
data_03$Voc_School <- ifelse(data_03$cnt == "DEU" &
         data_03$ProgN == "276001" | 
         data_03$ProgN == "276002" |
         data_03$ProgN == "276003" |
         data_03$ProgN == "276006" |
         data_03$ProgN == "276010" | 
         data_03$ProgN == "276011" |
         data_03$ProgN == "276012", 1, data_03$Voc_School)

data_03$Voc_School <- ifelse(data_03$cnt == "GBR" & data_03$ProgN == "826102", 0, data_03$Voc_School)
data_03$Voc_School <- ifelse(data_03$cnt == "IRL" & data_03$ProgN == "372002", 0, data_03$Voc_School)
data_03$Voc_School <- ifelse(data_03$cnt == "IRL" & data_03$ProgN == "372005", 1, data_03$Voc_School)
data_03$Voc_School <- ifelse(data_03$cnt == "LUX" & data_03$ProgN == "442001", 1, data_03$Voc_School)
data_03$Voc_School <- ifelse(data_03$cnt == "MEX" & data_03$ProgN == "484003", 1, data_03$Voc_School)
data_03$Voc_School <- ifelse(data_03$cnt == "NLD" & data_03$ProgN == "528007" |  data_03$ProgN == "528008", 1, data_03$Voc_School)
data_03$Voc_School <- ifelse(data_03$cnt == "CAN" | 
                               data_03$cnt == "DNK" |
                               data_03$cnt == "NZL" |
                               data_03$cnt == "USA", 0, data_03$Voc_School)

# Checks
# table(data_03$Voc_School[data_03$cnt == "DEU"])
# length(data_03$Voc_School[which(data_03$cnt == "CHE" & data_03$ProgN == "040002")])
# length(data_03$Voc_School[which(data_03$cnt == "CHE" & data_03$ProgN == "040004")])



#*-----------------------------------------------*
#* 7. Make School & Student IDs Numeric ---------* 
#*-----------------------------------------------*

data_03$CNTSCHID <- as.numeric(data_03$SCHOOLid)
data_03$CNTSTUID <- as.numeric(data_03$STIDSTD)

#*-----------------------------------------------*
#* 8. Year Variable -----------------------------* 
#*-----------------------------------------------*

data_03$year <- "2003"

#*-----------------------------------------------*
#* 9. Include cleaned needed variables ----------* 
#*-----------------------------------------------*

#First make all variable names lowercse
colnames(data_03) <- tolower(colnames(data_03))

#Subset to new cleaned df 
pisa_03 <- data_03 %>% dplyr::select(cnt, oecd, mother_degree, father_degree, 
                              parent_degree, escs, escs_nq, lower20, upper20, 
                              female, immigrant_status, uni_asp, voc_school, progn, pv1math, 
                              pv2math, pv3math, pv4math, pv5math, pv1read, 
                              pv2read, pv3read, pv4read, pv5read, pv1scie, 
                              pv2scie, pv3scie, pv4scie, pv5scie, w_fstuwt, senwt, wvarstrr, 
                              starts_with('w_fstr'), cntschid, cntstuid, stratum, year)

#*-----------------------------------------------*
#* 10. Save cleaned dataframe as new file -------* 
#*-----------------------------------------------*

write.csv(pisa_03, "~/Desktop/Folders/EDU_EXP/data/clean_data/PISA2003.csv", row.names=FALSE)


