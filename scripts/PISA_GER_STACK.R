#*-----------------------------------------------*
#* KK created 27 / 07 / 2023 --------------------*
#* KK updated 20 / 01 / 2024 --------------------* 
#*-----------------------------------------------*

#This R-script stacks the PISA 2003, 2015, 2018 data and prepares it for analysis

#Kirtana Working Directory
setwd("~/Desktop/Folders/EDU_EXP/data/clean_data")

#*-----------------------------------------------*
#* Libraries ---------------------------------* 
#*-----------------------------------------------*

library(tidyverse)
library(intsvy)
library(sjmisc)

#*-----------------------------------------------*
#* 1. Open Data ----------------------------------* 
#*-----------------------------------------------*

pisa_2003 <- read.csv("PISA2003.csv")
pisa_2015 <- read.csv("PISA2015.csv")
pisa_2018 <- read.csv("PISA2018.csv")

enrol <- read.csv("GER_CC.csv")

#*-----------------------------------------------*
#* 2. Set Country IDs ---------------------------* 
#*-----------------------------------------------*

# #*--------------- Set IDs
# 
# pisa_2003 <- pisa_2003 %>%
#   group_by(cnt) %>%
#   dplyr::mutate(id = cur_group_id())
# 
# pisa_2015 <- pisa_2015 %>%
#   group_by(cnt) %>%
#   dplyr::mutate(id = cur_group_id())
# 
# pisa_2018 <- pisa_2018 %>%
#   group_by(cnt) %>%
#   dplyr::mutate(id = cur_group_id())


#*-----------------------------------------------*
#* 3. Make PV Average Column --------------------* 
#*-----------------------------------------------*

#*--------------- Take Means

#2003
pisa_2003$pv_math_ability <- (pisa_2003$pv1math+pisa_2003$pv2math+pisa_2003$pv3math+pisa_2003$pv4math+pisa_2003$pv5math)/5
pisa_2003$pv_read_ability <- (pisa_2003$pv1read+pisa_2003$pv2read+pisa_2003$pv3read+pisa_2003$pv4read+pisa_2003$pv5read)/5
pisa_2003$pv_sci_ability <- (pisa_2003$pv1scie+pisa_2003$pv2scie+pisa_2003$pv3scie+pisa_2003$pv4scie+pisa_2003$pv5scie)/5

#2015
pisa_2015$pv_math_ability <- (pisa_2015$pv1math+pisa_2015$pv2math+pisa_2015$pv3math+pisa_2015$pv4math+pisa_2015$pv5math+
                                pisa_2015$pv6math+pisa_2015$pv7math+pisa_2015$pv8math+pisa_2015$pv9math+pisa_2015$pv10math)/10

pisa_2015$pv_read_ability <- (pisa_2015$pv1read+pisa_2015$pv2read+pisa_2015$pv3read+pisa_2015$pv4read+pisa_2015$pv5read+
                                pisa_2015$pv6read+pisa_2015$pv7read+pisa_2015$pv8read+pisa_2015$pv9read+pisa_2015$pv10read)/10

pisa_2015$pv_sci_ability <- (pisa_2015$pv1scie+pisa_2015$pv2scie+pisa_2015$pv3scie+pisa_2015$pv4scie+pisa_2015$pv5scie+
                               pisa_2015$pv6scie+pisa_2015$pv7scie+pisa_2015$pv8scie+pisa_2015$pv9scie+pisa_2015$pv10scie)/10

#2018
pisa_2018$pv_math_ability <- (pisa_2018$pv1math+pisa_2018$pv2math+pisa_2018$pv3math+pisa_2018$pv4math+pisa_2018$pv5math+
                                pisa_2018$pv6math+pisa_2018$pv7math+pisa_2018$pv8math+pisa_2018$pv9math+pisa_2018$pv10math)/10

pisa_2018$pv_read_ability <- (pisa_2018$pv1read+pisa_2018$pv2read+pisa_2018$pv3read+pisa_2018$pv4read+pisa_2018$pv5read+
                                pisa_2018$pv6read+pisa_2018$pv7read+pisa_2018$pv8read+pisa_2018$pv9read+pisa_2018$pv10read)/10

pisa_2018$pv_sci_ability <- (pisa_2018$pv1scie+pisa_2018$pv2scie+pisa_2018$pv3scie+pisa_2018$pv4scie+pisa_2018$pv5scie+
                               pisa_2018$pv6scie+pisa_2018$pv7scie+pisa_2018$pv8scie+pisa_2018$pv9scie+pisa_2018$pv10scie)/10


#*-----------------------------------------------*
#* 4. Other Pre-Cleaning ------------------------* 
#*-----------------------------------------------*

#*--------------- Rename BRR replicate column in PISA 2003

pisa_2003 <- pisa_2003 %>% 
  dplyr::rename_at(vars(starts_with('w_fstr')), list(~sub('w_fstr', 'w_fsturwt', .)))


#*--------------- Organize columns prior to stacking (remove all plausible values)

pisa_2003 <- pisa_2003 %>% dplyr::select(year, cnt, uni_asp, 
                                         mother_degree, father_degree, 
                                         parent_degree, escs, escs_nq, lower20, 
                                         upper20, female, immigrant_status, 
                                         voc_school, pv_math_ability, pv_read_ability, 
                                         pv_sci_ability, 
                                         pv1math, pv2math, pv3math, pv4math, pv5math, 
                                         pv1read, pv2read, pv3read, pv4read, pv5read,
                                         pv1scie, pv2scie, pv3scie, pv4scie, pv5scie,
                                         cntschid, cntstuid, stratum, w_fstuwt, senwt, wvarstrr, 
                                         starts_with('w_fsturwt'))

pisa_2015 <- pisa_2015 %>%  dplyr::select(year, cnt, uni_asp, 
                                          mother_degree, father_degree, 
                                          parent_degree, escs, escs_nq, lower20, 
                                          upper20, female, immigrant_status, 
                                          voc_school, pv_math_ability, pv_read_ability, 
                                          pv_sci_ability,
                                          pv1math, pv2math, pv3math, pv4math, pv5math, 
                                          pv1read, pv2read, pv3read, pv4read, pv5read,
                                          pv1scie, pv2scie, pv3scie, pv4scie, pv5scie,
                                          cntschid, cntstuid, stratum, w_fstuwt, senwt, wvarstrr, 
                                          starts_with('w_fsturwt'))

pisa_2018 <- pisa_2018 %>% dplyr::select(year, cnt, uni_asp, 
                                         mother_degree, father_degree, 
                                         parent_degree, escs, escs_nq, lower20, 
                                         upper20, female, immigrant_status, 
                                         voc_school, pv_math_ability, pv_read_ability, 
                                         pv_sci_ability,
                                         pv1math, pv2math, pv3math, pv4math, pv5math, 
                                         pv1read, pv2read, pv3read, pv4read, pv5read,
                                         pv1scie, pv2scie, pv3scie, pv4scie, pv5scie,
                                         cntschid, cntstuid, stratum, w_fstuwt, senwt, wvarstrr, 
                                         starts_with('w_fsturwt'))

#*-----------------------------------------------*
#* 5. Stack Datasets ----------------------------* 
#*-----------------------------------------------*

#Change stratum from 2003 to character type (this had integers and other had character/integer combos)
pisa_2003$stratum = as.character(pisa_2003$stratum)

#Stack PISA datasets
pisa_df <- rbind(pisa_2003, pisa_2015, pisa_2018)



#Merge with OECD Tertiary Data

tertedu_exp <- merge(enrol, pisa_df, by = c("cnt", "year"), all.x = T)

#*-----------------------------------------------*
#* 6. Create PV levels --------------------------* 
#*-----------------------------------------------*

#Check if any countries don't properly have years of data
print(pisa_df %>% group_by(cnt, year, uni_asp) %>% tally(), n = 300)
print(enrol %>% group_by(cnt, year) %>% tally(), n = 100)

#Remove Finland (suspicious data noted by literature) and Slovakia (doesn't have any non-nan 2015 data)
tertedu_exp = tertedu_exp[tertedu_exp$cnt != 'FIN',]
tertedu_exp = tertedu_exp[tertedu_exp$cnt != 'SVK',]

#*-----------------------------------------------*
#* 7. Create PV levels --------------------------* 
#*-----------------------------------------------*

#*------ Cutpoints ------*
#*Although some mid cut-off points are different, the groupings below are the same
# 
# 2003 cutpoints found based on the following
# https://www.oecd.org/education/school/programmeforinternationalstudentassessmentpisa/34002454.pdf
# https://www.oecd-ilibrary.org/docserver/9789264040014-7-en.pdf?expires=1675857713&id=id&accname=guest&checksum=89A62F6CC9B535C3902F1ED22819D9ED
# Science cut-off only avail from 2006 https://www.oecd.org/pisa/data/42025182.pdf
# 2009-2018 cutpoints based on the following - all the same splits
# https://www.oecd.org/pisa/pisaproducts/48852548.pdf
# https://nces.ed.gov/surveys/pisa/pisa2015/pisa2015highlights_8f.asp
# https://www.oecd.org/pisa/data/pisa2018technicalreport/PISA2018%20TecReport-Ch-15-Proficiency-Scales.pdf


##*-- Math

# Levels 5 & 6 - 607+
# Levels 2, 3, 4 - 420-607
# Levels 1 and sub - below 420



tertedu_exp$math_ability <- ifelse(tertedu_exp$pv_math_ability < 420, "low",
                                   ifelse(tertedu_exp$pv_math_ability >= 607, "high", "middle"))



##*-- Reading

# Levels 5 & 6 - 625.6+
# Levels 2, 3, 4 - 407.5-625.6
# Levels 1 and sub - below 407.5

tertedu_exp$read_ability <- ifelse(tertedu_exp$pv_read_ability < 407.5, "low",
                                   ifelse(tertedu_exp$pv_read_ability >= 625.6, "high", "middle"))


##*-- Science
# Levels 5 & 6 - 633.3+
# Levels 2, 3, 4 - 409.5-633.3
# Levels 1 and sub - below 409.5


tertedu_exp$sci_ability <- ifelse(tertedu_exp$pv_sci_ability < 409.5, "low",
                                  ifelse(tertedu_exp$pv_sci_ability >= 633.3, "high", "middle"))



#*-----------------------------------------------*
#* 8. Select Columns ----------------------------* 
#*-----------------------------------------------*

names(tertedu_exp)[names(tertedu_exp) == "cnt.x"] <- "cnt"


#Select columns
tertedu_exp_cc <- tertedu_exp %>% dplyr::select(year, id, cnt, uni_asp, 
                                                   prop_ter, cnt_exp, cnt_exp_gp, 
                                                   mother_degree, father_degree, 
                                                   parent_degree, escs_nq, lower20, 
                                                   upper20, female, immigrant_status, 
                                                   voc_school, math_ability, read_ability, 
                                                   sci_ability, escs, pv_math_ability, pv_read_ability, 
                                                   pv_sci_ability, 
                                                   pv1math, pv2math, pv3math, pv4math, pv5math, 
                                                   pv1read, pv2read, pv3read, pv4read, pv5read,
                                                   pv1scie, pv2scie, pv3scie, pv4scie, pv5scie,
                                                   cntschid, cntstuid, stratum, w_fstuwt, senwt, wvarstrr, 
                                                   starts_with('w_fsturwt'))


#*-----------------------------------------------*
#* 9. Save cleaned dataframe as new file -------* 
#*-----------------------------------------------*

write.csv(tertedu_exp_cc, "final_data/tertenrol_exp_cc.csv", row.names=FALSE)

