#*-----------------------------------------------*
#* KK created 07 / 11 / 2022 --------------------*
#* KK updated 20 / 01 / 2024 --------------------* 
#*-----------------------------------------------*

#This R-script creates the OECD dependent variables for analysis 

#Kirtana Working Directory
setwd("~/Desktop/EDU_EXP/data/UNESCO")

#*-----------------------------------------------*
#* Libraries ---------------------------------* 
#*-----------------------------------------------*

library(tidyverse)
library(sjmisc)

#*-----------------------------------------------*
#* 1. Open Data ---------------------------------* 
#*-----------------------------------------------*


#Load tertiary educational attainment
enrol = read.csv("unesco_tertiary.csv")
pop = read.csv("unesco_school_age.csv")


#*-----------------------------------------------*
#* 2. Subset to Match PISA Data by CNT & Year----* 
#*-----------------------------------------------*

#Subset population dataset
pop_ter = pop[pop$Indicator == "School age population, tertiary education, both sexes (number)",] 


enrol_cols = enrol %>% dplyr::select("LOCATION", 'Country', "Time",  "Value")
pop_cols = pop_ter %>% dplyr::select("LOCATION", 'Country', "Time",  "Value")

enrol_cnt <- subset(enrol_cols, LOCATION %in% c("AUS", "AUT", "BEL", "CAN", 
                                                 "CZE", "DNK", "FIN", "FRA", 
                                                 "DEU", "GRC", "HUN", "ISL",
                                                 "IRL", "ITA", "KOR", 
                                                 "LUX", "MEX", "NLD", "NZL", 
                                                 "NOR", "POL", "PRT", "SVK",
                                                 "ESP", "SWE", "CHE", "TUR", 
                                                 "GBR", "USA"))

pop_cnt <- subset(pop_cols, LOCATION %in% c("AUS", "AUT", "BEL", "CAN", 
                                                "CZE", "DNK", "FIN", "FRA", 
                                                "DEU", "GRC", "HUN", "ISL",
                                                "IRL", "ITA", "KOR", 
                                                "LUX", "MEX", "NLD", "NZL", 
                                                "NOR", "POL", "PRT", "SVK",
                                                "ESP", "SWE", "CHE", "TUR", 
                                                "GBR", "USA"))

#Add the ISCED 5 and 6 values
# enrol_5 = enrol_cnt[enrol_cnt$Indicator == "Enrolment in tertiary education, ISCED 5 programmes, both sexes (number)",] 
# enrol_6 = enrol_cnt[enrol_cnt$Indicator == "Enrolment in tertiary education, ISCED 6 programmes, both sexes (number)",]
# 
# enrol_full = merge(enrol_5, enrol_6, by = c("LOCATION", 'Country', "Time"), )
# enrol_add = enrol_full %>% 
#   select(-c("Indicator.x", "Indicator.y", "Value.x", "Value.y")) %>%
#   mutate(Value = Value.x + Value.y)


#Subset to years
enrol_yr = subset(enrol_cnt, Time %in% c(2003, 2007, 2015, 2016, 2018))

pop_yr = subset(pop_cnt, Time %in% c(2003, 2015, 2018))

#Create percentages
enrol_full = merge(enrol_yr, pop_yr, by = c("LOCATION", 'Country', "Time"), suffixes = c('_enrol', '_pop'))
enrol_prop = enrol_full %>% 
  mutate(Value = Value_enrol/Value_pop)  %>%
  dplyr::select(-c('Value_enrol', 'Value_pop'))

enrol_cc = enrol_prop[is.na(enrol_prop$Value) == F,]

check_nan = enrol_cc %>% group_by(LOCATION, Time)
table(check_nan$Time)

enrol_cc[!(unique(enrol_cc[enrol_cc$Time == 2018,]$LOCATION) %in% unique(enrol_cc[enrol_cc$Time == 2015,]$LOCATION)),]
#Greece

#Subset to just countries with all values

#In 2003 but not others
cnt_list = unique(enrol_cc[enrol_cc$Time == 2003,]$LOCATION)
enrol_cc_2003 = enrol_cc[(enrol_cc$LOCATION %in% cnt_list),]

#In 2018 but not in 2015
index = which(unique(enrol_cc[enrol_cc$Time == 2018,]$LOCATION) %in% unique(enrol_cc[enrol_cc$Time == 2015,]$LOCATION) == F)
missing_cnt = unique(enrol_cc[enrol_cc$Time == 2018,]$LOCATION)[index]
enrol_cc = enrol_cc_2003[enrol_cc_2003$LOCATION != missing_cnt,]
enrol_cc

#Temporary wsrite-out for graph
#write.csv(enrol_cnt, "~/OneDrive - University College London/Diss_Paper/modeling_files/Recoded Data/Enrolment_Clean.csv", row.names=FALSE)

#Missing flags
#enrol_cnt = enrol_cnt %>% mutate(missing_flag = ifelse(prop_ter == 0, 1, 0))

#*-----------------------------------------------*
#* 4. Imputation with Average Changes -----------* 
#*-----------------------------------------------*

#Get data from this in just year 2007
# grad <- read.csv("~/OneDrive - University College London/Diss_Paper/tertiarygrad_OECD.csv")
# 
# #Rename & keep needed columns
# grad_data <- grad %>% 
#   dplyr::rename(cnt = LOCATION, year = TIME, prop_ter = Value) %>%
#   dplyr::select(cnt, year, prop_ter)
# 
# 
# grad_df <- subset(grad_data, cnt %in% c("AUS", "AUT", "BEL", "CAN", 
#                                                  "CZE", "DNK", "FIN", "FRA", 
#                                                  "DEU", "GRC", "HUN", "ISL",
#                                                  "IRL", "ITA", "KOR", 
#                                                  "LUX", "MEX", "NLD", "NZL", 
#                                                  "NOR", "POL", "PRT", "SVK",
#                                                  "ESP", "SWE", "CHE", "TUR", 
#                                                  "GBR", "USA", "OAVG") 
#                                 & year %in% c("2007"))
# 
# 
# #Impute countries without data using graduate rates
# prop_enrol_grad = merge(enrol_cnt, grad_df, by = c('cnt'), suffixes = c('_enrol', '_grad'))
# 
# prop_imp = prop_enrol_grad %>% 
#   mutate(prop_ter = ifelse(prop_ter_enrol == 0 &
#                                  (year_enrol != 2015) &
#                                  (year_enrol != 2018), prop_ter_grad, prop_ter_enrol))
# 
# prop_ter_imp = prop_imp %>%
#   dplyr::select(cnt, country, year_enrol, prop_ter, missing_flag) %>%
#   dplyr::filter(year_enrol %in% c(2005, 2015, 2018)) %>%
#   dplyr::group_by(cnt, country) %>%
#   dplyr::arrange(year_enrol, .by_group = TRUE) %>%
#   dplyr::mutate(year_enrol = ifelse(year_enrol == 2005, 2003, year_enrol)) %>%
#   dplyr::rename(year = year_enrol)
#   
# prop_ter_imp = as.data.frame(prop_ter_imp)
# 
# write.csv(prop_ter_imp, "~/OneDrive - University College London/Diss_Paper/modeling_files/Recoded Data/Enrolment_Imputed.csv", row.names=FALSE)

#*-----------------------------------------------*
#* 2. Rename Columns ----------------------------* 
#*-----------------------------------------------*

enrol_cc = dplyr::rename(enrol_cc, cnt = LOCATION,
                  country = Country,
                  year = Time,
                  prop_ter = Value)


#*-----------------------------------------------*
#* 5. Create country IDs ------------------------* 
#*-----------------------------------------------*

enrol_cc <- enrol_cc %>%
  group_by(cnt) %>%
  dplyr::mutate(id = cur_group_id())

#*-----------------------------------------------*
#* 6. Final Dataframe Clean --------------------* 
#*-----------------------------------------------*

#Re-order with id as first column
ger_final_cc = enrol_cc %>% dplyr::select("id", 'country', "cnt", "year", "prop_ter")

#Re-order with id as first column
#prop_ter_final = prop_ter_imp %>% dplyr::select("id", 'country', "cnt", "year", "prop_ter", "missing_flag")

#*-----------------------------------------------*
#* 3. Create expansion diff column --------------* 
#*-----------------------------------------------*

 #Creating NAs??
 exp_diff = ger_final_cc %>%
   tidyr::pivot_wider(names_from = year, values_from = prop_ter) %>%
   dplyr::mutate(cnt_exp = `2018` - `2003`)
 
 exp_diff = exp_diff %>% dplyr::select("cnt", "cnt_exp")
 exp_diff_qu = quantile(exp_diff$cnt_exp, c(0:3/3))
 exp_diff$cnt_exp_gp = with(exp_diff, cut(cnt_exp, exp_diff_qu, include.lowest=T,
                                          labels = c("Low", "Medium", "High")))
 
ger_diff_data = merge(ger_final_cc, exp_diff, by = "cnt")

mean(ger_diff_data$cnt_exp)

#*-----------------------------------------------*
#* 10. Save cleaned dataframe as new file -------* 
#*-----------------------------------------------*

write.csv(ger_diff_data, "~/Desktop/EDU_EXP/data/clean_data/GER_CC.csv", row.names=FALSE)

