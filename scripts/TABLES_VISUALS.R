#*-----------------------------------------------*
#* KK created 07 / 11 / 2022 --------------------*
#* KK updated 20 / 01 / 2024 --------------------* 
#*-----------------------------------------------*

#This R-script contains code for descriptive data visualisations

#Kirtana Working Directory
setwd("~/Desktop/EDU_EXP/data/clean_data")

#Graph List
#HE_PROP
#EXP_CNT
#EXP_DEG
#EXP_DEG_CNT

#sd(enrol$prop_ter) # can you include the 2003, 2015, 2018 points in this?

#*-----------------------------------------------*
#* Libraries ---------------------------------* 
#*-----------------------------------------------*

library(tidyverse)
library(tidyr)
library(survey)
library(ggplot2)
library(stargazer)
library(RColorBrewer)
#install.packages("directlabels")
library(directlabels)
library(viridis)
library(ggrepel)
# install.packages("ggtext")
# install.packages("gridtext")
library(ggtext)
library(gridtext)
#install.packages("hrbrthemes")
library(hrbrthemes)
library(srvyr)

#*-----------------------------------------------*
#* 1. Open Data ---------------------------------* 
#*-----------------------------------------------*

#oecd <- read.csv("OECD_TERTIARY.csv")
enrol <- read.csv("GER_CC.csv")
#full_df <- read.csv("tertexp_mf_final.csv")
full_df <- read.csv("final_data/tertenrol_exp_cc.csv") #No imputations

#SD of GERs
sd(enrol$prop_ter)

enrol %>% group_by(year) %>% summarise(sd_prop = sd(prop_ter))


#Redo data type formatting
names = c("mother_degree", "father_degree",
          "parent_degree", "escs_nq",
          "lower20", "upper20", "female",
          "immigrant_status", "voc_school",
          "math_ability", "read_ability",
          "sci_ability", "year", "cnt")

full_df[names] <- lapply(full_df[names], factor)

#Take complete cases based on asp variable
#Note that asp variable is coded 1 as vocational and 2 as university

full_df = filter(full_df, is.na(uni_asp) == FALSE)
full_df$uni_asp = as.factor(full_df$uni_asp)

#Split into University and Vocational additional variables
#full_df$uni_asp = ifelse(full_df$asp == 2, 1, 0)
#full_df$voc_asp = ifelse(full_df$asp == 1, 1, 0)

#full_df$uni_asp = as.factor(full_df$uni_asp)
#full_df$voc_asp = as.factor(full_df$voc_asp)


#Check column factor levels & for missing values
sum.na = function(X) {
  sum(is.na(X))
}

lapply(full_df, sum.na)

full_df$math_ability = factor(full_df$math_ability, c("low", "middle", "high"))
full_df$read_ability = factor(full_df$read_ability, c("low", "middle", "high"))
full_df$sci_ability = factor(full_df$sci_ability, c("low", "middle", "high"))



#Add column with cnt expanded to full_df
enrol = enrol %>%
  dplyr::mutate(country = str_replace(country, "United Kingdom of Great Britain and Northern Ireland", "United Kingdom"))

enrol$country = as.factor(enrol$country)
levels(full_df$country)

full_df = merge(enrol, full_df, by = c("id", "cnt", "year", "prop_ter"))

#*-----------------------------------------------*
#* 2. OECD Tertiary Education Trends ------------* 
#*-----------------------------------------------*


tmp <- enrol %>%
  mutate(country2=country)


HE_PROP <- tmp %>%
  ggplot(aes(x=year, y=prop_ter, group = country)) +
  geom_line(data = tmp %>% dplyr::select(-country), aes(group=country2), color = "#CCCCCC", size=0.3, alpha=0.5) +
  geom_line(aes(color=country, group=country), color="#000000", size=0.3 ) +
  scale_color_viridis(discrete = TRUE) +
  scale_x_continuous(expand = c(0,0), 
                     limits = c(2003, 2018), 
                     breaks = c(2003, 2015, 2018), 
                     labels = c("2003", "2015", "2018")) + 
  xlab("Year") +
  ylab("HE Gross Enrolment Rates") +
  theme_ipsum(base_family = "Times New Roman",
              axis_text_size = 9) +
  theme(
    legend.position="none",
    plot.title = element_text(size=14),
    panel.grid = element_blank()
  ) +
  ggtitle("HE Gross Enrolment Rates Over Time") +
  facet_wrap(~country)


#Same with Enrollment Data


#*-----------------------------------------------*
#* 3. Overall Expectations Plots ----------------* 
#*-----------------------------------------------*

#Survey data frame
full_survey <- full_df %>%
  as_survey(type = "Fay", repweights = starts_with("w_fsturwt"),
            weights = w_fstuwt, rho = 0.5)

length(full_df$variables[full_df$variables$cnt=='NLD' & full_df$variables$uni_asp == 1 & full_df$variables$year == 2018,]$uni_asp)
class(unique(full_survey$variables$country))

full_df$variables[full_df$variables$cnt == 'NLD' & full_df$variables$uni_asp == 0,]

#Title "Educational Expectations by Country Over Time"
g_df <- full_survey %>% group_by(uni_asp, country, year) %>% dplyr::summarise(counts = survey_total())
d1 <- subset(g_df, uni_asp == 1)
d0 <- subset(g_df, uni_asp == 0)

d1 <- as.data.frame(d1)
d0 <- as.data.frame(d0)

d1 <- dplyr::rename(d1, uni_exp = counts)
d0 <- dplyr::rename(d0, no_uni_exp = counts)
d1 <-  d1 %>% dplyr::select(-c(uni_asp))
d0 <- d0 %>% dplyr::select(-c(uni_asp))

exp_df <- merge(d0, d1, by = c("country", "year"), all=TRUE)
exp_df$prop_uni_exp <- exp_df$uni_exp/(exp_df$uni_exp + exp_df$no_uni_exp)*100

#CHECKS FOR NLD
#full_df[full_df$cnt =='NLD' & full_df$uni_asp == 0,]
#
#exp_df[(exp_df$country=='Netherlands') & (exp_df$year==2018),]
#enrol[enrol$cnt =='NLD',]
#g_df[g_df$country=='Netherlands',]
#full_survey$variables[(full_survey$variables$country=='Netherlands') & (full_survey$variables$year==2018) & (full_survey$variables$uni_asp==0),]
#CHECKS FOR NLD

EXP_CNT <- ggplot(exp_df, aes(x = year, y = prop_uni_exp)) + 
  geom_bar(fill = "grey", stat = "identity") +
  geom_line() +
  scale_x_continuous(expand = c(0,0), 
                     limits = c(2000, 2020), 
                     breaks = c(2003, 2015, 2018), 
                     labels = c("2003", "2015", "2018")) + 
  xlab("Year") +
  ylab("HE Gross Enrolment Rates") +
  theme_ipsum(base_family = "Times New Roman",
              axis_text_size = 8) +
  ggtitle("HE Gross Enrolment Rates Over Time") +
  facet_wrap(~country)

#*-----------------------------------------------*
#* 3. Expectations by Parental Education Plots --* 
#*-----------------------------------------------*
length(full_df[is.na(full_df$parent_degree) == FALSE,]$id)

#Title "Educational Expectations by Parental Education Over Time"
deg_df <- full_survey %>% group_by(uni_asp, parent_degree, year) %>% dplyr::summarise(counts = survey_total())
deg_df <- as.data.frame(deg_df)
exp_deg <- deg_df %>% dplyr::rename(uni_exp = counts) %>% dplyr::select(-c(uni_asp)) %>% dplyr::filter(deg_df$uni_asp == 1)
no_exp_deg <- deg_df %>% dplyr::rename(no_uni_exp = counts) %>% dplyr::select(-c(uni_asp)) %>% dplyr::filter(deg_df$uni_asp == 0)


deg_exp_df <- merge(exp_deg, no_exp_deg, by = c("parent_degree", "year"))
deg_exp_df <- deg_exp_df %>% dplyr::filter(parent_degree == "0" | parent_degree == "1")
deg_exp_df$prop_uni_exp <- deg_exp_df$uni_exp/(deg_exp_df$uni_exp + deg_exp_df$no_uni_exp)*100
deg_2018 <- deg_exp_df %>% dplyr::filter(year == 2018) 

levels(deg_2018$parent_degree) <- list("Parent without Degree" = "0", "Parent with Degree" = "1")

#Numbers of observations - note you have to change the weights to get unweighted
sum(deg_exp_df$uni_exp) + sum(deg_exp_df$no_uni_exp)

EXP_DEG <- ggplot(deg_exp_df, aes(x = year, y = prop_uni_exp, linetype = parent_degree)) + 
  geom_line(stat = "identity") +
  scale_x_continuous(expand = c(0,0), 
                     limits = c(2000, 2020), 
                     breaks = c(2003, 2015, 2018), 
                     labels = c("2003", "2015", "2018")) + 
  scale_color_brewer(palette = "Greys") +
  xlab("Year") +
  ylab("Proportion of 15-year-olds with HE Expectations") +
  theme_ipsum(base_family = "Times New Roman",
              axis_text_size = 8) +
  theme(legend.position = "none") +
  ggtitle("Proportions of 15-year-olds with Higher Education Expectations by Parent Education Background Over Time") +
    geom_text_repel(
      aes(label = parent_degree),
      color = "darkgrey",
      data = deg_2018,
      family = "Times New Roman",
      fontface = "bold",
      size = 4,
      direction = "y",
      hjust = -0.8,
      vjust = -1
    )

#Title "Educational Expectations by Degree and Country Over Time"

deg_cnt_df <- full_survey %>% group_by(uni_asp, country, year, parent_degree) %>% dplyr::summarise(counts = survey_total())
deg_cnt_df <- as.data.frame(deg_cnt_df)
exp_deg_cnt <- deg_cnt_df %>% dplyr::rename(uni_exp = counts) %>% dplyr::select(-c(uni_asp)) %>% dplyr::filter(deg_cnt_df$uni_asp == 1)
no_exp_deg_cnt <- deg_cnt_df %>% dplyr::rename(no_uni_exp = counts) %>% dplyr::select(-c(uni_asp)) %>% dplyr::filter(deg_cnt_df$uni_asp == 0)


deg_cnt_exp <- merge(exp_deg_cnt, no_exp_deg_cnt, by = c("country", "year", "parent_degree"))
deg_cnt_exp <- deg_cnt_exp %>% filter(parent_degree == "0" | parent_degree == "1")
deg_cnt_exp$prop_uni_exp <- deg_cnt_exp$uni_exp/(deg_cnt_exp$uni_exp + deg_cnt_exp$no_uni_exp)*100

levels(deg_cnt_exp$parent_degree) <- list("Parent without Degree" = "0", "Parent with Degree" = "1")
deg_cnt_exp <- dplyr::rename(deg_cnt_exp, `Parent Degree` = parent_degree)

EXP_DEG_CNT <- ggplot(deg_cnt_exp, aes(x = year, y = prop_uni_exp, linetype = `Parent Degree`)) + 
  geom_line(stat = "identity") +
  scale_x_continuous(expand = c(0,0), 
                     limits = c(2000, 2020), 
                     breaks = c(2003, 2015, 2018), 
                     labels = c("2003", "2015", "2018")) + 
  scale_color_brewer(palette = "Greys") +
  xlab("Year") +
  ylab("Proportion of 15-year-olds with HE Expectations") +
  theme_ipsum(base_family = "Times New Roman",
              axis_text_size = 8) +
  ggtitle("Proportions of 15-year-olds with Higher Education Expectations by Parent Education Background and Country Over Time") +
  facet_wrap(~country)


#*-----------------------------------------------*
#* 4. PISA Descriptive Statistics Tables --------* 
#*-----------------------------------------------*
table_df <- read.csv("tertenrol_exp_cc.csv") #No imputations

table_df = filter(table_df, is.na(uni_asp) == FALSE)


#Add column with cnt expanded to table_df
enrol = enrol %>%
  dplyr::mutate(country = str_replace(country, "United Kingdom of Great Britain and Northern Ireland", "United Kingdom"))

enrol$country = as.factor(enrol$country)
levels(table_df$country)

table_df = merge(enrol, table_df, by = c("id", "cnt", "year", "prop_ter"))


#Versions
vars_df0 <- subset(table_df, 
                   select = -c(id, cnt, mother_degree, father_degree, 
                               lower20, upper20))
vars_df_1 <- filter(vars_df0, parent_degree != 100, 
                    female != 100, 
                    immigrant_status != 100,
                    voc_school != 100, 
                    pv_math_ability != 100, 
                    pv_sci_ability != 100, 
                    pv_read_ability != 100)


names = c("uni_asp", "parent_degree", "female",
          "immigrant_status", "voc_school",
          "math_ability", "read_ability",
          "sci_ability", "year", "cnt")

vars_df1 <- subset(vars_df_1, select = c(uni_asp, prop_ter, parent_degree, female,
                                         immigrant_status, voc_school,
                                         pv_math_ability, pv_read_ability,
                                         pv_sci_ability, year, country))

vars_df <- vars_df1 %>% 
  dplyr::rename(
    `University Expectations` = uni_asp,
    `Proportion of 25—34-year-olds with Tertiary Education` = prop_ter,
    `Parental University Qualifications` = parent_degree,
    Gender = female,
    `Immigrant Status` = immigrant_status,
    `Vocational Education` = voc_school,
    `Math Ability` = pv_math_ability,
    `Reading Ability` = pv_read_ability,
    `Science Ability` = pv_sci_ability,
  )

######Get observations
count_obs <- function(col) {
  sum(!is.na(col))
  
}

na_03 <- full_df[full_df$year == "2003",]
na_15 <- full_df[full_df$year == "2015",]
na_18 <- full_df[full_df$year == "2018",]

lapply(na_03, count_obs)
lapply(na_15, count_obs)
lapply(na_18, count_obs)


######Get min and max for variables added in later (escs, math/read/sci ability pv)
summary(na_03$pv_math_ability)
summary(na_15$pv_math_ability)
summary(na_18$pv_math_ability)

summary(na_03$pv_read_ability)
summary(na_15$pv_read_ability)
summary(na_18$pv_read_ability)

summary(na_03$pv_sci_ability)
summary(na_15$pv_sci_ability)
summary(na_18$pv_sci_ability)

summary(na_03$prop_ter)
summary(na_15$prop_ter)
summary(na_18$prop_ter)


######Get weighted statistics
names = c("uni_asp", "parent_degree", "female",
          "immigrant_status", "voc_school",
          "pv_math_ability", "pv_read_ability",
          "pv_sci_ability")

min(vars_df_1$pv_math_ability)
min(vars_df_1$pv_read_ability)
min(vars_df_1$pv_sci_ability)

max(vars_df_1$pv_math_ability)
max(vars_df_1$pv_read_ability)
max(vars_df_1$pv_sci_ability)

#vars_df_1[names] <- lapply(vars_df_1[names], as.numeric)

tertexp_survey <- vars_df_1 %>%
  as_survey(type = "Fay", repweights = starts_with("w_fsturwt"), weights = w_fstuwt, rho = 0.5)


#lapply(tertexp_survey$variables, class)

summary_svy <- tertexp_survey %>% group_by(year) %>% 
  dplyr::summarise(un = unweighted(n()),
                   n = survey_total(),
                   uni = survey_mean(uni_asp),
                   uni_sd = survey_sd(uni_asp),
                   prop = survey_mean(prop_ter),
                   prop_sd = survey_sd(prop_ter),
                   parent = survey_mean(parent_degree),
                   parent_sd = survey_sd(parent_degree),
                   gender = survey_mean(female),
                   gender_sd = survey_sd(female),
                   immig = survey_mean(immigrant_status),
                   immig_sd = survey_sd(immigrant_status),
                   voc = survey_mean(voc_school),
                   voc_sd = survey_sd(voc_school),
                   pv_math = survey_mean(pv_math_ability),
                   pv_math_sd = survey_sd(pv_math_ability),
                   pv_read = survey_mean(pv_read_ability),
                   pv_read_sd = survey_sd(pv_read_ability),
                   pv_sci = survey_mean(pv_sci_ability),
                   pv_sci_sd = survey_sd(pv_sci_ability),
                   )


summary_svy = as.data.frame(summary_svy)

#Not sure why but survey_sd for escs has an error unless found separately
tertexp_survey %>% group_by(year) %>% dplyr::summarise(escs = survey_sd(escs))


sub_03 <- vars_df[vars_df$year == 2003,]
table(sub_03$`Math Ability`) #most frequent is middle
table(sub_03$`Reading Ability`) #most frequent is middle
table(sub_03$`Science Ability`) #most frequent is middle

stargazer(sub_03, 
          type = 'html', min.max=TRUE, mean.sd = TRUE, 
          nobs = TRUE, median = FALSE, iqr = FALSE,
          digits=1, align=T,
          title = "PISA 2003 Summary Statistics", 
          out = "~/OneDrive - University College London/Dissertation/Dissertation Data/R Scripts/Visualisations/pisa03_final.doc" )


sub_15 <- vars_df[vars_df$year == 2015,]

stargazer(sub_15, 
          type = 'html', min.max=TRUE, mean.sd = TRUE, 
          nobs = TRUE, median = FALSE, iqr = FALSE,
          digits=1, align=T,
          title = "PISA 2015 Summary Statistics", out = "~/OneDrive - University College London/Dissertation/Dissertation Data/R Scripts/Visualisations/pisa15_final.doc" )

sub_18 <- vars_df[vars_df$year == 2018,]

stargazer(sub_18, 
          type = 'html', min.max=TRUE, mean.sd = TRUE, 
          nobs = TRUE, median = FALSE, iqr = FALSE,
          digits=1, align=T,
          title = "PISA 2018 Summary Statistics", out = "~/OneDrive - University College London/Dissertation/Dissertation Data/R Scripts/Visualisations/pisa18_final.doc" )

