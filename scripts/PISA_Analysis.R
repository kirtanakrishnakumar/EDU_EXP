#*-----------------------------------------------*
#* KK created 27 / 07 / 2023 --------------------*
#* KK updated 08 / 15 / 2024 --------------------* 
#*-----------------------------------------------*

#This R-script stacks the PISA 2003, 2009, 2015, 2018 data and prepares it for analysis

#Kirtana Working Directory
setwd("~/Desktop/Folders/EDU_EXP")

#*-----------------------------------------------*
#* Libraries ---------------------------------* 
#*-----------------------------------------------*

# install.packages("margins")
# install.packages("intsvy")
#install.packages("svyVGAM")


library(survey)
library(psych)
library(tidyverse)
library(tidyr)
library(dplyr)
library(mfx)
library(stargazer)
library(intsvy)
library(margins)
#library(srvyr)
library(lmtest)
library(sandwich)
library(multiwayvcov)
library(svyVGAM)


#*-----------------------------------------------*
#* 1. Open Data ----------------------------------* 
#*-----------------------------------------------*

tertedu_exp = read.csv("data/clean_data/final_data/tertenrol_exp_cc.csv")

#*-----------------------------------------------*
#* 2. Missing Data ------------------------------*
#*-----------------------------------------------*

#*--------------- Missing Data Rates

# sum(is.na(tertedu_exp$voc_asp))/length(tertedu_exp$voc_asp)*100
# #6.599021
# sum(is.na(tertedu_exp$uni_asp))/length(tertedu_exp$uni_asp)*100
# #4.328876
# sum(is.na(tertedu_exp$mother_degree))/length(tertedu_exp$mother_degree)*100
# #4.841858
# sum(is.na(tertedu_exp$father_degree))/length(tertedu_exp$father_degree)*100
# #7.128356
# sum(is.na(tertedu_exp$parent_degree))/length(tertedu_exp$parent_degree)*100
# #3.912268
# sum(is.na(tertedu_exp$escs_nq))/length(tertedu_exp$escs_nq)*100
# #2.572726
# sum(is.na(tertedu_exp$female))/length(tertedu_exp$female)*100
# #0.1144623
# sum(is.na(tertedu_exp$immigrant_status))/length(tertedu_exp$immigrant_status)*100
# #4.425974
# sum(is.na(tertedu_exp$voc_school))/length(tertedu_exp$voc_school)*100
# #0.9039775
#
# #since plausible values are imputed, no missing data for them
# sum(is.na(tertedu_exp$math_ability))/length(tertedu_exp$math_ability)*100
# sum(is.na(tertedu_exp$read_ability))/length(tertedu_exp$read_ability)*100
# sum(is.na(tertedu_exp$sci_ability))/length(tertedu_exp$sci_ability)*100


#*--------------- Missing Flags
tertexp_mf = tertedu_exp


tertexp_mf = tertexp_mf %>% mutate(mother_degree = coalesce(mother_degree, 100),
                                   father_degree = coalesce(father_degree, 100),
                                   parent_degree = coalesce(parent_degree, 100),
                                   escs_nq = coalesce(escs_nq, 100),
                                   lower20 = coalesce(lower20, 100),
                                   upper20 = coalesce(upper20, 100),
                                   female = coalesce(female, 100),
                                   immigrant_status = coalesce(immigrant_status, 100),
                                   voc_school = coalesce(voc_school, 100))

#for(i in 7:18) {
#  tertexp_mf[, i] = as.factor(tertexp_mf[, i])
#}


names = c("uni_asp", "mother_degree", "father_degree",
          "parent_degree", "escs_nq",
          "lower20", "upper20", "female",
          "immigrant_status", "voc_school",
          "math_ability", "read_ability",
          "sci_ability", "year", "cnt", "cnt_exp_gp")

tertexp_mf[names] <- lapply(tertexp_mf[names], factor)

#Take complete cases based on uni_asp variable
#Note that asp variable is coded 1 as vocational and 2 as university

tertexp_mf = filter(tertexp_mf, is.na(uni_asp) == FALSE)

#Split into University and Vocational additional variables
#tertexp_mf$asp = as.factor(tertexp_mf$asp)
#tertexp_mf$uni_asp = ifelse(tertexp_mf$asp == 2, 1, 0)
#tertexp_mf$voc_asp = ifelse(tertexp_mf$asp == 1, 1, 0)

#tertexp_mf$uni_asp = as.factor(tertexp_mf$uni_asp)
#tertexp_mf$voc_asp = as.factor(tertexp_mf$voc_asp)


#Check column factor levels & for missing values
sum.na = function(X) {
  sum(is.na(X))
}

lapply(tertexp_mf, sum.na)

tertexp_mf$cnt_exp_gp = factor(tertexp_mf$cnt_exp_gp, c("Low", "Medium", "High"))

tertexp_mf$math_ability = factor(tertexp_mf$math_ability, c("low", "middle", "high"))
tertexp_mf$read_ability = factor(tertexp_mf$read_ability, c("low", "middle", "high"))
tertexp_mf$sci_ability = factor(tertexp_mf$sci_ability, c("low", "middle", "high"))

#Save file
#write.csv(tertexp_mf, "~/OneDrive - University College London/Diss_Paper/modeling_files/Recoded Data/tertexp_mf_final.csv", row.names=FALSE)

#*-----------------------------------------------*
#* 3. Account for Survey Design -----------------*
#*-----------------------------------------------*

pisa_design =
  svrepdesign(
    weights = ~senwt,
    repweights = "w_fsturwt[0-80]+" ,
    type = "Fay",
    rho = 0.5,
    data = tertexp_mf,
    combined.weights = TRUE)




#*-----------------------------------------------*
#* 3. Models ------------------------------------*
#*-----------------------------------------------*

#*****Base model
model = svyglm(uni_asp ~ prop_ter, design = pisa_design)
summary(model)
me_1 = logitmfx(model, tertexp_mf, atmean = F)
#save(me_1, file = "me_1.rda")

#*****Base model
model = svyglm(uni_asp ~ prop_ter, design = pisa_design, family=binomial(link="logit"))
summary(model)
me_1 = logitmfx(model, tertexp_mf, atmean = F)
#save(me_1, file = "me_1.rda")


#*****Fixed effects (just country and year dummies), no covariates
model_fe = svyglm(uni_asp ~ prop_ter + cnt + year, design = pisa_design, family=binomial(link="logit"))
summary(model_fe)
me_fe = logitmfx(model_fe, tertexp_mf, atmean = F)
#save(me_fe, file = "me_fe.rda")

#*****All covariates, no country & year dummy
model_all = svyglm(uni_asp ~ prop_ter + parent_degree +
                     female + immigrant_status + voc_school +
                     math_ability + read_ability + sci_ability, design = pisa_design, family=binomial(link="logit"))

summary(model_all)
me_all = logitmfx(model_all, tertexp_mf, atmean = F)
#save(me_all, file = "me_all.rda")


#*****All covariates with country & year dummies
model_all_fe = svyglm(uni_asp ~ prop_ter + parent_degree +
                        female + immigrant_status + voc_school +
                        math_ability + read_ability + sci_ability + cnt + year,
                      design = pisa_design, family=binomial(link="logit"))
summary(model_all_fe)

#log odds for final model
exp(cbind(Odds_Ratio = coef(model_all_fe), confint(model_all_fe)))


me_all_fe = logitmfx(model_all_fe, tertexp_mf, atmean = F)

#Pseudo R-Squared
model_mcfadden = 1 - (model$deviance / model$null.deviance)
model_fe_mcfadden = 1 - (model_fe$deviance / model_fe$null.deviance)
model_all_mcfadden = 1 - (model_all$deviance / model_all$null.deviance)
model_all_fe_mcfadden = 1 - (model_all_fe$deviance / model_all_fe$null.deviance)

#Acquire model constants, standard errors and significance


#save(me_all_fe, file = "me_all_fe.rda")
  
library(texreg)
htmlreg(list(me_1, me_fe, me_all, me_all_fe),
        digits = 3,
        custom.model.names = c('(1)', '(2)', '(3)', '(4)'),
        custom.coef.map = list('prop_ter' = 'HE Gross Enrolment Ratios', 
                               'parent_degree1' = 'Parent with Degree',
                               'female1' = 'Female',
                               'immigrant_status1' = 'Immigrant',
                               'voc_school1' = 'Vocational Schooling',
                               'math_abilitymiddle' = 'Maths Ability (Medium)',
                               'math_abilityhigh' = 'Maths Ability (High)',
                               'read_abilitymiddle' = 'Reading Ability (Medium)',
                               'read_abilityhigh' = 'Reading Ability (High)',
                               'sci_abilitymiddle' = 'Science Ability (Medium)',
                               'sci_abilityhigh' = 'Science Ability (High)'),
        custom.gof.rows = list('Constant' = c(coef(model)[1], coef(model_fe)[1], 
                                              coef(model_all)[1], coef(model_all_fe)[1]), 
                                'Constant SE' = c(summary(model)$coefficients[1, "Std. Error"], 
                                                  summary(model_fe)$coefficients[1, "Std. Error"], 
                                                  summary(model_all)$coefficients[1, "Std. Error"], 
                                                  summary(model_all_fe)$coefficients[1, "Std. Error"]),
                                'Constant P-value' = c(summary(model)$coefficients[1, "Pr(>|t|)"], 
                                                       summary(model_fe)$coefficients[1, "Pr(>|t|)"], 
                                                       summary(model_all)$coefficients[1, "Pr(>|t|)"], 
                                                       summary(model_all_fe)$coefficients[1, "Pr(>|t|)"]),
                               'Pseudo R-Squared' = c(model_mcfadden, model_fe_mcfadden, 
                                                      model_all_mcfadden, model_all_fe_mcfadden)),
        doctype = TRUE,
        head.tag = TRUE,
        body.tag = TRUE,
        file ="tables/tbl1_ame.doc")



#*-----------------------------------------------*
#* 5. Regression Interactions -------------------*
#*-----------------------------------------------*


#*----- Interactions
# With Parent Education
parent_lm = svyglm(uni_asp ~ prop_ter*parent_degree +
                     female + immigrant_status + voc_school +
                     math_ability + read_ability + sci_ability + cnt + year,
                   design = pisa_design, family=binomial(link="logit"))
summary(parent_lm)


parent_ame = logitmfx(parent_lm, data = tertexp_mf, atmean = FALSE)
parent_mcfadden = 1 - (parent_lm$deviance / parent_lm$null.deviance)

#With ability
ability_lm = svyglm(uni_asp ~ prop_ter*math_ability + parent_degree +
                     female + immigrant_status + voc_school + read_ability + 
                      sci_ability + cnt + year,
                   design = pisa_design, family=binomial(link="logit"))
summary(ability_lm)

ability_ame = logitmfx(ability_lm, data = tertexp_mf, atmean = FALSE)
ability_mcfadden = 1 - (ability_lm$deviance / ability_lm$null.deviance)


# With Gender
fem_lm = svyglm(uni_asp ~ prop_ter*female + parent_degree +
                  immigrant_status + voc_school +
                  math_ability + read_ability + sci_ability + cnt + year,
                design = pisa_design, family=binomial(link="logit"))
summary(fem_lm)


fem_ame = logitmfx(fem_lm, data = tertexp_mf, atmean = FALSE)
fem_mcfadden = 1 - (fem_lm$deviance / fem_lm$null.deviance)


# With Immigrant Status
immig_lm = svyglm(uni_asp ~ prop_ter*immigrant_status + parent_degree +
                    female + voc_school +
                    math_ability + read_ability + sci_ability + cnt + year,
                  design = pisa_design, family=binomial(link="logit"))
summary(immig_lm)

immig_ame = logitmfx(immig_lm, data = tertexp_mf, atmean = FALSE)
immig_mcfadden = 1 - (immig_lm$deviance / immig_lm$null.deviance)

htmlreg(list(me_all_fe, parent_ame, ability_ame),
        digits = 3,
        custom.model.names = c('Final','Parent', 'Ability'),
        custom.coef.map = list('prop_ter' = 'HE Gross Enrolment Ratios', 
                               'parent_degree1' = 'Parent with Degree',
                               'math_abilitymiddle' = 'Maths Ability (Medium)',
                               'math_abilityhigh' = 'Maths Ability (High)',
                               
                               'prop_ter:parent_degree1' = 'Parent Degree x HE Gross Enrolment Rates',
                               'prop_ter:math_abilitymiddle' = 'Maths Ability (Medium) x HE Gross Enrolment Rates',
                               'prop_ter:math_abilityhigh' = 'Maths Ability (High) x HE Gross Enrolment Rates'),
        custom.gof.rows = list('Constant' = c(coef(model_all_fe)[1], 
                                              coef(parent_lm)[1], 
                                              coef(ability_lm)[1]), 
                               'Constant SE' = c(summary(model_all_fe)$coefficients[1, "Std. Error"], 
                                                 summary(parent_lm)$coefficients[1, "Std. Error"], 
                                                 summary(ability_lm)$coefficients[1, "Std. Error"]), 
                               'Constant P-value' = c(summary(model_all_fe)$coefficients[1, "Pr(>|t|)"], 
                                                      summary(parent_lm)$coefficients[1, "Pr(>|t|)"], 
                                                      summary(ability_lm)$coefficients[1, "Pr(>|t|)"]), 
                               'Pseudo R-Squared' = c(model_all_fe_mcfadden, parent_mcfadden, 
                                                      ability_mcfadden)),
        file ="tables/tbl2_ame_int.doc")

htmlreg(list(fem_ame, immig_ame),
        digits = 4,
        custom.model.names = c('Female', 'Immigrant'),
        custom.coef.map = list('prop_ter' = 'HE Gross Enrolment Ratios', 
                               'female1' = 'Female',
                               'immigrant_status1' = 'Immigrant',
                               'prop_ter:female1' = 'Female x HE Gross Enrolment Rates',
                               'prop_ter:immigrant_status1' = 'Immigrant x HE Gross Enrolment Rates'),
        custom.gof.rows = list('Constant' = c(coef(fem_lm)[1], 
                                              coef(immig_lm)[1]), 
                               'Constant SE' = c(summary(fem_lm)$coefficients[1, "Std. Error"], 
                                                 summary(immig_lm)$coefficients[1, "Std. Error"]), 
                               'Constant P-value' = c(summary(fem_lm)$coefficients[1, "Pr(>|t|)"], 
                                                      summary(immig_lm)$coefficients[1, "Pr(>|t|)"]), 
                               'Pseudo R-Squared' = c(fem_mcfadden, 
                                                      immig_mcfadden)),
        file ="tables/ame_int_appendix.doc")

#Countries

#With country groups
levels(tertexp_mf$cnt)

cnt_gp_lm = svyglm(uni_asp ~ prop_ter*cnt_exp_gp + parent_degree +
                     female + immigrant_status + voc_school +
                     math_ability + read_ability + sci_ability + year,
                   design = pisa_design, family=binomial(link="logit"))

cnt_gp_ame = logitmfx(cnt_gp_lm, data = tertexp_mf, atmean = FALSE)
cnt_gp_mcfadden = 1 - (cnt_gp_lm$deviance / cnt_gp_lm$null.deviance)

cnt_int_lm = svyglm(uni_asp ~ prop_ter*cnt + parent_degree +
                      female + immigrant_status + voc_school +
                      math_ability + read_ability + sci_ability + year,
                    design = pisa_design, family=binomial(link="logit"))

cnt_int_ame = logitmfx(cnt_int_lm, data = tertexp_mf, atmean = FALSE)
cnt_int_mcfadden = 1 - (cnt_int_lm$deviance / cnt_int_lm$null.deviance)

library(texreg)

htmlreg(list(cnt_int_ame, cnt_gp_ame),
        digits = 3,
        custom.model.names = c('Country', 'Country Group'),
        custom.gof.rows = list('Constant' = c(coef(cnt_gp_lm)[1], 
                                              coef(cnt_int_lm)[1]), 
                               'Constant SE' = c(summary(cnt_gp_lm)$coefficients[1, "Std. Error"], 
                                                 summary(cnt_int_lm)$coefficients[1, "Std. Error"]), 
                               'Constant P-value' = c(summary(cnt_gp_lm)$coefficients[1, "Pr(>|t|)"], 
                                                      summary(cnt_int_lm)$coefficients[1, "Pr(>|t|)"]), 
                               'Pseudo R-Squared' = c(cnt_int_mcfadden, 
                                                      cnt_gp_mcfadden)),
        file ="tables/tbl3_ame_cnt_og.doc")

htmlreg(list(cnt_int_ame, cnt_gp_ame),
        digits = 3,
        custom.model.names = c('Country', 'Country Group'),
        custom.coef.map = list('prop_ter' = 'HE Gross Enrolment Ratios', 
                               'parent_degree1' = 'Parent with Degree',
                               'female1' = 'Female',
                               'immigrant_status1' = 'Immigrant',
                               'voc_school1' = 'Vocational Schooling',
                               'math_abilitymiddle' = 'Maths Ability (Medium)',
                               'math_abilityhigh' = 'Maths Ability (High)',
                               'read_abilitymiddle' = 'Reading Ability (Medium)',
                               'read_abilityhigh' = 'Reading Ability (High)',
                               'sci_abilitymiddle' = 'Science Ability (Medium)',
                               'sci_abilityhigh' = 'Science Ability (High)',
                               'prop_ter:cntCHE' = 'CHE x HE Gross Enrolment Rates',
                               'prop_ter:cntCZE' = 'CZE x HE Gross Enrolment Rates',
                               'prop_ter:cntDNK' = 'DNK x HE Gross Enrolment Rates',
                               'prop_ter:cntESP' = 'ESP x HE Gross Enrolment Rates',
                               'prop_ter:cntFRA' = 'FRA x HE Gross Enrolment Rates',
                               'prop_ter:cntGBR' = 'GBR x HE Gross Enrolment Rates',
                               'prop_ter:cntHUN' = 'HUN x HE Gross Enrolment Rates',
                               'prop_ter:cntIRL' = 'IRL x HE Gross Enrolment Rates',
                               'prop_ter:cntISL' = 'ISL x HE Gross Enrolment Rates',
                               'prop_ter:cntITA' = 'ITA x HE Gross Enrolment Rates',
                               'prop_ter:cntKOR' = 'KOR x HE Gross Enrolment Rates',
                               'prop_ter:cntLUX' = 'LUX x HE Gross Enrolment Rates',
                               'prop_ter:cntMEX' = 'MEX x HE Gross Enrolment Rates',
                               'prop_ter:cntNLD' = 'NLD x HE Gross Enrolment Rates',
                               'prop_ter:cntNOR' = 'NOR x HE Gross Enrolment Rates',
                               'prop_ter:cntPOL' = 'POL x HE Gross Enrolment Rates',
                               'prop_ter:cntSWE' = 'SWE x HE Gross Enrolment Rates',
                               'prop_ter:cntTUR' = 'TUR x HE Gross Enrolment Rates',
                               'prop_ter:cnt_exp_gpMedium' = 'Medium Expansion Country x HE Gross Enrolment Rates',
                               'prop_ter:cnt_exp_gpHigh' = 'High Expansion Country x HE Gross Enrolment Rates'),
        custom.gof.rows = list('Constant' = c(coef(cnt_int_lm)[1], 
                                              coef(cnt_gp_lm)[1]), 
                               'Constant SE' = c(summary(cnt_int_lm)$coefficients[1, "Std. Error"], 
                                                 summary(cnt_gp_lm)$coefficients[1, "Std. Error"]), 
                               'Constant P-value' = c(summary(cnt_int_lm)$coefficients[1, "Pr(>|t|)"], 
                                                      summary(cnt_gp_lm)$coefficients[1, "Pr(>|t|)"]), 
                               'Pseudo R-Squared' = c(cnt_int_mcfadden, 
                                                      cnt_gp_mcfadden)),
        file ="tables/tbl3_ame_cnt.doc")

#Relevel with Korea as reference level
tertexp_cnt = tertexp_mf
tertexp_cnt$cnt = relevel(tertexp_cnt$cnt, ref = "KOR") # Make parental education reference

pisa_design_cnt =
  svrepdesign(
    weights = ~senwt,
    repweights = "w_fsturwt[0-80]+" ,
    type = "Fay",
    rho = 0.5,
    data = tertexp_cnt,
    combined.weights = TRUE)


#With country groups
levels(tertexp_mf$cnt)

cnt_gp_lm_rel = svyglm(uni_asp ~ prop_ter*cnt_exp_gp + parent_degree +
                    female + immigrant_status + voc_school +
                    math_ability + read_ability + sci_ability + year,
                  design = pisa_design_cnt, family=binomial(link="logit"))

cnt_gp_ame_rel = logitmfx(cnt_gp_lm_rel, data = tertexp_cnt, atmean = FALSE)
cnt_gp_mcfadden_rel = 1 - (cnt_gp_lm_rel$deviance / cnt_gp_lm_rel$null.deviance)

cnt_int_lm_rel = svyglm(uni_asp ~ prop_ter*cnt + parent_degree +
                      female + immigrant_status + voc_school +
                      math_ability + read_ability + sci_ability + year,
                    design = pisa_design_cnt, family=binomial(link="logit"))

cnt_int_ame_rel = logitmfx(cnt_int_lm_rel, data = tertexp_cnt, atmean = FALSE)
cnt_int_mcfadden_rel = 1 - (cnt_int_lm_rel$deviance / cnt_int_lm_rel$null.deviance)

library(texreg)

htmlreg(list(cnt_int_ame_rel, cnt_gp_ame_rel),
        digits = 3,
        custom.model.names = c('Country', 'Country Group'),
        custom.gof.rows = list('Constant' = c(coef(cnt_gp_lm_rel)[1], 
                                              coef(cnt_int_lm_rel)[1]), 
                               'Constant SE' = c(summary(cnt_gp_lm_rel)$coefficients[1, "Std. Error"], 
                                                 summary(cnt_int_lm_rel)$coefficients[1, "Std. Error"]), 
                               'Constant P-value' = c(summary(cnt_gp_lm_rel)$coefficients[1, "Pr(>|t|)"], 
                                                      summary(cnt_int_lm_rel)$coefficients[1, "Pr(>|t|)"]), 
                               'Pseudo R-Squared' = c(cnt_int_mcfadden_rel, 
                                                      cnt_gp_mcfadden_rel)),
        file ="tables/tbl3_ame_cnt_og_rel.doc")

htmlreg(list(cnt_int_ame_rel, cnt_gp_ame_rel),
        digits = 3,
        custom.model.names = c('Country', 'Country Group'),
        custom.coef.map = list('prop_ter' = 'HE Gross Enrolment Ratios', 
                               'parent_degree1' = 'Parent with Degree',
                               'female1' = 'Female',
                               'immigrant_status1' = 'Immigrant',
                               'voc_school1' = 'Vocational Schooling',
                               'math_abilitymiddle' = 'Maths Ability (Medium)',
                               'math_abilityhigh' = 'Maths Ability (High)',
                               'read_abilitymiddle' = 'Reading Ability (Medium)',
                               'read_abilityhigh' = 'Reading Ability (High)',
                               'sci_abilitymiddle' = 'Science Ability (Medium)',
                               'sci_abilityhigh' = 'Science Ability (High)',
                               'propt_ter:cntBEL' = 'BEL x HE Gross Enrolment Rates',
                               'prop_ter:cntCHE' = 'CHE x HE Gross Enrolment Rates',
                               'prop_ter:cntCZE' = 'CZE x HE Gross Enrolment Rates',
                               'prop_ter:cntDNK' = 'DNK x HE Gross Enrolment Rates',
                               'prop_ter:cntESP' = 'ESP x HE Gross Enrolment Rates',
                               'prop_ter:cntFRA' = 'FRA x HE Gross Enrolment Rates',
                               'prop_ter:cntGBR' = 'GBR x HE Gross Enrolment Rates',
                               'prop_ter:cntHUN' = 'HUN x HE Gross Enrolment Rates',
                               'prop_ter:cntIRL' = 'IRL x HE Gross Enrolment Rates',
                               'prop_ter:cntISL' = 'ISL x HE Gross Enrolment Rates',
                               'prop_ter:cntITA' = 'ITA x HE Gross Enrolment Rates',
                               'prop_ter:cntLUX' = 'LUX x HE Gross Enrolment Rates',
                               'prop_ter:cntMEX' = 'MEX x HE Gross Enrolment Rates',
                               'prop_ter:cntNLD' = 'NLD x HE Gross Enrolment Rates',
                               'prop_ter:cntNOR' = 'NOR x HE Gross Enrolment Rates',
                               'prop_ter:cntPOL' = 'POL x HE Gross Enrolment Rates',
                               'prop_ter:cntSWE' = 'SWE x HE Gross Enrolment Rates',
                               'prop_ter:cntTUR' = 'TUR x HE Gross Enrolment Rates',
                               'prop_ter:cnt_exp_gpMedium' = 'Medium Expansion Country x HE Gross Enrolment Rates',
                               'prop_ter:cnt_exp_gpHigh' = 'High Expansion Country x HE Gross Enrolment Rates'),
        custom.gof.rows = list('Constant' = c(coef(cnt_int_lm_rel)[1], 
                                              coef(cnt_gp_lm_rel)[1]), 
                               'Constant SE' = c(summary(cnt_int_lm_rel)$coefficients[1, "Std. Error"], 
                                                 summary(cnt_gp_lm_rel)$coefficients[1, "Std. Error"]), 
                               'Constant P-value' = c(summary(cnt_int_lm_rel)$coefficients[1, "Pr(>|t|)"], 
                                                      summary(cnt_gp_lm_rel)$coefficients[1, "Pr(>|t|)"]), 
                               'Pseudo R-Squared' = c(cnt_int_mcfadden_rel, 
                                                      cnt_gp_mcfadden_rel)),
        file ="tables/tbl3_ame_cnt_rel.doc")

summary(cnt_int_lm)

#r2_lab_int = c("me_1", "me_fe", "me_all", "me_all_fe",
#               "parent_mcfadden", "fem_mcfadden", "immig_mcfadden", "cnt_gp_mcfadden", "cnt_mcfadden")
#r2_int = c(me_1, me_fe, me_all, me_all_fe, parent_mcfadden, fem_mcfadden, immig_mcfadden, cnt_gp_mcfadden, cnt_mcfadden)

#r2 = data.frame(r2_lab_int, r2_int)
#write.csv(r2, "r2.csv", row.names=FALSE)


#*-----------------------------------------------*
#* 6. Triple Interaction ------------------------*
#*-----------------------------------------------*

parent_math_lm = svyglm(uni_asp ~ prop_ter*parent_degree*math_ability +
                          female + immigrant_status + voc_school + read_ability +
                          sci_ability + cnt + year,
                        design = pisa_design, family=binomial(link="logit"))
summary(parent_math_lm)
#sd(parent_math_lm)

parent_math_mfx = logitmfx(parent_math_lm, data = tertexp_mf, atmean = FALSE)
parent_math_mcfadden = 1 - (parent_math_lm$deviance / parent_math_lm$null.deviance)

#htmlreg(list(parent_math_mfx),
#        digits = 4,
#        file ="tables/ame_tripint_tbl4.doc")

###### Triple Interaction - parent with education as reference level
####### Redo survey design object
tertexp_edu_relev = tertexp_mf
levels(tertexp_edu_relev$parent_degree)
tertexp_edu_relev$parent_degree = relevel(tertexp_edu_relev$parent_degree, ref = "1") # Make parental education reference

pisa_design_edurelev =
  svrepdesign(
    weights = ~w_fstuwt,
    repweights = "w_fsturwt[0-80]+" ,
    type = "Fay",
    rho = 0.5,
    data = tertexp_edu_relev,
    combined.weights = TRUE)


parent_math_lm_edu_relev = svyglm(uni_asp ~ prop_ter*parent_degree*math_ability +
                          female + immigrant_status + voc_school + read_ability +
                          sci_ability + cnt + year,
                        design = pisa_design_edurelev, family=binomial(link="logit"))

parent_math_mfx_edu_relev = logitmfx(parent_math_lm_edu_relev, data = tertexp_edu_relev, atmean = FALSE)
parent_math_edu_relev_mcfadden = 1 - (parent_math_lm_edu_relev$deviance / parent_math_lm_edu_relev$null.deviance)


#save(escs_math_lm, file = "escs_math_lm.rda")


###### Make middle ability the baseline
tertexp_math_relev = tertexp_mf
levels(tertexp_math_relev$math_ability)
tertexp_math_relev$math_ability = relevel(tertexp_math_relev$math_ability, ref = "middle")

pisa_design_midedurelev =
  svrepdesign(
    weights = ~w_fstuwt,
    repweights = "w_fsturwt[0-80]+" ,
    type = "Fay",
    rho = 0.5,
    data = tertexp_math_relev,
    combined.weights = TRUE)


parent_math_lm_midedu_relev = svyglm(uni_asp ~ prop_ter*parent_degree*math_ability +
                                    female + immigrant_status + voc_school + read_ability +
                                    sci_ability + cnt + year,
                                  design = pisa_design_midedurelev, family=binomial(link="logit"))

parent_math_mfx_midedu_relev = logitmfx(parent_math_lm_midedu_relev, data = tertexp_math_relev, atmean = FALSE)
parent_math_midedu_relev_mcfadden = 1 - (parent_math_lm_midedu_relev$deviance / parent_math_lm_midedu_relev$null.deviance)



#save(escs_math_lm, file = "escs_math_lm.rda")
library(texreg)
htmlreg(list(parent_math_mfx, parent_math_mfx_edu_relev),
        digits = 3,
        custom.model.names = c('Parent & Math Interaction', 'Relevel No Parent Degree'),
        custom.coef.map = list('prop_ter' = 'HE Gross Enrolment Ratios', 
                               'parent_degree1' = 'Parent with Degree',
                               'math_abilitymiddle' = 'Maths Ability (Medium)',
                               'math_abilityhigh' = 'Maths Ability (High)',
                               
                               'prop_ter:parent_degree1' = 'Parent Degree x HE Gross Enrolment Rates',
                               'prop_ter:parent_degree0' = 'No Parent Degree x HE Gross Enrolment Rates',
                               'prop_ter:math_abilitymiddle' = 'Maths Ability (Medium) x HE Gross Enrolment Rates',
                               'prop_ter:math_abilityhigh' = 'Maths Ability (High) x HE Gross Enrolment Rates',
                               'parent_degree0:math_abilitymiddle' = 'No Parent Degree x Maths Ability (Medium)',
                               'parent_degree0:math_abilityhigh' = 'No Parent Degree x Maths Ability (High)',
                               'parent_degree1:math_abilitymiddle' = 'Parent Degree x Maths Ability (Medium)',
                               'parent_degree1:math_abilityhigh' = 'Parent Degree x Maths Ability (High)',
                               
                               'prop_ter:parent_degree1:math_abilitymiddle' = 'Math Ability (Middle) x Parent Degree x HE Gross Enrolment Rates',
                               'prop_ter:parent_degree1:math_abilityhigh' = 'Math Ability (High) x Parent Degree x HE Gross Enrolment Rates',
                               
                               'prop_ter:parent_degree0:math_abilitymiddle' = 'Math Ability (Middle) x No Parent Degree x HE Gross Enrolment Rates',
                               'prop_ter:parent_degree0:math_abilityhigh' = 'Math Ability (High) x No Parent Degree x HE Gross Enrolment Rates'
                               ),
        #groups = list('Ref: Math Ability (Low) x No Parent Degree' = 13:14,
         #             'Ref: Math Ability (Low) x Parent Degree' = 15:16),
        custom.gof.rows = list('Constant' = c(coef(parent_math_lm)[1], 
                                              coef(parent_math_lm_edu_relev)[1]), 
                               'Constant SE' = c(summary(parent_math_lm)$coefficients[1, "Std. Error"], 
                                                 summary(parent_math_lm_edu_relev)$coefficients[1, "Std. Error"]), 
                               'Constant P-value' = c(summary(parent_math_lm)$coefficients[1, "Pr(>|t|)"], 
                                                      summary(parent_math_lm_edu_relev)$coefficients[1, "Pr(>|t|)"]), 
                               'Pseudo R-Squared' = c(parent_math_mcfadden, 
                                                      parent_math_edu_relev_mcfadden)),
        file ="tables/tbl4_ame_tripint_relev.doc")


#*-----------------------------------------------*
#* 7. Coefficient Plots -------------------------*
#*-----------------------------------------------*

library(broom)

#Extract prop_ter coefficient from each model, combine into single tibble

tidy_cnt = cnt_int_ame %>% tidy(conf.int = TRUE)
print(tidy_cnt, n = 60)
tidy_cnt_int = tidy_cnt %>% filter(str_detect(term, regex("\\bprop_ter:"))) %>% arrange(estimate)
tidy_cnt_int$term = str_replace(tidy_cnt_int$term, "prop_ter:cnt", "")

#Add country group effects to plot by those shapes
tidy_exp_gp = tertexp_cnt %>% dplyr::select(cnt, cnt_exp_gp) %>% distinct()

tidy_cnt_int_merg = merge(tidy_cnt_int, tidy_exp_gp, by.x = 'term', by.y = 'cnt')


#Coefficient Plot
group_plot = tidy_cnt_int_merg %>%
  # reorder the coefficients so that the largest is at the top of the plot
  #mutate(term = fct_reorder(term, estimate)) %>%
  ggplot(aes(reorder(term, estimate), estimate)) +
  geom_point(aes(shape = cnt_exp_gp), size = 3) +
  scale_shape_manual(values = c(15, 16, 17), name = 'Relative Expansion') +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high)) +
  # add in a dotted line at zero
  geom_hline(yintercept = 0, linetype = "dotted") +
  #scale_x_discrete()
  # remove the legend as the facet show that information
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90)) +
  # facet by type
  #facet_wrap(~type, scales = "free_y") +
  labs(
    x = "Expansion Effects by Country",
    y = "Coefficients"
  )

group_plot

#Coefficient Plot
group_plot_gp = tidy_gp_int %>%
  # reorder the coefficients so that the largest is at the top of the plot
  #mutate(term = fct_reorder(term, estimate)) %>%
  ggplot(aes(reorder(term, estimate), estimate)) +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high)) +
  # add in a dotted line at zero
  geom_hline(yintercept = 0, linetype = "dotted") +
  #scale_x_discrete()
  # remove the legend as the facet show that information
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90)) +
  # facet by type
  #facet_wrap(~type, scales = "free_y") +
  labs(
    x = "Expansion Effects by Country Expansion Level",
    y = "Coefficients"
  )

group_plot_gp


#*-----------------------------------------------*
#* 8. Effect Size Plots -------------------------*
#*-----------------------------------------------*

library(effects)
#Parental education
eff_par = effect("prop_ter:parent_degree", parent_lm)
eff_par_nm = eff_par[eff_par$x$parent_degree != 100]


plot(eff_par, xlab = "HE Gross Enrollment Rates", ylab = "Expectations of Completing University")
plot(effect("prop_ter:parent_degree", parent_lm), xlab = "HE Gross Enrollment Rates", ylab = "Expectations of Completing University")

#Gender & immigration 
plot(effect("prop_ter:female", fem_lm), xlab = "HE Gross Enrollment Rates", ylab = "Expectations of Completing University")
plot(effect("prop_ter:immigrant_status", immig_lm), xlab = "HE Gross Enrollment Rates", ylab = "Expectations of Completing University")


#Triple interaction effect size plot
install.packages("effects")
library(effects)
eff_deg_mat = effect("prop_ter:parent_degree:math_ability", parent_math_lm)

plot(eff_deg_mat, xlab = "HE Gross Enrollment Rates", ylab = "Expectations of Completing University")

eff_deg_mat_df = data.frame(eff_deg_mat)
ggplot(eff_deg_mat_df) + geom_line(aes(prop_ter, fit, ))+theme_bw()+
  xlab("HE Gross Enrollment Rates")+ylab("Expectations of Completing University")+
  theme(legend.position="bottom")


#*-----------------------------------------------*
#* 9. Other Code: Effect Size Plots  ------------*
#*-----------------------------------------------*

library(effects)
#Parental education
eff_par = effect("prop_ter:parent_degree", parent_lm)
eff_par_nm = eff_par[eff_par$x$parent_degree != 100]


plot(eff_par, xlab = "HE Gross Enrollment Rates", ylab = "Expectations of Completing University")
plot(effect("prop_ter:parent_degree", parent_lm), xlab = "HE Gross Enrollment Rates", ylab = "Expectations of Completing University")

#Gender & immigration 
plot(effect("prop_ter:female", fem_lm), xlab = "HE Gross Enrollment Rates", ylab = "Expectations of Completing University")
plot(effect("prop_ter:immigrant_status", immig_lm), xlab = "HE Gross Enrollment Rates", ylab = "Expectations of Completing University")


#Triple interaction effect size plot
install.packages("effects")
library(effects)
eff_deg_mat = effect("prop_ter:parent_degree:math_ability", parent_math_lm)

plot(eff_deg_mat, xlab = "HE Gross Enrollment Rates", ylab = "Expectations of Completing University")

eff_deg_mat_df = data.frame(eff_deg_mat)
ggplot(eff_deg_mat_df) + geom_line(aes(prop_ter, fit, ))+theme_bw()+
  xlab("HE Gross Enrollment Rates")+ylab("Expectations of Completing University")+
  theme(legend.position="bottom")

#Effects plot country gap

#Extract prop_ter coefficient from each model, combine into single tibble

tidy_gp = cnt_gp_ame %>% tidy(conf.int = TRUE)
print(tidy_gp, n = 60)
tidy_gp_int = tidy_gp %>% filter(str_detect(term, regex("\\bprop_ter:"))) %>% arrange(estimate)
tidy_gp_int$term = str_replace(tidy_gp_int$term, "prop_ter:cnt_exp_gp", "")


