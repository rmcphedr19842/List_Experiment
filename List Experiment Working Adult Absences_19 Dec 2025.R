library(foreign)
library(list)
library(lmerTest)
library(tidyverse)
library(svglite)
library(weights)
library(DHARMa)
library(tableone)
library(broom)
library(broom.mixed)
library(survey)
library(car)
library(specr)
library(emmeans)


#Last updated by CWW, 19 Dec 2025

options(max.print = 2000, scipen = 1000)

# (1) prep data ----
list.files()
data <- read.spss("List Expt Data.sav",to.data.frame = T)


#keep only those who are employed
data <- data %>% filter(EMPLOYMENT %in% c("Employee (Permanent)",
                                          "Employee (on Contract, Part-time, Temporary, or Internship)",
                                          "Employer (e.g., Operate own business WITH paid workers)",
                                          "Own Account Worker (e.g., Operate own business WITHOUT paid workers) / Freelancers",
                                          "Contributing Family Worker (helping in family business)"))


table(data$LISTEX1, useNA = "always")
table(data$EMPLOYMENT2, useNA = "always")
table(data$AGE_BANDS)
table(data$ETHNICITY)
table(data$GENDER)
table(data$CITIZENSHIP)

#randomisation check
balance_check <- CreateTableOne(factorVars = c("EMPLOYMENT2", "REGION_SG", 
                                               "EDUCATION", "CITIZENSHIP", "MARITAL",
                                               "CHILDREN", "DISABILITY", "HHINCOME", 
                                               "AGE_BANDS", "ETHNICITY", "GENDER"),
                                strata = c("LISTEX1"),
                                data = data[,c("LISTEX1", "EMPLOYMENT2", "REGION_SG", 
                                               "EDUCATION", "CITIZENSHIP", "MARITAL",
                                               "CHILDREN", "DISABILITY", "HHINCOME",
                                               "AGE_BANDS", "ETHNICITY", "GENDER")])

write.csv(as.data.frame(print(balance_check,
                              showAllLevels = TRUE,
                              test = TRUE,
                              quote = FALSE,
                              noSpaces = TRUE,
                              format = "p",
                              printToggle = FALSE)),
          "balance_check.csv")

chisq.test(table(data$LISTEX1, data$REGION_SG))


data$LIST.A.CON <- ifelse(data$LISTEX1 == "Condition A", 1, 0)
data$LIST.B.CON <- ifelse(data$LISTEX1 == "Condition B", 1, 0)

#randomisation check using logit
rand.check.model <- glm(LIST.A.CON ~ AGE_BANDS + GENDER + ETHNICITY + EMPLOYMENT + REGION_SG + EDUCATION + CITIZENSHIP + MARITAL + CHILDREN + DISABILITY + HHINCOME,
                        data = data, family = "binomial")
rand.check.model.null <-glm(LIST.A.CON ~ 1,
                            data = data, family = "binomial")

anova(rand.check.model.null, rand.check.model, test = "LRT")

summary(rand.check.model)

rand.check.model.output <- tidy(rand.check.model)

write.csv(rand.check.model.output, "balance_check_model.csv", row.names = F)

# generally okay. some imbalances in region & income


# (2) check for ceiling and floor effects ----
#LISTEX 2 (max 5)
wpct(data$LISTEX2)*100 #1.87% floor, 2.57% ceiling [<5%]

#LISTEX 3 (max 5)
wpct(data$LISTEX3)*100 #3.75% floor, 3.51% ceiling [<10%]

#LISTEX 4 (max 4)
wpct(data$LISTEX4)*100 #4.91% floor, 2.80% ceiling [<10%]

#LISTEX 5 (max 4)
wpct(data$LISTEX5)*100 #2.34% floor, 4.91% ceiling [<10%]


# (3) Analyse each list separately (between subjects) ----

data$LISTEX2 <- as.numeric(data$LISTEX2) - 1
data$LISTEX3 <- as.numeric(data$LISTEX3) - 1
data$LISTEX4 <- as.numeric(data$LISTEX4) - 1
data$LISTEX5 <- as.numeric(data$LISTEX5) - 1

### LIST A [LISTEX2 + LISTEX5] ###
mean(data$LISTEX2, na.rm = T)
mean(data$LISTEX5, na.rm = T)

# diff in means estimate = 39%
mean(data$LISTEX2, na.rm = T) - mean(data$LISTEX5, na.rm = T)

#create single outcome variable
data$LISTA.outcome <- ifelse(is.na(data$LISTEX2), data$LISTEX5, data$LISTEX2)

# ** diff in means estimate with covariate controls = 38% **
list.A.lm <- lm(LISTA.outcome ~ LIST.A.CON + GENDER + AGE_BANDS + ETHNICITY + EMPLOYMENT + 
                  REGION_SG + EDUCATION + CITIZENSHIP + MARITAL + CHILDREN + DISABILITY + HHINCOME, 
                data)

summary(list.A.lm)
vif(list.A.lm)
plot(list.A.lm) #diagnostics look okay

write.csv(tidy(list.A.lm), "list.A.lm.outputs.csv", row.names = F)

# *** Imai's estimate = 33% ***
list.A.imai <- ictreg(LISTA.outcome ~ 1, 
                      treat = "LIST.A.CON", J = 4, method = "ml", robust = F,
                      data = data)
plogis(list.A.imai$par.treat)

#test design effects
list.A.test <- ict.test(y = data$LISTA.outcome, treat = data$LIST.A.CON, J = 4)
list.A.test$p #p > 0.05, no design effects


#### LIST B [LISTEX3 + LISTEX4] ###
mean(data$LISTEX3, na.rm = T)
mean(data$LISTEX4, na.rm = T)

# diff in means estimate = 41% *
mean(data$LISTEX3, na.rm = T) - mean(data$LISTEX4, na.rm = T)

#create single outcome variable
data$LISTB.outcome <- ifelse(is.na(data$LISTEX3), data$LISTEX4, data$LISTEX3)

# ** diff in means estimate with covariate controls = 42% **
list.B.lm <- lm(LISTB.outcome ~ LIST.B.CON + GENDER + AGE_BANDS + ETHNICITY + EMPLOYMENT + 
                  REGION_SG + EDUCATION + CITIZENSHIP + MARITAL + CHILDREN + DISABILITY + HHINCOME, 
                data)
summary(list.B.lm)
plot(list.B.lm) #diagnostics look okay

write.csv(tidy(list.B.lm), "list.B.lm.outputs.csv", row.names = F)

# *** Imai's estimate = 40% ***
list.B.imai <- ictreg(LISTB.outcome ~ 1, 
                      treat = "LIST.B.CON", J = 4, method = "ml", robust = F,
                      data = data)
plogis(list.B.imai$par.treat)

#test design effects
list.B.test <- ict.test(y = data$LISTB.outcome, treat = data$LIST.B.CON, J = 4)
list.B.test$p # p > 0.05, no design effects

# (4) Combined double list experiment estimate (using lmer) ----
data_long <- pivot_longer(data = data, cols = c(LISTA.outcome,LISTB.outcome), names_to = "list_type", values_to = "y")

data_long$treatment <- ifelse(data_long$list_type== "LISTA.outcome" & data_long$LIST.A.CON==1, "treated",
                              ifelse(data_long$list_type == "LISTB.outcome" & data_long$LIST.B.CON==1, "treated","untreated"))
data_long$treatment <- relevel(as.factor(data_long$treatment), ref = "untreated")

### Without controls ###
list.AB.lmer <- lmer(y ~ treatment + list_type + (1|USERID), data_long)
summary(list.AB.lmer) # prevalence 40%

plotSimulatedResiduals(list.AB.lmer) #looks ok

### With controls ###
list.AB.lmer.controls <- lmer(y ~ treatment + list_type + GENDER + AGE_BANDS + ETHNICITY + EMPLOYMENT + 
                                REGION_SG + EDUCATION + CITIZENSHIP + MARITAL + CHILDREN + DISABILITY + HHINCOME + 
                                (1|USERID), data_long)
summary(list.AB.lmer.controls) # prevalence 40%

plotSimulatedResiduals(list.AB.lmer.controls) #looks ok

write.csv(as.data.frame(summary(list.AB.lmer.controls)$coef), "list.AB.lmer.controls.csv", row.names = T)


# (5) specification curve ----
data_long$treatment_num <- ifelse(data_long$treatment=="treated", 1, 0)
data_long$list_type_num <- ifelse(data_long$list_type=="LISTA.outcome",1,0)

#unweighted
specs_lmer <- setup(data = data_long,
                    y = "y",
                    x = c("treatment_num"), 
                    model = "lmer", 
                    controls = c("GENDER", "AGE_BANDS", "ETHNICITY", "EMPLOYMENT",
                                 "REGION_SG", "EDUCATION", "CITIZENSHIP", "MARITAL", 
                                 "CHILDREN", "DISABILITY", "HHINCOME"),
                    fun1 = function(x) tidy(x, conf.int = TRUE),
                    add_to_formula = "list_type_num + (1|USERID)")

specs_lmer$n_specs
specs_lmer_results <- specr(specs_lmer)

plot(specs_lmer_results,type = "curve", ci = F) + ylim(c(0.40102,0.40104))

# (6.1) Subgroup Analysis (INDUSTRY) ----
# Create industry clusters
data$industry <- case_match(as.character(data$EMPLOYMENT2),
                            c("Agriculture and Fishing",
                              "Mining and Quarrying",
                              "Electricity, Gas, Steam and Air-Conditioning Supply",
                              "Water Supply; Sewerage, Waste Management and Remediation Activities",
                              "Construction",
                              "Manufacturing") ~ "Primary & Industrial",
                            c("Wholesale Trade",
                              "Retail Trade",
                              "Transportation & Storage",
                              "Accommodation",
                              "Food & Beverage Services") ~ "Retail, Trade, Transport, Tourism & Hospitality",
                            c("Information & Communications (incl. software development, IT)",
                              "Finance & Insurance",
                              "Real Estate",
                              "Professional, Scientific & Technical Services",
                              "Administrative & Support Services") ~ "Professional & Business Services",
                            c( "Public Administration and Defence",
                               "Education & Academia",
                               "Health & Social Services") ~ "Public, Education, Health & Social Services",
                            c("Arts & Entertainment",
                              "Sports & Recreation") ~ "Arts, Leisure & Sports",
                            c("Others, please specify:") ~ "Others")

# manually assign open-ended responses to industry clusters
View(as.data.frame(data$EMPLOYMENT2_22OE))

data$industry[799] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[833] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[204] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[89] <- "Public, Education, Health & Social Services"
data$industry[334] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[349] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[178] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[548] <- "Professional & Business Services"
data$industry[283] <- "Professional & Business Services"
data$industry[310] <- "Public, Education, Health & Social Services"
data$industry[536] <- "Professional & Business Services"
data$industry[715] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[760] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[4] <- "Retail, Trade, Transport, Tourism & Hospitality" #put security under this bucket
data$industry[261] <- "Retail, Trade, Transport, Tourism & Hospitality" #put security under this bucket
data$industry[301] <- "Retail, Trade, Transport, Tourism & Hospitality" #put security under this bucket
data$industry[332] <- "Retail, Trade, Transport, Tourism & Hospitality" #put security under this bucket
data$industry[371] <- "Professional & Business Services"
data$industry[611] <- "Professional & Business Services"
data$industry[291] <- "Professional & Business Services"
data$industry[774] <- "Professional & Business Services"
data$industry[32] <- "Professional & Business Services"
data$industry[183] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[99] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[633] <- "Public, Education, Health & Social Services"
data$industry[97] <- "Primary & Industrial"
data$industry[836] <- "Public, Education, Health & Social Services"
data$industry[800] <- "Public, Education, Health & Social Services"
data$industry[621] <- "Public, Education, Health & Social Services"
data$industry[389] <- "Public, Education, Health & Social Services"
data$industry[768] <- "Professional & Business Services"
data$industry[795] <- "Professional & Business Services"
data$industry[20] <- "Primary & Industrial"
data$industry[160] <- "Primary & Industrial"
data$industry[382] <- "Primary & Industrial"
data$industry[431] <- "Primary & Industrial"
data$industry[270] <- "Primary & Industrial"
data$industry[385] <- "Public, Education, Health & Social Services"
data$industry[647] <- "Professional & Business Services"
data$industry[189] <- "Professional & Business Services"
data$industry[843] <- "Professional & Business Services"
data$industry[831] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[749] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[819] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[545] <- "Public, Education, Health & Social Services"
data$industry[607] <- "Public, Education, Health & Social Services"
data$industry[690] <- "Professional & Business Services"
data$industry[781] <- "Professional & Business Services"
data$industry[342] <- "Professional & Business Services"
data$industry[691] <- "Primary & Industrial"
data$industry[143] <- "Primary & Industrial"
data$industry[269] <- "Primary & Industrial"
data$industry[380] <- "Primary & Industrial"
data$industry[683] <- "Primary & Industrial"
data$industry[793] <- "Primary & Industrial"
data$industry[566] <- "Primary & Industrial"
data$industry[317] <- "Public, Education, Health & Social Services"
data$industry[285] <- "Professional & Business Services" #ecommerce
data$industry[166] <- "Retail, Trade, Transport, Tourism & Hospitality" #put domestic helper here
data$industry[132] <- "Retail, Trade, Transport, Tourism & Hospitality" #put domestic helper here
data$industry[186] <- "Retail, Trade, Transport, Tourism & Hospitality" #put domestic helper here
data$industry[248] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[220] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[758] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[812] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[410] <- "Professional & Business Services"
data$industry[112] <- "Professional & Business Services"
data$industry[137] <- "Professional & Business Services"
data$industry[718] <- "Retail, Trade, Transport, Tourism & Hospitality"
data$industry[177] <- "Retail, Trade, Transport, Tourism & Hospitality"

View(as.data.frame(data[,c("EMPLOYMENT2_22OE", "industry")]))

table(data$industry) 
#(1) Professional & Business (299)
#(2) Primary & Industrial (217)
#(3) Retail, Trade, Transport, Tourism & Hospitality (202)
#(4) Public, Education, Health & Social Services (122)
#(5) Arts, Leisure & Sports (15) << LOW SAMPLE SIZE, EXCLUDE. 

data_long <- left_join(x = data_long, y = data[,c("USERID", "industry")], by = "USERID")

### Industry cluster as a moderator ###

list.AB.lmer.industrymod <- lmer(y ~ treatment*industry + list_type + GENDER + AGE_BANDS + ETHNICITY + EMPLOYMENT + 
                                   REGION_SG + EDUCATION + CITIZENSHIP + MARITAL + CHILDREN + DISABILITY + HHINCOME + 
                                   (1|USERID), data_long[data_long$industry!="Arts, Leisure & Sports",])

summary(list.AB.lmer.industrymod)

plotSimulatedResiduals(list.AB.lmer.industrymod)

write.csv(as.data.frame(summary(list.AB.lmer.industrymod)$coef), "list.AB.lmer.industrymod.csv", row.names = T)

industrymod_results <- emmeans(object = list.AB.lmer.industrymod, 
                               ~ treatment | industry, 
                               nuisance = c("GENDER", "ETHNICITY", "REGION_SG", "EDUCATION", "CITIZENSHIP", "MARITAL"), #nuisance factors that may not interact with our outcome chosen to reduce computational complexity
                               type = "response", rg.limit = 2000000)

industrymod_results_comparisons <- contrast(industrymod_results,method = "revpairwise")

write.csv(as.data.frame(industrymod_results_comparisons), "industrymod_results_comparisons.csv", row.names = F)

#robustness checks (balance, ceiling/floor effects, design effects)
industry_vector <- unique(data[data$industry != "Arts, Leisure & Sports",]$industry)

robust_checks_industry <- data.frame(industry = character(4),
                                     n.conditionA = numeric(4),
                                     p.ceiling.floorA.treatment = numeric(4),
                                     p.ceiling.floorA.control = numeric(4),
                                     pval.design.effectA = numeric(4),
                                     n.conditionB = character(4),
                                     p.ceiling.floorB.treatment = numeric(4),
                                     p.ceiling.floorB.control = numeric(4),
                                     pval.design.effectB = numeric(4)
)

for (i in 1:4) {
  
  robust_checks_industry$industry[i] <- industry_vector[i]
  
  data_temp <- subset(x = data, industry == industry_vector[i])
  
  robust_checks_industry$n.conditionA[i] <- table(data_temp$LISTEX1)[1]
  
  robust_checks_industry$p.ceiling.floorA.treatment[i] <- (length(which(data_temp$LISTEX2==0))+length(which(data_temp$LISTEX2==5)))*100/nrow(data_temp[data_temp$LISTEX1=="Condition A",])
  
  robust_checks_industry$p.ceiling.floorA.control[i] <- (length(which(data_temp$LISTEX5==0))+length(which(data_temp$LISTEX5==4)))*100/nrow(data_temp[data_temp$LISTEX1=="Condition A",])
  
  #test design effects
  list.A.temp <- ict.test(y = data_temp$LISTA.outcome, treat = data_temp$LIST.A.CON, J = 4)
  robust_checks_industry$pval.design.effectA[i] <- list.A.temp$p #p > 0.05, no design effects
  
  
  robust_checks_industry$n.conditionB[i] <- table(data_temp$LISTEX1)[2]
  
  robust_checks_industry$p.ceiling.floorB.treatment[i] <- (length(which(data_temp$LISTEX3==0))+length(which(data_temp$LISTEX3==5)))*100/nrow(data_temp[data_temp$LISTEX1=="Condition B",])
  
  robust_checks_industry$p.ceiling.floorB.control[i] <- (length(which(data_temp$LISTEX4==0))+length(which(data_temp$LISTEX4==4)))*100/nrow(data_temp[data_temp$LISTEX1=="Condition B",])
  
  #test design effects
  list.B.temp <- ict.test(y = data_temp$LISTB.outcome, treat = data_temp$LIST.B.CON, J = 4)
  robust_checks_industry$pval.design.effectB[i] <- list.B.temp$p #p > 0.05, no design effects
  
}

write.csv(t(robust_checks_industry), "robust_checks_industry.csv", row.names = T)


# (6.2) Subgroup Analysis (AGE GROUP) - NOT REPORTED ----
# redefine create age bands
table(data$AGE_BANDS)
data$AGE_BANDS2 <- case_match(data$AGE_BANDS,
                              c("Under 16 years",
                                "16-24 years",
                                "25-35 years",
                                "36-44 years") ~ "under 45",
                              c("45-54 years",
                                "55-64 years",
                                "65 + years") ~ "45 plus")
table(data$AGE_BANDS2)

data_long <- left_join(x = data_long, y = data[,c("USERID", "AGE_BANDS2")], by = "USERID")

### Age band as a moderator ###
list.AB.lmer.agemod <- lmer(y ~ treatment*AGE_BANDS2 + list_type + GENDER + ETHNICITY + EMPLOYMENT + 
                              REGION_SG + EDUCATION + CITIZENSHIP + MARITAL + CHILDREN + DISABILITY + HHINCOME + 
                              (1|USERID), data_long)

plotSimulatedResiduals(list.AB.lmer.agemod)
summary(list.AB.lmer.agemod)

write.csv(as.data.frame(summary(list.AB.lmer.agemod)$coef), "list.AB.lmer.agemod.csv", row.names = T)

agemod_results <- emmeans(object = list.AB.lmer.agemod, 
                          ~ treatment | AGE_BANDS2, 
                          nuisance = c("GENDER", "ETHNICITY", "REGION_SG", "EDUCATION", "CITIZENSHIP", "MARITAL"), 
                          type = "response", rg.limit = 200000)

agemod_results_comparisons <- contrast(agemod_results,method = "revpairwise")

write.csv(as.data.frame(agemod_results_comparisons), "agemod_results_comparisons.csv", row.names = F)


#robustness checks (balance, ceiling/floor effects, design effects)
age_vector <- unique(data$AGE_BANDS2)

robust_checks_age <- data.frame(age_band = character(2),
                                n.conditionA = numeric(2),
                                p.ceiling.floorA.treatment = numeric(2),
                                p.ceiling.floorA.control = numeric(2),
                                pval.design.effectA = numeric(2),
                                n.conditionB = character(2),
                                p.ceiling.floorB.treatment = numeric(2),
                                p.ceiling.floorB.control = numeric(2),
                                pval.design.effectB = numeric(2)
)

for (i in 1:2) {
  
  robust_checks_age$age_band[i] <- age_vector[i]
  
  data_temp <- subset(x = data, AGE_BANDS2 == age_vector[i])
  
  robust_checks_age$n.conditionA[i] <- table(data_temp$LISTEX1)[1]
  
  robust_checks_age$p.ceiling.floorA.treatment[i] <- (length(which(data_temp$LISTEX2==0))+length(which(data_temp$LISTEX2==5)))*100/nrow(data_temp[data_temp$LISTEX1=="Condition A",])
  
  robust_checks_age$p.ceiling.floorA.control[i] <- (length(which(data_temp$LISTEX5==0))+length(which(data_temp$LISTEX5==4)))*100/nrow(data_temp[data_temp$LISTEX1=="Condition A",])
  
  #test design effects
  list.A.temp <- ict.test(y = data_temp$LISTA.outcome, treat = data_temp$LIST.A.CON, J = 4)
  robust_checks_age$pval.design.effectA[i] <- list.A.temp$p #p > 0.05, no design effects
  
  
  robust_checks_age$n.conditionB[i] <- table(data_temp$LISTEX1)[2]
  
  robust_checks_age$p.ceiling.floorB.treatment[i] <- (length(which(data_temp$LISTEX3==0))+length(which(data_temp$LISTEX3==5)))*100/nrow(data_temp[data_temp$LISTEX1=="Condition B",])
  
  robust_checks_age$p.ceiling.floorB.control[i] <- (length(which(data_temp$LISTEX4==0))+length(which(data_temp$LISTEX4==4)))*100/nrow(data_temp[data_temp$LISTEX1=="Condition B",])
  
  #test design effects
  list.B.temp <- ict.test(y = data_temp$LISTB.outcome, treat = data_temp$LIST.B.CON, J = 4)
  robust_checks_age$pval.design.effectB[i] <- list.B.temp$p #p > 0.05, no design effects
  
}

write.csv(t(robust_checks_age), "robust_checks_age.csv", row.names = T)

# (7) Summary of direct question ----
wpct(data$DIRECTIQN)

wpct(data[data$industry=="Primary & Industrial",]$DIRECTIQN)
wpct(data[data$industry=="Professional & Business Services",]$DIRECTIQN)
wpct(data[data$industry=="Public, Education, Health & Social Services",]$DIRECTIQN)
wpct(data[data$industry=="Retail, Trade, Transport, Tourism & Hospitality",]$DIRECTIQN)


nrow(data[data$industry!= "Arts, Leisure & Sports",])
chisq.test(table(data[data$industry!= "Arts, Leisure & Sports",]$industry, 
                 data[data$industry!= "Arts, Leisure & Sports",]$DIRECTIQN))

data$DIRECTIQN_num <- ifelse(data$DIRECTIQN == "Yes", 1, 0)
summary(glm(DIRECTIQN_num~industry, data[data$industry!= "Arts, Leisure & Sports",], family = "binomial"))

# NOT REPORTED
wpct(data[data$AGE_BANDS2=="under 45",]$DIRECTIQN)
wpct(data[data$AGE_BANDS2=="45 plus",]$DIRECTIQN)

