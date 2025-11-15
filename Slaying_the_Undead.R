#################Slaying the Undead: How Long Does It Take to Kill Zombie Papers?###########
setwd("...")

install.packages("survival")
install.packages("survminer")  
install.packages("readxl")
install.packages("flexsurv")
install.packages("randomForestSRC")
install.packages("rstanarm")
install.packages("timereg")
install.packages("rms")
install.packages("SurvMetrics")
install.packages("brms")
install.packages("coxphf")
install.packages("coxphw")
install.packages("glmnet")
install.packages("coxme")
install.packages("survcompare")
install.packages("pec")
install.packages("frailtypack")
install.packages("dotwhisker")
install.packages("margins")
library(survival)
library(survminer)
library(readxl)
library(dplyr)
library(car)
library(flexsurv)
library(randomForestSRC)
library(rstanarm)
library(timereg)
library(rms)
library(splines)
library(SurvMetrics)
library(brms)
library(pec)  
library(deSolve)
library(ggplot2)
library(coxphf)
library(coxphw)
library(glmnet)
library(MASS)
library(coxme)
library(riskRegression)
library(pec)
library(frailtypack)
library(dotwhisker)
library(ggeffects)
library(optimx)
library(deSolve)
library(boot)


###########Database (import the main dataset)
retraction_survival = read_excel("~/Documents/Working Section/Economic Publications/2023/Joëts2023_survival/retraction_survivalV3.xlsx")

retraction_survival$event = as.numeric(retraction_survival$event)
retraction_survival$time = as.numeric(retraction_survival$time)
retraction_survival$Investigation1 = as.numeric(retraction_survival$Investigation1) #Investigation1 denotes investigation by publisher/journal
retraction_survival$Investigation2 = as.numeric(retraction_survival$Investigation2) #Investigation2 denotes investigation by company/institution/third party

####Cleaning (outliers) + transforming
Q3 = quantile(retraction_survival$time, 0.75)
IQR = IQR(retraction_survival$time)
upper_bound = Q3 + 2 * IQR
high_outliers = retraction_survival$time[retraction_survival$time > upper_bound]
outlier_indices = which(retraction_survival$time > upper_bound)
retraction_survival2 = retraction_survival[-outlier_indices, ]

# Create the data frame with meaningful column names 
covariatess <- data.frame(
  'Year publication' = retraction_survival2$year_original,
  Area1 = retraction_survival2$Area1,
  Area2 = retraction_survival2$Area2,
  Area3 = retraction_survival2$Area3,
  Area4 = retraction_survival2$Area4,
  Area5 = retraction_survival2$Area5,
  Area6 = retraction_survival2$Area6,
  Area7 = retraction_survival2$Area7,
  Area8 = retraction_survival2$Area8,
  Area9 = retraction_survival2$Area9,
  Area10 = retraction_survival2$Area10,
  Area11 = retraction_survival2$Area11,
  Area12 = retraction_survival2$Area12,
  Area13 = retraction_survival2$Area13,
  Area14 = retraction_survival2$Area14,
  Area15 = retraction_survival2$Area15,
  Area16 = retraction_survival2$Area16,
  Area17 = retraction_survival2$Area17,
  Area18 = retraction_survival2$Area18,
  Area19 = retraction_survival2$Area19,
  Area20 = retraction_survival2$Area20,
  Area21 = retraction_survival2$Area21,
  Area22 = retraction_survival2$Area22,
  Area24 = retraction_survival2$Area24,
  Biggest = retraction_survival2$biggest10,
  Predatory = retraction_survival2$Predatory,
  Asia = retraction_survival2$Asia,
  'North America' = retraction_survival2$North_America,
  'North Europe' = retraction_survival2$Northern_Europe,
  'Middle East' = retraction_survival2$Middle_East,
  'West Europe' = retraction_survival2$Western_Europe,
  'Central Europe' = retraction_survival2$Central_Europe,
  Africa = retraction_survival2$Africa,
  'South America' = retraction_survival2$South_America,
  Oceania = retraction_survival2$Oceania,
  'East Europe' = retraction_survival2$Eastern_Europe,
  'South Europe' = retraction_survival2$Southern_Europe,
  'Inter collaboration' = retraction_survival2$international_collab,
  'Number authors' = retraction_survival2$number_authors,
  Paywalled = retraction_survival2$Paywalled,
  Ethics = retraction_survival2$various_ethical_violation,
  Data = retraction_survival2$Data_issues,
  Results = retraction_survival2$Results_issues,
  Authorship = retraction_survival2$Authorship_issues,
  Peer = retraction_survival2$Peer_review_editorial_issues,
  Plagiarism = retraction_survival2$Duplication_plagiarism_issue,
  References = retraction_survival2$referencing_issue,
  Miscommunication = retraction_survival2$Miscommunication,
  None = retraction_survival2$non_reportable,
  'Journal/Publishers' = retraction_survival2$Investigation1,
  'Third Party' = retraction_survival2$Investigation2
)

##Names for Area are below as reported in Table A.1 in Appendix A
#Computer Science; Data Science, Information Systems; Robotics = Area1
#Pharmacology, Toxicology and Pharmaceutics = Area2	
#Medicine = Area3	
#Engineering = Area4
#Biochemistry, Genetics and Molecular Biology = Area5
#Chemistry engineering; Chemistry; Material Sciences = Area6
#Physics	= Area7
#Neuroscience = Area8
#Earth and Planetary Sciences; Environmental Science; Ecology; Energy = Area9	
#Arts and Humanities; History	= Area10
#Immunology; Microbiology; Virology	= Area11
#Business; Management; Accounting	= Area12
#Sociology; Anthropology; Ethnology	= Area13
#Multidisciplinary	= Area14
#Psychology	= Area15
#Mathematics	= Area16
#Agricultural and Biological Sciences = Area17	
#Economics; Finance; Econometrics	= Area18
#Dentistry	= Area19
#Veterinary	= Area20
#Education	= Area21
#Law; Administrative Science; Military Science	= Area22
#Geography	= Area23
#Political Science = Area24

####Calculate + plot the correlation matrix (as reported in Figure A.3 Appendix A)
correlation_covariates = cor(covariatess, use = "pairwise.complete.obs")

# Create a heatmap with proper variable names
heatmap(correlation_covariates, Colv = NA, Rowv = NA, 
        labRow = colnames(covariatess), labCol = colnames(covariatess), 
        scale = "none", cexRow = 0.6, cexCol = 0.6)

###########Kaplan-Meier non-parametric analysis (for Figure 6)
#Survival object
surv_object = Surv(time = retraction_survival2$time, event = retraction_survival2$event)
km_fit = survfit(Surv(time, event) ~ 1, data = retraction_survival2)
plot(km_fit, 
     xlab = "Time", 
     ylab = "Survival Probability", 
     main = "Kaplan-Meier Curve", 
     conf.int = TRUE,
     cex.lab = 0.8,     # Reduces the size of axis labels
     cex.main = 0.8,    # Reduces the size of the main title
     cex.axis = 0.8     # Reduces the size of the axis tick labels
)


##########################


###########Empirical analysis

#######Proportional hazard model
retraction_survival$Investigation1 = as.numeric(retraction_survival$Investigation1)
retraction_survival$Investigation2 = as.numeric(retraction_survival$Investigation2)
retraction_survival2 = retraction_survival[,-c(1:3, 5:7, 31, 32, 33, 36, 49, 50, 52)] #drop some specific columns

###Cox Proportional Hazards Model (drop Area23, Central_America, withdraw to avoid multicolinearity)
cox_fit= coxph(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                + Asia + North_America + Western_Europe + Central_Europe + Africa
                + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                + international_collab + log(number_authors + 1) + Paywalled + various_ethical_violation
                + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues + non_reportable
                + Duplication_plagiarism_issue + referencing_issue + Miscommunication
                + Investigation1 + Investigation2, data = retraction_survival2, ties = 'breslow', robust = T, x = TRUE)

##Diagnostics of proportional hazard (Table B.1 in Appendix B)
#PH test
zph_km = cox.zph(cox_fit, transform = "km")
print(zph_km)

###Cox Frailty (computationally intense)
names(retraction_survival2)[names(retraction_survival2) == "areas journals"] = "journal_area"
retraction_survival2$geographical_zone = as.factor(retraction_survival2$geographical_zone)
levels(retraction_survival2$geographical_zone)[levels(retraction_survival2$geographical_zone) == "Caribbean"] = "Central America"
retraction_survival2$Journal = as.factor(retraction_survival2$Journal)
retraction_survival2$journal_area = as.factor(retraction_survival2$journal_area)
retraction_survival2$Publisher = as.factor(retraction_survival2$Publisher)

cox_frailty = coxme(Surv(time, event) ~ year_original + biggest10 + Predatory 
                    +  international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                    + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                    + Duplication_plagiarism_issue + referencing_issue + withdraw + Miscommunication + non_reportable
                    + Investigation1 + Investigation2 + (1|journal_area) + (1|geographical_zone) + (1|Publisher)
                    , data = retraction_survival2, ties = "breslow")
rand_effects_cox_frailty = ranef(cox_frailty, condVar = TRUE)
print(rand_effects_cox_frailty$geographical_zone)

predicted_risks = predict(cox_frailty, type = "risk")
concordance_info = concordance(Surv(retraction_survival2$time, retraction_survival2$event) ~ predicted_risks)
c_index = concordance_info$concordance

cox_frailty_fixed_effect = coxme(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                                 + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                                 + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                                 + Asia + North_America + Western_Europe + Central_Europe + Africa
                                 + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                                 + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                                 + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                                 + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                                 + Investigation1 + Investigation2 +  (1|journal_area) + (1|geographical_zone) + (1|Publisher), 
                                 data = retraction_survival2, ties = "breslow")

predicted_risks2 = predict(cox_frailty_fixed_effect, type = "risk")
concordance_info2 = concordance(Surv(retraction_survival2$time, retraction_survival2$event) ~ predicted_risks2)
c_index2 = concordance_info2$concordance


#######Non proportional hazard model
###Weighted Estimation in Cox Regression 
cox_fit_weighted= coxphw(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
               + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
               + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
               + Asia + North_America + Middle_East + Western_Europe + Central_Europe + Africa
               + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
               + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
               + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
               + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
               + Investigation1 + Investigation2, data = retraction_survival2, robust = TRUE, x = TRUE)


###AFT model for non-proportional (each with different distribution assumption)
aft_fit1 = survreg(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                   + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                   + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                   + Asia + North_America + Western_Europe + Central_Europe + Africa + Middle_East
                   + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                   + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                   + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                   + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                   + Investigation1 + Investigation2 , data = retraction_survival2, robust = TRUE, dist = "weibull")

aft_fit2 = survreg(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                   + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                   + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                   + Asia + North_America + Western_Europe + Central_Europe + Africa
                   + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                   + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                   + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                   + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                   + Investigation1 + Investigation2 , data = retraction_survival2, robust = TRUE, dist = "lognormal")

aft_fit3 = survreg(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                   + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                   + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                   + Asia + North_America + Western_Europe + Central_Europe + Africa
                   + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                   + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                   + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                   + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                   + Investigation1 + Investigation2 , data = retraction_survival2, robust = TRUE, dist = "gaussian")

###Random forest survival 
rsf_fit = rfsrc(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                + Asia + North_America + Western_Europe + Central_Europe + Africa
                + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                + Investigation1 + Investigation2, bootstrap =  "by.root", perf.type = ,save.memory = FALSE, seed = 100, data = retraction_survival2) #splitrule:logrank; nodesize:15;

##########################
#######Comparisons (out-of-sample to avoid overfitting) 

##Out-of-sample design
set.seed(1)
train_index = sample(1:nrow(retraction_survival2), 0.7 * nrow(retraction_survival2))
train_data = retraction_survival2[train_index, ]
test_data = retraction_survival2[-train_index, ]
colnames(train_data)[colnames(train_data) == "Record ID"] <- "id"
colnames(test_data)[colnames(test_data) == "event"] <- "status"

###Fit all models in training sample
cox_fit_out= coxph(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                   + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                   + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                   + Asia + North_America +Middle_East +Western_Europe + Central_Europe + Africa
                   + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                   + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                   + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                   + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                   + Investigation1 + Investigation2, data = train_data, ties = 'breslow', x = TRUE)

cox_fit_weighted_out= coxphw(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                             + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                             + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                             + Asia + North_America +Middle_East +Western_Europe + Central_Europe + Africa
                             + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                             + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                             + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                             + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                             + Investigation1 + Investigation2, data = train_data, x = TRUE)

cox_frailty_out = coxme(Surv(time, event) ~ year_original + biggest10 + Predatory 
                    +  international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                    + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                    + Duplication_plagiarism_issue + referencing_issue + withdraw + Miscommunication + non_reportable
                    + Investigation1 + Investigation2 + (1|journal_area) + (1|geographical_zone) + (1|Publisher)
                    , data = train_data, ties = "breslow")

cox_frailty_fixed_effect_out = coxme(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                                 + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                                 + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                                 + Asia + North_America + Western_Europe + Central_Europe + Africa
                                 + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                                 + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                                 + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                                 + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                                 + Investigation1 + Investigation2 +  (1|journal_area) + (1|geographical_zone) + (1|Publisher), 
                                 data = train_data, ties = "breslow")

aft_fit1_out = survreg(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                       + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                       + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                       + Asia + North_America +Middle_East +Western_Europe + Central_Europe + Africa
                       + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                       + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                       + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                       + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                       + Investigation1 + Investigation2, data = train_data, dist = "weibull")

aft_fit2_out = survreg(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                       + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                       + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                       + Asia + North_America +Middle_East +Western_Europe + Central_Europe + Africa
                       + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                       + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                       + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                       + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                       + Investigation1 + Investigation2, data = train_data, dist = "lognormal")

aft_fit3_out = survreg(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                       + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                       + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                       + Asia + North_America +Middle_East +Western_Europe + Central_Europe + Africa
                       + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                       + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                       + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                       + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                       + Investigation1 + Investigation2, data = train_data, dist = "gaussian")

rsf_fit_out = rfsrc(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                    + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                    + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                    + Asia + North_America +Middle_East +Western_Europe + Central_Europe + Africa
                    + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                    + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                    + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                    + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                    + Investigation1 + Investigation2, save.memory = FALSE, seed = 100, data = train_data)

distime = rsf_fit_out$time.interest  #get the survival time of events
med_index = median(1:length(distime))  #the index of median survival time of events

mat_cox_out = predictSurvProb(cox_fit_out, test_data, distime)  #get the survival probability matrix
vec_cox_out = mat_cox_out[ ,med_index]  #median survival probability of all samples
mat_cox2_out = predict(cox_fit_weighted_out, newdata = test_data, type ="risk")  
vec_cox2_out = mat_cox2_out[ ,med_index] 

#
mat_aft1_out = predictSurvProb2survreg(aft_fit1_out, test_data, distime)  
vec_aft1_out = as.vector(mat_aft1_out[ ,med_index])  
mat_aft2_out = predictSurvProb2survreg(aft_fit2_out, test_data, distime)  
vec_aft2_out = mat_aft2_out[ ,med_index]  
mat_aft3_out = predictSurvProb2survreg(aft_fit3_out, test_data, distime)  
vec_aft3_out = mat_aft3_out[ ,med_index]  
#
mat_rsf_out = predict(rsf_fit_out, test_data)$survival
vec_rsf_out = mat_rsf_out[ ,med_index] 


####Check performance
##Out-of-sample
time_test = test_data$time
event_test = test_data$event
surv_object_test = as.vector(Surv(time_test, event_test))

#Concordance
c_index_cox = concordance(cox_fit_out, newdata = test_data)
c_index_coxw = mean(concord(cox_fit_weighted_out))
c_index_aft1 = concordance(aft_fit1_out, newdata = test_data)
c_index_aft2 = concordance(aft_fit2_out, newdata = test_data)
c_index_aft3 = concordance(aft_fit3_out, newdata = test_data)
c_index_rfs = get.cindex(rsf_fit_out$yvar[,1], rsf_fit_out$yvar[,2], rsf_fit_out$predicted.oob)


#Cox 1
#Cindex_cox = Cindex(Surv(time_test, event_test), vec_cox_out) #maximize
BS_cox = Brier(Surv(time_test, event_test), vec_cox_out) #minimize
IBS_cox = IBS(Surv(time_test, event_test), mat_cox_out) #minimize
IAE_cox = IAEISE(Surv(time_test, event_test), mat_cox_out)[1]#minimize
ISE_cox = IAEISE(Surv(time_test, event_test), mat_cox_out)[2]#minimize

#Cox 2
#Cindex_cox2 = Cindex(Surv(time_test, event_test), vec_cox2_out)
BS_cox2 = Brier(Surv(time_test, event_test), vec_cox2_out)
IBS_cox2 = IBS(Surv(time_test, event_test), mat_cox2_out)
IAE_cox2 = IAEISE(Surv(time_test, event_test), mat_cox2_out)[1]
ISE_cox2 = IAEISE(Surv(time_test, event_test), mat_cox2_out)[2]

#AFT 1
#Cindex_aft1 = Cindex(Surv(time_test, event_test), vec_aft1_out)
BS_aft1 = Brier(Surv(time_test, event_test), vec_aft1_out)
IBS_aft1 = IBS(Surv(time_test, event_test), mat_aft1_out)
IAE_aft1 = IAEISE(Surv(time_test, event_test), mat_aft1_out)[1]
ISE_aft1 = IAEISE(Surv(time_test, event_test), mat_aft1_out)[2]

#AFT 2
#Cindex_aft2 = Cindex(Surv(time_test, event_test), vec_aft2_out)
BS_aft2 = Brier(Surv(time_test, event_test), vec_aft2_out)
IBS_aft2 = IBS(Surv(time_test, event_test), mat_aft2_out)  
IAE_aft2 = IAEISE(Surv(time_test, event_test), mat_aft2_out)[1]
ISE_aft2 = IAEISE(Surv(time_test, event_test), mat_aft2_out)[2]

#AFT 3
#Cindex_aft2 = Cindex(Surv(time_test, event_test), vec_aft2_out)
BS_aft3 = Brier(Surv(time_test, event_test), vec_aft3_out)
IBS_aft3 = IBS(Surv(time_test, event_test), mat_aft3_out)  
IAE_aft3 = IAEISE(Surv(time_test, event_test), mat_aft3_out)[1]
ISE_aft3 = IAEISE(Surv(time_test, event_test), mat_aft3_out)[2]

#Random forest
#Cindex_rsf = Cindex(Surv(time_test, event_test), vec_rsf_out)
BS_rsf = Brier(Surv(time_test, event_test), vec_rsf_out)
IBS_rsf = IBS(Surv(time_test, event_test), mat_rsf_out)  
IAE_rsf = IAEISE(Surv(time_test, event_test), mat_rsf_out)[1]
ISE_rsf = IAEISE(Surv(time_test, event_test), mat_rsf_out)[2]

##########################

#######Sensitivity to time frame: 2-years, 2 to 5 years, >5 years estimations with AFT-Weibull
# Define cutoffs for retraction duration
early_cutoff = 365 * 2  # 2 years
mid_cutoff = 365 * 5    # 5 years

# Subset data into early, mid, and late retractions
early_retractions = retraction_survival2[retraction_survival2$time <= early_cutoff, ]
mid_retractions = retraction_survival2[retraction_survival2$time > early_cutoff & retraction_survival2$time <= mid_cutoff, ]
late_retractions = retraction_survival2[retraction_survival2$time > mid_cutoff, ]

# AFT model with different time horizon (Weibull)
aft_early = survreg(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                    + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                    + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                    + Asia + North_America + Western_Europe + Central_Europe + Africa + Middle_East
                    + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                    + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                    + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                    + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                    + Investigation1 + Investigation2, data = early_retractions, dist = "weibull")

aft_mid = survreg(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                  + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                  + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                  + Asia + North_America + Western_Europe + Central_Europe + Africa + Middle_East
                  + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                  + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                  + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                  + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                  + Investigation1 + Investigation2, data = mid_retractions, dist = "weibull")

aft_late = survreg(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                   + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                   + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
                   + Asia + North_America + Western_Europe + Central_Europe + Africa + Middle_East + Northern_Europe +
                   + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                   + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                   + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                   + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                   + Investigation1 + Investigation2, data = late_retractions, dist = "weibull")


##########################

#######Marginal effect (section 3.2)
## Compute marginal effects for each retraction reason while holding other covariates constant (default values drawn from model specification)
# To customize: modify the 'terms' argument to change the focus of the analysis—for example, by switching between "Data_issues", "Area", or "Region"—to replicate specific figures or explore alternative scenarios.
marginal_effect_data_issue <- predict_response(aft_fit1, terms = c("year_original[1980,1990,2000,2010,2020]","Data_issues", "Area2"), type = "survival")
marginal_effect_result_issue <- predict_response(aft_fit1, terms = c("year_original[1980,1990,2000,2010,2020]","Results_issues", "Area2"), type = "survival")
marginal_effect_plagia_issue <- predict_response(aft_fit1, terms = c("year_original[1980,1990,2000,2010,2020]","Duplication_plagiarism_issue", "Area2"), type = "survival")
marginal_effect_data_issue_early <- predict_response(aft_mid, terms = c("year_original[1980,1990,2000,2010,2020]","Data_issues", "Area2"), type = "survival")
marginal_effect_result_issue_early <- predict_response(aft_mid, terms = c("year_original[1980,1990,2000,2010,2020]","Results_issues", "Area2"), type = "survival")
marginal_effect_plagia_issue_early <- predict_response(aft_mid, terms = c("year_original[1980,1990,2000,2010,2020]","Duplication_plagiarism_issue", "Area2"), type = "survival")

marginal_effect_data_issue_mid <- predict_response(aft_mid, terms = c("year_original[1980,1990,2000,2010,2020]","Data_issues", "Area18"), type = "survival")
marginal_effect_result_issue_mid <- predict_response(aft_mid, terms = c("year_original[1980,1990,2000,2010,2020]","Results_issues", "Area18"), type = "survival")
marginal_effect_plagia_issue_mid <- predict_response(aft_mid, terms = c("year_original[1980,1990,2000,2010,2020]","Duplication_plagiarism_issue", "Area18"), type = "survival")

marginal_effect_data_issue_late <- predict_response(aft_late, terms = c("year_original[1980,1990,2000,2010,2020]","Data_issues", "Area2"), type = "survival")
marginal_effect_result_issue_late <- predict_response(aft_late, terms = c("year_original[1980,1990,2000,2010,2020]","Results_issues", "Area2"), type = "survival")
marginal_effect_plagia_issue_late <- predict_response(aft_late, terms = c("year_original[1980,1990,2000,2010,2020]","Duplication_plagiarism_issue", "Area2"), type = "survival")


# Plot the marginal effects for peer review/editorial issues
filtered_data <- marginal_effect_plagia_issue %>% 
  filter(facet == 1)
plot(filtered_data) +
  ggtitle("Marginal Effects of Data issues on Retraction Time") +
  xlab(c("Years")) +
  ylab("Predicted Time to Retraction")

##########################

#############Theoretical model and simulation (section 4)

###Isolated effect
aft_coef = coef(aft_fit1)

# Function to calculate predicted time to retraction based on AFT model
compute_time_to_retraction <- function(covariates, beta) {
  log_time <- sum(covariates * beta)  # Calculate log(time) from baselines_covariates and AFT coefficients
  print(log_time) # Check if this is abnormally high
  time_to_retraction <- exp(log_time)  # Exponentiate to get time
  return(time_to_retraction)
}

# Define the baseline covariates for simulation
baseline_covariates <- c(
  intercept = 1,
  year_original = 2020,               # Year the paper was published
  Area1 = 0, Area2 = 0, Area3 = 0,    # Area of research
  Area4 = 0, Area5 = 0, Area6 = 0,
  Area7 = 0, Area8 = 0, Area9 = 0,
  Area10 = 0, Area11 = 0, Area12 = 0,
  Area13 = 0, Area14 = 0, Area15 = 0,
  Area16 = 0, Area17 = 0, Area18 = 0, 
  Area19 = 0, Area20 = 0, Area21 = 0,
  Area22 = 0, Area24 = 0,
  biggest10 = 0,                      # Not in the biggest 10 journals
  Predatory = 0,                      # The journal is predatory
  Asia = 0,                           # Paper Asia
  Africa = 0,                         # Paper Africa
  Oceania = 0,                        # Paper Oceania
  Middle_East = 0,
  Northern_Europe = 0,
  Western_Europe = 0,                # Paper Northern Europe
  Central_Europe = 0,                 # Paper Central Europe
  Eastern_Europe = 0,                 # Paper Eastern Europe
  Southern_Europe = 0,                # Paper Southern Europe
  North_America = 0,                  # Paper North America
  South_America = 0,                  # Paper South America
  log_number_authors = log(3 + 1),    # 5 authors on the paper (can be changed)
  international_collab = 0,           # international collaboration
  Paywalled = 0,                       # No paywalled journal
  various_ethical_violation = 0,      # No ethical violation
  Data_issues = 1,                    # The paper has data issues
  Results_issues = 1,                 # No results issues
  Authorship_issues = 0,              # No authorship issues
  Peer_review_editorial_issues = 0,   # No peer review/editorial issues
  Duplication_plagiarism_issue = 1,   # No duplication/plagiarism issue
  referencing_issue = 0,              # No referencing issue
  Miscommunication = 0,               # No miscommunication
  non_reportable = 0,                 # No non reportable
  Investigation1 = 0,                 # No investigation
  Investigation2 = 0                  # No investigation
)

# Calculate the predicted time to retraction for the baseline scenario
time_to_retraction_baseline = compute_time_to_retraction(baseline_covariates, aft_coef)
print(time_to_retraction_baseline)


# Define the negative logistic decay model with T-driven retraction rate
zombie_paper_model <- function(t, state, parameters) {
  Z <- state["Z"]  # Access Z from the state vector
  with(as.list(parameters), {
    # Retraction rate based on time to retraction
    retraction_rate <- 1 / T
    
    # Calculate dZ/dt
    dZ <- -retraction_rate * (Z-K)
    return(list(c(dZ = dZ)))  # Name dZ for output consistency
  })
}

# Parameters
initial_state = c(Z = 1000)  # Starting with 1000 zombie papers
carrying_capacity = 50  # set carrying capacity (K) 5% of initial zombie population
parameters = list(T = time_to_retraction_baseline, K = carrying_capacity)

# Simulate the decay of zombie papers over time (e.g., 5000 days)
time_sequence <- seq(0, 5000, by = 1)
output <- ode(y = initial_state, times = time_sequence, func = zombie_paper_model, parms = parameters, method = "bdf")

# Convert output to data frame for plotting
output_df <- as.data.frame(output)
#head(output_df)

# Plot the results: number of zombie papers over time
#plot(output_df$time, output_df$Z, type = "l", col = "black", ylim = c(0, initial_state["Z"]),
#     xlab = "Time (days)", ylab = "Number of Zombie Papers", main = "Gompertz Decay Model of Zombie Papers")
plot(output_df$time, output_df$Z, type = "l", col = "black", lty = 1, ylim = c(0, initial_state["Z"]),
     xlab = "Time (days)", ylab = "Number of Zombie Papers", main = "Impact of Editorial Policies on Zombie Decay")
abline(h = parameters$K, col = "red", lty = 2) # Add carrying capacity line
#lines(output_df$time, output_df$Z, col = "gray30")  # 2010
#lines(output_df$time, output_df$Z, col = "gray50")  # 2000
#lines(output_df$time, output_df$Z, col = "gray70")  # 1990
#lines(output_df$time, output_df$Z, col = "gray90")  # 1980
#legend("topright", legend = c("2020", "2010", "2000", "1990", "1980"), col = c("black","gray30","gray50", "gray70","gray90"), lty = 1, cex = 0.7)

##Data intervention
# Simulate a policy scenario where Data_issues are reduced by 30%
policy_covariates <- baseline_covariates
policy_covariates["Data_issues"] <- 0.7 * policy_covariates["Data_issues"]

# Calculate the predicted time to retraction for the policy scenario
time_to_retraction_policy <- compute_time_to_retraction(policy_covariates, aft_coef)
print(time_to_retraction_policy)
# Update parameters for the policy scenario
parameters_policy <- list(T = time_to_retraction_policy, K = carrying_capacity)

# Simulate the policy scenario
output_policy <- ode(y = initial_state, times = time_sequence, func = zombie_paper_model, parms = parameters_policy, method = "bdf")

# Convert output to data frame for plotting
output_policy_df <- as.data.frame(output_policy)
#head(output_policy_df)

# Plot output_policy_df# Plot the policy scenario results alongside the baseline scenario
lines(output_policy_df$time, output_policy_df$Z, col = "green", lty = 2)  # Data transparency (30%)

##Result intervention
# Simulate a policy scenario where Results_issues are reduced by 30%
policy_covariates_result <- baseline_covariates
policy_covariates_result["Results_issues"] <- 0.7 * policy_covariates_result["Results_issues"]

# Calculate the predicted time to retraction for the policy scenario
time_to_retraction_policy_result <- compute_time_to_retraction(policy_covariates_result, aft_coef)
print(time_to_retraction_policy_result)
# Update parameters for the policy scenario
parameters_policy_result <- list(T = time_to_retraction_policy_result, K = carrying_capacity)

# Simulate the policy scenario
output_policy_result <- ode(y = initial_state, times = time_sequence, func = zombie_paper_model, parms = parameters_policy_result, method = "bdf")

# Convert output to data frame for plotting
output_policy_result_df <- as.data.frame(output_policy_result)
#head(output_policy_result_df)

# Plot output_policy_df# Plot the policy scenario results alongside the baseline scenario
lines(output_policy_result_df$time, output_policy_result_df$Z, col = "darkorange", lty = 3)  # Replicability/ reproducibility (30%)

##Plagiarism intervention
# Simulating a policy intervention to reduce duplication/plagiarism issues by 60%
policy_covariates_plagiarism <- baseline_covariates
policy_covariates_plagiarism["Duplication_plagiarism_issue"] <- 0.7 * policy_covariates_plagiarism["Duplication_plagiarism_issue"]

# Recalculate time to retraction for the policy scenario
time_to_retraction_plagiarism <- compute_time_to_retraction(policy_covariates_plagiarism, aft_coef)

# Update parameters and run the simulation for the policy scenario
parameters_plagiarism <- list(T = time_to_retraction_plagiarism, K = carrying_capacity)
output_plagiarism <- ode(y = initial_state, times = time_sequence, func = zombie_paper_model, parms = parameters_plagiarism)

# Convert to data frame and plot
output_plagiarism_df <- as.data.frame(output_plagiarism)
lines(output_plagiarism_df$time, output_plagiarism_df$Z, col = "red", lty = 4)  # Plagiarism detection (30%)

# Adding a detailed legend with line styles
legend("topright", 
       legend = c("Baseline", 
                  "Improve Data Transparency (30%)", 
                  "Improve Replicability/Reproducibility (30%)", 
                  "Improve Plagiarism Detection (30%)"), 
       col = c("black", "green", "darkorange", "red"), 
       lty = c(1, 2, 3, 4), cex = 0.7)

# Compute the speed of decay (rate of change) over time
output_plagiarism_df$decay_rate <- c(-diff(output_plagiarism_df$Z) / diff(output_plagiarism_df$time), NA)
#mean(abs(output_df$decay_rate), na.rm = TRUE)
#max(abs(output_df$decay_rate), na.rm = TRUE)

# Time to 50% and 75% Reduction
output_plagiarism_df$time[which.min(abs(output_plagiarism_df$Z - 500))]
output_plagiarism_df$time[which.min(abs(output_plagiarism_df$Z - 250))]

# Max Decay Rate
max(output_plagiarism_df$decay_rate, na.rm = TRUE)

# Survival Rate at 1000 Days
output_plagiarism_df$Z[which(output_plagiarism_df$time == 1000)] / initial_state["Z"] * 100


##########################

####Optimization (section 4.3)
# Baseline parameters
T0 <- time_to_retraction_baseline  # Baseline time to retraction without interventions
alpha_1 <- abs(aft_coef["Data_issues"])   # Coefficient for Data transparency impact
alpha_2 <- abs(aft_coef["Results_issues"])   # Coefficient for Results reproducibility impact
alpha_3 <- abs(aft_coef["Duplication_plagiarism_issue"])  # Coefficient for Plagiarism detection impact
initial_state <- c(Z = 1000)  # Starting number of zombie papers
carrying_capacity <- 50       # Target minimum population of zombie papers

# Define range of penalty values
lambda_values <- seq(1, 10, by = 0.5)
zombie_populations <- numeric(length(lambda_values))
intervention_levels <- matrix(0, nrow = length(lambda_values), ncol = 3)

# Set up the time sequence for simulations
time_sequence <- seq(0, 1000, by = 1)

# Define the objective function with penalty for interventions
objective_function <- function(p, lambda) {
  p1 <- p[1]
  p2 <- p[2]
  p3 <- p[3]
  
  # Adjusted retraction time with intervention levels
  T <- max(T0 - (alpha_1 * p1 + alpha_2 * p2 + alpha_3 * p3), 0.1)  # Minimum value to prevent zero T
  
  # Update parameters and simulate the model
  parameters <- list(T = T, K = carrying_capacity)
  output <- ode(y = initial_state, times = time_sequence, func = zombie_paper_model, parms = parameters, method = "bdf")
  output_df <- as.data.frame(output)
  
  # Extract zombie population at 1000 days
  long_term_population <- output_df$Z[which(output_df$time == 1000)]
  
  # Penalty term for high intervention levels
  penalty <- lambda * (p1^2 + p2^2 + p3^2)
  
  # Return objective function (minimize zombie population with penalty)
  return(long_term_population + penalty)
}

# Loop through lambda values
for (i in seq_along(lambda_values)) {
  lambda <- lambda_values[i]
  
  # Run optimization for each lambda value
  opt_results <- optimx(par = c(0.3, 0.3, 0.3), 
                        fn = function(p) objective_function(p, lambda),
                        method = "L-BFGS-B", 
                        lower = c(0, 0, 0), 
                        upper = c(1, 1, 1))
  
  # Store results if optimization is successful
  if (!is.null(opt_results)) {
    intervention_levels[i, ] <- c(opt_results$p1, opt_results$p2, opt_results$p3)
    zombie_populations[i] <- opt_results$value - lambda * (opt_results$p1^2 + opt_results$p2^2)
  } else {
    intervention_levels[i, ] <- NA
    zombie_populations[i] <- NA
  }
}

# Plot 1: Equilibrium Plot - Optimal Intervention Levels vs Penalty
matplot(lambda_values, intervention_levels, type = "l", lty = 1, lwd = 2,
        col = c("green", "orange", "red"),
        xlab = "Penalty (lambda)", ylab = "Optimal Intervention Levels",
        main = "Equilibrium of Intervention Levels vs Penalty")
legend("topright", legend = c("Data Transparency", "Results Reproducibility", "Plagiarism Detection"),
       col = c("green", "orange", "red"), lty = 1, cex = 0.8)

# Plot 2: Equilibrium Trade-off - Zombie Population vs Penalty (lambda)
plot(lambda_values, zombie_populations, type = "l", col = "black", lwd = 2,
     xlab = "Penalty (lambda)", ylab = "Zombie Population at 1000 days",
     main = "Equilibrium of Zombie Population with Respect to Penalty")

# Highlight the minimum zombie population
min_zombie_population <- min(zombie_populations, na.rm = TRUE)
optimal_lambda <- lambda_values[which.min(zombie_populations)]
points(optimal_lambda, min_zombie_population, col = "black", pch = 19)
text(optimal_lambda, min_zombie_population, 
     labels = paste("Optimal λ  =", round(optimal_lambda, 2)), pos = 4, col = "black")

# Plot 3: Trade-off between zombie population and intervention levels
matplot(intervention_levels, zombie_populations, type = "l", lty = 1, lwd = 2,
        col = c("green", "orange", "red"),
        xlab = "Optimal Intervention Levels", ylab = "Zombie Population at 1000 days",
        main = "Trade-off Between Zombie Population and Intervention Levels")
legend("topright", legend = c("Data Transparency", "Results Reproducibility", "Plagiarism Detection"),
       col = c("green", "orange", "red"), lty = 1, cex = 0.8)

# Add a point to indicate the optimal intervention mix
points(optimal_interventions, rep(min_zombie_population, 3), col = "black", pch = 19)

# Label the optimal interventions directly on the plot
text(optimal_interventions, rep(min_zombie_population, 3),
     labels = round(optimal_interventions, 4), pos = 3, col = "black", cex = 0.7)

# Annotate the minimum zombie population on the y-axis
axis(4, at = min_zombie_population, labels = round(min_zombie_population, 2), col.axis = "blue", las = 2)



##########################
####Theoretical derivation (Appendix C)
# Define parameters
Z0 <- 1000          # Initial number of zombie papers
K <- 50             # Carrying capacity
time <- seq(0, 1000, by = 1)  # Time from 0 to 1000 days

# Define different values for T to simulate various editorial policies
T_values <- c(100, 500, 1000)  # Low T (fast decay), medium T, high T (slow decay)

# Create a data frame to store results for each T value
derivation <- data.frame(
  time = rep(time, times = length(T_values)),
  Z = unlist(lapply(T_values, function(T) K + (Z0 - K) * exp(-time / T))),
  T = factor(rep(T_values, each = length(time)))
)

# Plot the decay dynamics
ggplot(derivation, aes(x = time, y = Z, color = T)) +
  geom_line(size = 1) +
  scale_y_continuous(limits = c(0, Z0)) +
  labs(
    title = "Theoretical Decay of Zombie Papers Over Time",
    x = "Time (days)",
    y = "Number of Zombie Papers",
    color = "Time to Retraction (T)",
    subtitle = "Effect of Different Editorial Policies on Zombie Paper Decay"
  ) +
  theme_minimal() +
  geom_hline(yintercept = K, linetype = "dashed", color = "red") +
  annotate("text", x = max(time) * 0.8, y = K + 20, label = "Carrying Capacity (K)", color = "red")+
  theme(legend.position = "bottom")

##########################
####Robustness check

####AFT Boostrap (table B.4 in Appendix B)
# Define the number of bootstrap iterations
n_boot <- 1000  # Adjust the number of iterations based on your needs

# Create a matrix to store bootstrap estimates
coef_matrix <- matrix(NA, nrow = n_boot, ncol = length(coef(aft_fit1)))

# Run the bootstrap
set.seed(123)  # For reproducibility
for (i in 1:n_boot) {
  # Sample the data with replacement
  boot_data <- late_retractions[sample(1:nrow(late_retractions), replace = TRUE), ]
  
  # Fit the AFT model to the bootstrap sample with error handling
  boot_fit <- tryCatch({
    survreg(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
            + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
            + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory 
            + Asia + North_America + Western_Europe + Central_Europe + Africa + Middle_East
            + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
            + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
            + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
            + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
            + Investigation1 + Investigation2, 
            data = boot_data, 
            robust = TRUE, 
            dist = "weibull")
  }, error = function(e) NULL)  # Return NULL if the model fitting fails
  
  # Store the coefficients if the model fit succeeded
  if (!is.null(boot_fit)) {
    coef_matrix[i, ] <- coef(boot_fit)
  }
}

# Remove rows with NA values
valid_coef_matrix <- coef_matrix[complete.cases(coef_matrix), ]

# Analyze bootstrap results
coef_means <- colMeans(valid_coef_matrix)
coef_sds <- apply(valid_coef_matrix, 2, sd)

# Display results
results <- data.frame(
  Coefficient = names(coef(aft_fit1)),
  Mean = coef_means,
  SD = coef_sds,
  Lower_CI = coef_means - 1.96 * coef_sds,  # 95% CI lower bound
  Upper_CI = coef_means + 1.96 * coef_sds   # 95% CI upper bound
)

# Print the bootstrap results
print(results)

#####Re-run AFT model with new predatory categories (table B.3 in Appendix B)
retraction_survival2_new <- read_excel("~/Documents/Working Section/Economic Publications/2023/Joëts2023_survival/RP/retraction_survival2_new.xlsx")
aft_fit_new = survreg(Surv(time, event) ~ year_original + Area1 + Area2 + Area3 + Area4 + Area5 + Area6 + Area7 + Area8
                   + Area9 + Area10 + Area11 + Area12 + Area13 + Area14 + Area15 + Area16 + Area17 
                   + Area18 + Area19 + Area20 + Area21 + Area22 + Area24 + biggest10 + Predatory_new + Grey 
                   + Asia + North_America + Western_Europe + Central_Europe + Africa + Middle_East
                   + South_America + Oceania + Western_Europe + Eastern_Europe + Southern_Europe 
                   + international_collab + log(number_authors+1) + Paywalled + various_ethical_violation
                   + Data_issues + Results_issues + Authorship_issues + Peer_review_editorial_issues
                   + Duplication_plagiarism_issue + referencing_issue + Miscommunication + non_reportable
                   + Investigation1 + Investigation2 , data = retraction_survival2_new, robust = TRUE, dist = "weibull")
summary(aft_fit_new)


