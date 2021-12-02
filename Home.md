R SCRIPT AND STATA-DO-FILE
This document contains R-codes and STATA commands used in the research assignments called:
Machine learning Algorithms for predicting COVID-19 mortality determinants in South
Africa
#Implementing K-means clustering to obtain a grouping variable
# Loading Libraries
require(rsparkling)
require(DescTools)
require(GGally)
require(multcomp)
require(leaps)
require(olsrr)
require(data.table)
require(car)
require(mgcv)
require(psych)
require(recoder)
require(ggplot2)
require(devtools)
require(bindrcpp)
require(plyr)
require(readstata13)
require(data.table)
require(readxl)
require(mice)
require(NbClust)
require(factoextra)
require(epiDisplay)
require(splines)
require(cluster)
---------------------------------------DATA CLUSTERING-------------------------------------
#-------------------------Performing K-mean clustering to generate a categorical feature called CLUSTER----
#----------------------------------------cluster generation----------------------------------------------------------
set.seed(6)
wcss = vector()
for (i in 1:10) wcss[i] = sum(kmeans(DATA_2022[-1], i)$withinss)
plot(1:10,
wcss,
type = 'b',
main = paste('The Elbow Method'),
xlab = 'Number of clusters',
ylab = 'WCSS')
# Fitting K-Means to the dataset------------------------------
set.seed(29)
kmeans = kmeans(x = DATA_2022[-1], centers = 4)
y_kmeans = kmeans$cluster
# Visualising the clusters--------------------------------------
require(cluster)
kmean_model <- kmeans(DATA_2022[-1], centers = 4)
str(kmean_model)
#fviz_nbclust(DATA_2021, kmeans, method = "wss")
#fviz_nbclust(DATA_2021, kmeans, method = "silhouette")
fviz_cluster(kmean_model, data = DATA_2022[-1])
kmean_model_cluster <- as.data.frame(kmean_model$cluster)
names(kmean_model_cluster)[1] <- 'class'
#kmean_model_cluster$class <- as.character(kmean_model_cluster)
#kmean_model_cluster$class <- as.numeric(kmean_model_cluster)
#kmean_model_cluster$class <- as.factor(ifelse(kmean_model_cluster=='1',1,0))
CLUSTER<-kmean_model_cluster$class
DATA_2021$CLUSTER<-CLUSTER #assigning the new feature to the dataset
write.csv(DATA_2021,"DATA_2021_FINAL.csv") #TAKE THIS DATASET TO STATA CODE---------------
#-----------------------------------------------------------------------------------------------------------------------
#Implementation of Artificial Neural Network in R
#------------------------------------------------------------------------------------------------------------------------
Loading libraries
library(caTools)
library(h2o)
library(sparklyr)
library(ggplot2)
library(ggrepel)
library(readxl)
library(caTools)
library(h2o)
library(sparklyr)
library(ggplot2)
library(ggrepel)
library(readxl)
library(nnet)
library(neuralnet)
library(NeuralNetTools)
library(plyr)
library(rattle)
library(caret)
setting working directory
setwd("C:/Users/Administrator/Desktop/DATA_ANALYSIS_DISSERTATION/PROJECT_DATA")
FINAL_COVID_DATA <- read_excel("DATA_2021_FINAL_1.xlsx")
attach(FINAL_COVID_DATA)
#View(FINAL_COVID_DATA)
#FINAL_COVID_DATA<-FINAL_COVID_DATA[,c(4,2,5,6,18,20,21,26)]
set.seed(333)
split = sample.split(FINAL_COVID_DATA$discharge_death, SplitRatio = 0.80)
training_set = subset(FINAL_COVID_DATA, split == TRUE)
test_set = subset(FINAL_COVID_DATA, split == FALSE)
# Feature Scaling
FINAL_COVID_DATA$discharge_death=as.character(FINAL_COVID_DATA$discharge_death)
FINAL_COVID_DATA$discharge_death=as.numeric(FINAL_COVID_DATA$discharge_death)
names(FINAL_COVID_DATA)
str(FINAL_COVID_DATA)
library(neuralnet)
set.seed(333)
n <- neuralnet(discharge_death~.,
data = training_set,
hidden = 3,
err.fct = "ce",
linear.output = FALSE,
lifesign = 'full',
rep = 2,
algorithm = "slr",
stepmax = 150000)
# Prediction #----------------------------------------------------------------------------------
output3 <- compute(n, test_set[,-1])
head(output3$net.result)
head(test_set[1,])
results3 <- data.frame(DataAsli=test_set$discharge_death, Prediksi=output3$net.result)
results3
roundedresults3 <- sapply(results3, round, digits=0)
roundedresults3
actual1 <- round(test_set$discharge_death, digits = 0)
prediction3 <- round(output3$net.result, digits = 0)
mtab3 <- table(actual1,prediction3)
mtab3
confusionMatrix(mtab3)
#plot-------------------------------------------------
library(neuralnet)
str(n)
plot(n, rep = "best")
par(mar = numeric(4), family = 'serif')
plotnet(n, alpha = 0.6)
# varimportance plot 2--------------------------------------
garson(n)
lekprofile(n, group_vals = 4, group_show = TRUE)
olden(n)
lekprofile(n, group_vals = 4)
*************************************************************************************
*PROJECT DO-FILE (STATA)
*EMMANUEL CHIMBUNDE------------------------------------------------------------------------------------------------------
*THIS IS CONTINUATION OF R script---------------------------
import excel "C:\Users\Administrator\Desktop\SUBMISSION_1\PROJECT_DATA\DATA_2021_FINAL.xlsx", sheet("DATA_2021_FINAL") firstrow
*****************outcome variable---------------------------------------------------------------------------------------
*discharge_death *************
label define discharge_deathlabel 0 "discharge" 1 "dead"
label values discharge_death discharge_deathlabel
tab discharge_death
*age*----------------------------------------------------------------------------------------------------------------------------------
sum age, detail
*Cluster*------------------------------------------------------------------------------------------------------------------------------
label define CLUSTERlabel 1 "Cluster_1" 2 "Cluster_2" 3 "Cluster_3" 4 "Cluster_4"
label values CLUSTER CLUSTERlabel
tab CLUSTER
*summary of age by discharge_death-----------------------------------------------------------------------------------------
summarize age
summarize age if discharge_death==0
summarize age if discharge_death==1
hist age
*summary of pf_ratio by discharge_death--------------------------------------------------------------------------------
summarize pf_ratio
summarize pf_ratio if discharge_death==0
summarize pf_ratio if discharge_death==1
hist pf_ratio
*summary of fi02 by discharge_death--------------------------------------------------------------------------------
summarize fi02
summarize fi02 if discharge_death==0
summarize fi02 if discharge_death==1
*summary of pf_ratio by discharge_death--------------------------------------------------------------------------------
summarize symp_bp_sys
summarize symp_bp_sys if discharge_death==0
summarize symp_bp_sys if discharge_death==1
*summary of pulse by discharge_death--------------------------------------------------------------------------------
summarize pulse
summarize pulse if discharge_death==0
summarize pulse if discharge_death==1
*summary of age by Cluster------------------------------------------------------------------------------------------------------
summarize age
summarize age if CLUSTER==1
summarize age if CLUSTER==2
summarize age if CLUSTER==3
summarize age if CLUSTER==4
tab CLUSTER discharge_death, row
*symp-------------------------------------------------------------------------------------------------------------------------------
*tab Symptoms
*hiv_status_1
label define hiv_status_1label 0 "no" 1 "yes"
label values hiv_status_1 hiv_status_1label
*intubstatus-------------------------------------------------------------------------------------------------------------
label define intubstatuslabel 0 "no" 1 "yes"
label values intubstatus intubstatuslabel
*asthma
label define asthmalabel 0 "no" 1 "yes"
label values asthma asthmalabel
*Symptoms
label define symp_severe_critical1label 0 "no" 1 "yes"
label values symp_severe_critical1 symp_severe_critical1label
tab symp_severe_critical1
*bmi--------------------
label define bmilabel 0 "low" 1 "high"
label values bmi bmilabel
*Como
label define COMOlabel 0 "no" 1 "yes"
label values COMO COMOlabel
**Length of Hosp_duratin**
sum Hosp_duratin, detail
gen Hosp_duration = Hosp_duratin
recode Hosp_duration 15/max=0 0=1 1/3=2 4/7=3 8/14=4
label define Hosp_duration 0 "15+" 1 "0" 2 "1-3" 3 "4-7" 4 "8-14"
label values Hosp_duration Hosp_duratinlabel
tab Hosp_duration
*Histogram to check distributions
hist Hosp_duratin, by(discharge_death) freq
graph box Hosp_duratin by(discharge_death)
graph box age, by(discharge_death)
graph box Hosp_duratin by(CLUSTER)
*Descriptive statistics// To describe individual characteristics of covid-19 patients*
*********************************************************************************************************************************************************
*ssc install table1
table1, vars(intubstatus cat\symp_severe_critical1 cat\gender cat\bmi cat\COMO cat\ CLUSTER cat\hiv_status_1 cat\ asthma cat\) by(discharge_death) saving(Chief.xlsx, replace)
i.hiv_status_1 i.Tb_previous
*ssc install table1_mc
*************************************************************************************
*Standard Univariate Logistic regression* To determine risk factors associated with mortality*
*********************************************************************************************************************************************************
*Univariate Analysis
*Assess association between age and COVID-19 mortality*
tab age discharge_death , row exact
logit discharge_death age , or nolog
*Asses association between fi02 and COVID-19 mortality**
logit discharge_death fi02 , or nolog
*Asses association between pulse and COVID-19 mortality**
logit discharge_death pulse , or nolog
*Asses association between symp_oxyg_sat and COVID-19 mortality**
logit discharge_death symp_oxyg_sat , or nolog
*Asses association between tb_previous1 and COVID-19 mortality**
logit discharge_death tb_previous1 , or nolog
*Asses association between antibiotics and COVID-19 mortality**
logit discharge_death antibiotics , or nolog
*Asses association between cluster and COVID-19 mortality**
tab CLUSTER discharge_death , row exact
logit discharge_death i.CLUSTER , or nolog
*Asses association between sex and COVID-19 mortality**
tab COMO discharge_death , row exact
logit discharge_death i.COMO , or nolog
*Asses association between HIV and COVID-19 mortality**
tab asthma discharge_death , row exact
logit discharge_death i.asthma, or nolog
*Asses association between presence of symptoms and COVID-19 mortality**
tab symp_severe_critical1 discharge_death , row exact
logit discharge_death i.symp_severe_critical1, or nolog
*Asses association between presence of pf_ratio and COVID-19 mortality**
logit discharge_death pf_ratio, or nolog
*Asses association between intubstatus and COVID-19 mortality**
tab intubstatus discharge_death , row exact
logit discharge_death i.intubstatus , or nolog
*Asses association between asthma and COVID-19 mortality**
tab asthma discharge_death , row exact
logit discharge_death i.asthma , or nolog
tab bmi discharge_death , row exact
logit discharge_death i.bmi , or nolog
*Asses association between age and COVID-19 mortality**
tab age discharge_death , row exact
logit discharge_death age , or nolog
*Asses association between diab_mellitus1 and COVID-19 mortality**
tab diab_mellitus1 discharge_death , row exact
logit discharge_death i.diab_mellitus1 , or nolog
*Asses association between variables and COVID-19 mortality**
tab hiv_status_1 discharge_death , row exact
logit discharge_death i.hiv_status_1 , or nolog
logit discharge_death i.hiv_status_1 , or nolog
logit discharge_death i.CLUSTER , or nolog
tab symp_severe_critical1
logit discharge_death i.symp_oxyg_sat , or nolog
logit discharge_death i.CLUSTER , or nolog
tab discharge_death i.CLUSTER, row
************************
*Multivariate analysis*
************************
**WITHOUT SPLINES*****************************************************************************************
logistic discharge_death age pf_ratio fi02 i.COMO i.CLUSTER i.symp_severe_critical1 i.asthma i.symp_oxyg_sat
*WITH SPLINES***********************************************************************************************************************
*generating splines***********************************************************************
mkspline fi021 20 fi022 30 fi023 40 fi024 50 fi025 60 fi026=pf_ratio,marginal
bsspline fi021 20 fi022 30 fi023 40 fi024 50 fi025 60 fi026=pf_ratio,marginal
mkspline pf_ratio1 20 pf_ratio2 30 pf_ratio3 40 pf_ratio4 50 pf_ratio5 60 pf_ratio6=pf_ratio,marginal
bsspline pf_ratio1 20 pf_ratio2 30 pf_ratio3 40 pf_ratio4 50 pf_ratio5 60 pf_ratio6=pf_ratio,margina
*fitting a model with splines*********************************************************************************
logistic discharge_death age fi02 pf_ratio1-pf_ratio2 i.intubstatus i.COMO i.CLUSTER i.symp_severe_critical1 i.asthma i.symp_oxyg_sat
Assess the Goodness-of-Fit and Performance of the Model*
*Hosmer-Lemeshow Goodness-of-Fit Test/ number of groups (10)*
estat gof, group(10) table
