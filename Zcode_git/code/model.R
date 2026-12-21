# load packages
library(dplyr)
library(data.table)
library(dlnm)
library(survival)
library(splines)
library(here)

#### load health data ####
# zcode patients
df_z <- readRDS(here("data", "sample_data_zcode.rds"))
# non zcode patients
df_n <- readRDS(here("data", "sample_data_nozcode.rds"))

season = "Warm"
disease = "CVD"
z = "POVERTY"

#### model specifications ####

# quantile of daily mean temperature
exp <-"TAvg_q"

# contrast
contrast_75 = 0.75
contrast_25 = 0.25
contrast_50 = 0.5
contrast_95 = 0.95

result_75 = NULL
result_95 = NULL

############# DLNM IN CONDITIONAL LOGISTIC REGRESSION ###########

######### Z -code model #############
#Create crossbasis
exp_col = c(exp, paste0(exp,".lag1"), paste0(exp,".lag2"))
cb1.temp <- crossbasis(df_z[,exp_col],argvar = list(fun = 'ns',df = 3), arglag = list(fun = 'integer'))

cb1.dew <- crossbasis(df_z[,c("DewTemp", "DewTemp.lag1", "DewTemp.lag2")],argvar = list(fun = 'ns',df = 3), arglag = list(fun = 'integer'))

#formula
formula_dlnm <- as.formula(case_shuffle~cb1.temp+cb1.dew+ns(DoY,4)+as.factor(HOLIDAY_FO)+strata(ID))

#Model run
fit_dlnm <- clogit(formula_dlnm,data = df_z)

#Prediction
cb1.pred1 <- crosspred(cb1.temp,fit_dlnm, cen = contrast_25, at = contrast_75, cumul = T)
cb1.pred2 <- crosspred(cb1.temp,fit_dlnm, cen = contrast_50, at = contrast_95, cumul = T)
cb1.pred3 <- crosspred(cb1.temp,fit_dlnm, cen = contrast_50, cumul = T)


# output
tmp.z = data.frame(season = season, disease = disease, zcode = z, z = "Z-code")

# 75 vs 25
matfit = cb1.pred1$matfit
colnames(matfit) = paste0("matfit", colnames(matfit))
matse = cb1.pred1$matse
colnames(matse) = paste0("matse", colnames(matse))
cumfit = cb1.pred1$cumfit
colnames(cumfit) = paste0("cumfit", colnames(cumfit))
cumse = cb1.pred1$cumse
colnames(cumse) = paste0("cumse", colnames(cumse))

output.75 = cbind(tmp.z, matfit, matse, cumfit, cumse)
result_75 = rbind(result_75, output.75)

# 95 vs 50
matfit = cb1.pred2$matfit
colnames(matfit) = paste0("matfit", colnames(matfit))
matse = cb1.pred2$matse
colnames(matse) = paste0("matse", colnames(matse))
cumfit = cb1.pred2$cumfit
colnames(cumfit) = paste0("cumfit", colnames(cumfit))
cumse = cb1.pred2$cumse
colnames(cumse) = paste0("cumse", colnames(cumse))

output.95 = cbind(tmp.z, matfit, matse, cumfit, cumse)
result_95 = rbind(result_95, output.95)

# curves
temp.Z = data.frame(x = cb1.pred3$predvar, OR = cb1.pred3$allRRfit, 
                    low = cb1.pred3$allRRlow, high = cb1.pred3$allRRhigh,
                    type = "Z-code", disease = disease)

########## Non-Z model ###########
cb1.temp <- crossbasis(df_n[,exp_col], argvar = list(fun = 'ns',df = 3), arglag = list(fun = 'integer'))
cb1.dew <- crossbasis(df_n[,c("DewTemp", "DewTemp.lag1", "DewTemp.lag2")], argvar = list(fun = 'ns',df = 3), arglag = list(fun = 'integer'))


#Model run
fit_dlnm <- clogit(formula_dlnm,data = df_n)


#Prediction
cb1.pred1 <- crosspred(cb1.temp,fit_dlnm, cen = contrast_25, at = contrast_75, cumul = T)
cb1.pred2 <- crosspred(cb1.temp,fit_dlnm, cen = contrast_50, at = contrast_95, cumul = T)
cb1.pred3 <- crosspred(cb1.temp,fit_dlnm, cen = contrast_50, cumul = T)


# output
tmp.n = data.frame(season = season, disease = disease, zcode = z, z = "No Z-code")

# 75 vs 25 quantile
matfit = cb1.pred1$matfit
colnames(matfit) = paste0("matfit", colnames(matfit))
matse = cb1.pred1$matse
colnames(matse) = paste0("matse", colnames(matse))
cumfit = cb1.pred1$cumfit
colnames(cumfit) = paste0("cumfit", colnames(cumfit))
cumse = cb1.pred1$cumse
colnames(cumse) = paste0("cumse", colnames(cumse))

output.75 = cbind(tmp.n, matfit, matse, cumfit, cumse)
result_75 = rbind(result_75, output.75)

# 95 vs 50 quantile
matfit = cb1.pred2$matfit
colnames(matfit) = paste0("matfit", colnames(matfit))
matse = cb1.pred2$matse
colnames(matse) = paste0("matse", colnames(matse))
cumfit = cb1.pred2$cumfit
colnames(cumfit) = paste0("cumfit", colnames(cumfit))
cumse = cb1.pred2$cumse
colnames(cumse) = paste0("cumse", colnames(cumse))

output.95 = cbind(tmp.n, matfit, matse, cumfit, cumse)
result_95 = rbind(result_95, output.95)

# curves
temp.N = data.frame(x = cb1.pred3$predvar, OR = cb1.pred3$allRRfit, 
                    low = cb1.pred3$allRRlow, high = cb1.pred3$allRRhigh,
                    type = "No Z-code", disease = disease)


output = rbind(temp.Z, temp.N)

summary.name = paste0(exp,"_75vs25_summary.csv")
write.csv(result_75, file = here("results",summary.name), row.names = F)

summary.name = paste0(exp,"_95vs50_summary.csv")
write.csv(result_95, file = here("results",summary.name), row.names = F)

write.csv(output, file = here("results", "curves.csv"), row.names = F)
