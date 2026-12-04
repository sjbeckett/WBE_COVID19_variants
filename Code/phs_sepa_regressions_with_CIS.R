#regressions

#1. Load datasets
#A: wastewater
wwall = load_ww_full() #sepa
SCO = CombiningWWmeasurements(wwall,NA)
SCO$ww_est_prev = SCO$wwEst

#subnational
J06000223 = CombiningWWmeasurements(wwall,"J06000223")
J06000223$ww_est_prev = J06000223$wwEst
J06000224 = CombiningWWmeasurements(wwall,"J06000224")
J06000224$ww_est_prev = J06000224$wwEst
J06000225 = CombiningWWmeasurements(wwall,"J06000225")
J06000225$ww_est_prev = J06000225$wwEst
J06000226 = CombiningWWmeasurements(wwall,"J06000226")
J06000226$ww_est_prev = J06000226$wwEst
J06000227 = CombiningWWmeasurements(wwall,"J06000227")
J06000227$ww_est_prev = J06000227$wwEst
J06000228 = CombiningWWmeasurements(wwall,"J06000228")
J06000228$ww_est_prev = J06000228$wwEst

ww7 = load_ww_averaged()  #phs 

### here the conversion needs a constant as flowrate already composed into the ww7 measurement - we divide by the const; then multiply by it on the following line.
Val2getcnst = 100 #arbitrary
###
ww7$wwsevenaveragegcL = ww7$WastewaterSevenDayAverageMgc*(10^6)/(flowrate(Val2getcnst,NA)) #to convert from Mgc/p/d  to gc/L
ww7$ww_est_prev = wastewaterEstimate(ww7$wwsevenaveragegcL,Val2getcnst,NA)


#B: CIS
nationalCIS <- loadCIS()

subnationalCIS <- read.csv("../Data/oldrecordsCIS_scotland_forsubnational/combined_dataset.csv")
Dateplottime=c()
for(aa in 1:dim(subnationalCIS)[1]){
Dateplottime[aa] = as.Date(mean(as.Date(c(subnationalCIS$Date1[aa],subnationalCIS$Date2[aa]))))
}
subnationalCIS$midtime = Dateplottime

#C: variant times
covar = load_covariants()


#2. Interpolation and alignment
#interpolate CIS (national)
xout_values <- as.Date(min(as.Date(nationalCIS$midtime)):max(as.Date(nationalCIS$midtime)))
#big gap is: "2023-03-10" "2023-11-14"
biggapstart = which(xout_values == "2023-03-10")
biggapend = which(xout_values == "2023-11-14")
xout_values = xout_values[-c(biggapstart:biggapend)]
interpolated_points <- approx(as.Date(nationalCIS$midtime), log(nationalCIS$avg), xout = xout_values, method = "linear")

#subnational....
xout_values <- as.Date(min(as.Date(subnationalCIS$midtime)):max(as.Date(subnationalCIS$midtime)))
interpolated_points_223 <- approx(as.Date(subnationalCIS$midtime), log(subnationalCIS$J06000223_positive), xout = xout_values, method = "linear")
interpolated_points_224 <- approx(as.Date(subnationalCIS$midtime), log(subnationalCIS$J06000224_positive), xout = xout_values, method = "linear")
interpolated_points_225 <- approx(as.Date(subnationalCIS$midtime), log(subnationalCIS$J06000225_positive), xout = xout_values, method = "linear")
interpolated_points_226 <- approx(as.Date(subnationalCIS$midtime), log(subnationalCIS$J06000226_positive), xout = xout_values, method = "linear")
interpolated_points_227 <- approx(as.Date(subnationalCIS$midtime), log(subnationalCIS$J06000227_positive), xout = xout_values, method = "linear")
interpolated_points_228 <- approx(as.Date(subnationalCIS$midtime), log(subnationalCIS$J06000228_positive), xout = xout_values, method = "linear")


#phs
SCO_joinX = c()
both = as.Date(intersect(interpolated_points$x,as.Date(ww7$Date)))
for(aa in 1:length(both)){
	SCO_joinX$Date[aa] = as.Date(both[aa])
	indww = which(as.Date(ww7$Date) == both[aa])
	indcis = which(interpolated_points$x == both[aa])
	SCO_joinX$WW[aa] = exp(log(ww7$ww_est_prev)[indww])
	SCO_joinX$CIS[aa] = exp(interpolated_points$y[indcis])
}
SCO_join = as.data.frame(SCO_joinX)

#sepa national
SCO_joinY = c()
both = as.Date(intersect(interpolated_points$x,as.Date(SCO$Date)))
for(aa in 1:length(both)){
	SCO_joinY$Date[aa] = as.Date(both[aa])
	indww = which(as.Date(SCO$Date) == both[aa])
	indcis = which(interpolated_points$x == both[aa])
	SCO_joinY$WW[aa] = exp(log(SCO$ww_est_prev)[indww])
	SCO_joinY$CIS[aa] = exp(interpolated_points$y[indcis])
}
SCO_join2 = as.data.frame(SCO_joinY)


#sepa subnational
#J06000223
SCO_joinY = c()
both = as.Date(intersect(interpolated_points_223$x,as.Date(J06000223$Date)))
for(aa in 1:length(both)){
	SCO_joinY$Date[aa] = as.Date(both[aa])
	indww = which(as.Date(J06000223$Date) == both[aa])
	indcis = which(interpolated_points_223$x == both[aa])
	SCO_joinY$WW[aa] = exp(log(J06000223$ww_est_prev)[indww])
	SCO_joinY$CIS[aa] = exp(interpolated_points_223$y[indcis])
}
subSCO_join223 = as.data.frame(SCO_joinY)

#J06000224
SCO_joinY = c()
both = as.Date(intersect(interpolated_points_224$x,as.Date(J06000224$Date)))
for(aa in 1:length(both)){
	SCO_joinY$Date[aa] = as.Date(both[aa])
	indww = which(as.Date(J06000224$Date) == both[aa])
	indcis = which(interpolated_points_224$x == both[aa])
	SCO_joinY$WW[aa] = exp(log(J06000224$ww_est_prev)[indww])
	SCO_joinY$CIS[aa] = exp(interpolated_points_224$y[indcis])
}
subSCO_join224 = as.data.frame(SCO_joinY)

#J06000225
SCO_joinY = c()
both = as.Date(intersect(interpolated_points_225$x,as.Date(J06000225$Date)))
for(aa in 1:length(both)){
	SCO_joinY$Date[aa] = as.Date(both[aa])
	indww = which(as.Date(J06000225$Date) == both[aa])
	indcis = which(interpolated_points_225$x == both[aa])
	SCO_joinY$WW[aa] = exp(log(J06000225$ww_est_prev)[indww])
	SCO_joinY$CIS[aa] = exp(interpolated_points_225$y[indcis])
}
subSCO_join225 = as.data.frame(SCO_joinY)

#J06000226
SCO_joinY = c()
both = as.Date(intersect(interpolated_points_226$x,as.Date(J06000226$Date)))
for(aa in 1:length(both)){
	SCO_joinY$Date[aa] = as.Date(both[aa])
	indww = which(as.Date(J06000226$Date) == both[aa])
	indcis = which(interpolated_points_226$x == both[aa])
	SCO_joinY$WW[aa] = exp(log(J06000226$ww_est_prev)[indww])
	SCO_joinY$CIS[aa] = exp(interpolated_points_226$y[indcis])
}
subSCO_join226 = as.data.frame(SCO_joinY)

#J06000227
SCO_joinY = c()
both = as.Date(intersect(interpolated_points_227$x,as.Date(J06000227$Date)))
for(aa in 1:length(both)){
	SCO_joinY$Date[aa] = as.Date(both[aa])
	indww = which(as.Date(J06000227$Date) == both[aa])
	indcis = which(interpolated_points_227$x == both[aa])
	SCO_joinY$WW[aa] = exp(log(J06000227$ww_est_prev)[indww])
	SCO_joinY$CIS[aa] = exp(interpolated_points_227$y[indcis])
}
subSCO_join227 = as.data.frame(SCO_joinY)

#J06000228
SCO_joinY = c()
both = as.Date(intersect(interpolated_points_228$x,as.Date(J06000228$Date)))
for(aa in 1:length(both)){
	SCO_joinY$Date[aa] = as.Date(both[aa])
	indww = which(as.Date(J06000228$Date) == both[aa])
	indcis = which(interpolated_points_228$x == both[aa])
	SCO_joinY$WW[aa] = exp(log(J06000228$ww_est_prev)[indww])
	SCO_joinY$CIS[aa] = exp(interpolated_points_228$y[indcis])
}
subSCO_join228 = as.data.frame(SCO_joinY)


#3. Regressions

#national
PHS_table= wwcis_regression_wVarcuts("../Tables/PHS_table.csv",covar,SCO_join)
SEPA_table= wwcis_regression_wVarcuts("../Tables/SEPA_table.csv",covar,SCO_join2)

#subnat
SEPA_table_223= wwcis_regression_wVarcuts("../Tables/SEPA_table_223.csv",covar,subSCO_join223)
SEPA_table_224= wwcis_regression_wVarcuts("../Tables/SEPA_table_224.csv",covar,subSCO_join224)
SEPA_table_225= wwcis_regression_wVarcuts("../Tables/SEPA_table_225.csv",covar,subSCO_join225)
SEPA_table_226= wwcis_regression_wVarcuts("../Tables/SEPA_table_226.csv",covar,subSCO_join226)
SEPA_table_227= wwcis_regression_wVarcuts("../Tables/SEPA_table_227.csv",covar,subSCO_join227)
SEPA_table_228= wwcis_regression_wVarcuts("../Tables/SEPA_table_228.csv",covar,subSCO_join228)

#plotting
source("FigureRegressions.R")

source("FigureSlidingRegression.R") #uses SCO_join (PHS) and SCO_join2 (SEPA) defined above.
#contains regression analysis on all data and all Omicron.

source("Figure_assessing_variantadjusted_prevalence.R") #uses SCO_join (PHS) and SCO_join2 (SEPA) defined above.
#contains concordant correlation analysis