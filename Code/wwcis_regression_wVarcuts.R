

wwcis_regression_wVarcuts <- function(csvname, covar, aligneddata){

#csvname is the name 2dp data is stored "X.csv" 
#covar is the covariants related data with cutoffs
#aligned data is an object with fields Date, WW, and CIS on which 0 intercept regressions are fitted.
outputobj=c()
outputobj$Variant =  c()
outputobj$Var25_slope = c()
outputobj$Var25_ci_low = c()
outputobj$Var25_ci_high = c()
outputobj$Var25_adj_r_sq = c()
outputobj$Var25_n = c()
outputobj$Var50_slope = c()
outputobj$Var50_ci_low = c()
outputobj$Var50_ci_high = c()
outputobj$Var50_adj_r_sq = c()
outputobj$Var50_n = c()
outputobj$Var75_slope = c()
outputobj$Var75_ci_low = c()
outputobj$Var75_ci_high = c()
outputobj$Var75_adj_r_sq = c()
outputobj$Var75_n = c()

outputobj$Variant = covar$name25
#25%
Variant25_regressioncoef = c()
Variant25_regressionconfint = c()
Variant25_adjrsq=c()
Variant25_n=c()

#note: covar25 has the longest list of variants; some drop out at 50 and 75% cutoffs
for(bb in 1:length(covar$name25)){

	subsetdata = data.table(aligneddata[as.Date(aligneddata$Date)>= as.Date(covar$cut25start[bb]) & as.Date(aligneddata$Date)<= as.Date(covar$cut25end[bb]),])
	if(dim(subsetdata)[1]>0){
	Variant25_regressioncoef[bb] = coef(subsetdata[,as.list(lm(I(CIS -0) ~ 0 + WW)),])
	Variant25_regressionconfint = rbind(Variant25_regressionconfint,subsetdata[,as.list(confint(lm(I(CIS -0) ~ 0 + WW))),])
	Variant25_adjrsq[bb] = summary(subsetdata[,as.list((lm(I(CIS -0) ~ 0 + WW))),])$adj.r.squared
	Variant25_n[bb] = length(summary(subsetdata[,as.list((lm(I(CIS -0) ~ 0 + WW))),])$residuals)
	}else{
	Variant25_regressioncoef[bb] = NA
	Variant25_adjrsq[bb] = NA
	Variant25_regressionconfint = rbind(Variant25_regressionconfint,list(NA,NA))
	Variant25_n[bb] = NA
	}
	
}
outputobj$Var25_slope = Variant25_regressioncoef
outputobj$Var25_ci_low = Variant25_regressionconfint[[1]]
outputobj$Var25_ci_high = Variant25_regressionconfint[[2]]
outputobj$Var25_adj_r_sq = Variant25_adjrsq
outputobj$Var25_n = Variant25_n

#50%
Variant50_regressioncoef = c()
Variant50_regressionconfint = c()
Variant50_adjrsq=c()
Variant50_n = c()

#follow the covar25 list, so that everything lines up
cc = 0
for(bb in 1:length(covar$name25)){
	if(covar$name25[bb] %in% covar$name50){
		cc=cc+1
		subsetdata = data.table(aligneddata[as.Date(aligneddata$Date)>= as.Date(covar$cut50start[cc]) & as.Date(aligneddata$Date)<= as.Date(covar$cut50end[cc]),])
		if(dim(subsetdata)[1]>0){
			Variant50_regressioncoef[bb] = coef(subsetdata[,as.list(lm(I(CIS -0) ~ 0 + WW)),])
			Variant50_regressionconfint = rbind(Variant50_regressionconfint,subsetdata[,as.list(confint(lm(I(CIS -0) ~ 0 + WW))),])
			Variant50_adjrsq[bb] = summary(subsetdata[,as.list((lm(I(CIS -0) ~ 0 + WW))),])$adj.r.squared
			Variant50_n[bb] = length(summary(subsetdata[,as.list((lm(I(CIS -0) ~ 0 + WW))),])$residuals)
		}else{
			Variant50_regressioncoef[bb] = NA
			Variant50_adjrsq[bb] = NA
			Variant50_regressionconfint = rbind(Variant50_regressionconfint,list(NA,NA))
			Variant50_n[bb] = NA
		}
	}else{
		Variant50_regressioncoef[bb] = NA
		Variant50_adjrsq[bb] = NA
		Variant50_regressionconfint = rbind(Variant50_regressionconfint,list(NA,NA))
		Variant50_n[bb] = NA
	}
}

outputobj$Var50_slope = Variant50_regressioncoef
outputobj$Var50_ci_low = Variant50_regressionconfint[[1]]
outputobj$Var50_ci_high = Variant50_regressionconfint[[2]]
outputobj$Var50_adj_r_sq = Variant50_adjrsq
outputobj$Var50_n = Variant50_n

#75%

Variant75_regressioncoef = c()
Variant75_regressionconfint = c()
Variant75_adjrsq=c()
Variant75_n=c()

#follow the covar25 list, so that everything lines up
cc = 0
for(bb in 1:length(covar$name25)){
	if(covar$name25[bb] %in% covar$name75){
		cc=cc+1
		subsetdata = data.table(aligneddata[as.Date(aligneddata$Date)>= as.Date(covar$cut75start[cc]) & as.Date(aligneddata$Date)<= as.Date(covar$cut75end[cc]),])
		if(dim(subsetdata)[1]>0){
			Variant75_regressioncoef[bb] = coef(subsetdata[,as.list(lm(I(CIS -0) ~ 0 + WW)),])
			Variant75_regressionconfint = rbind(Variant75_regressionconfint,subsetdata[,as.list(confint(lm(I(CIS -0) ~ 0 + WW))),])
			Variant75_adjrsq[bb] = summary(subsetdata[,as.list((lm(I(CIS -0) ~ 0 + WW))),])$adj.r.squared
			Variant75_n[bb] = length(summary(subsetdata[,as.list((lm(I(CIS -0) ~ 0 + WW))),])$residuals)
		}else{
			Variant75_regressioncoef[bb] = NA
			Variant75_adjrsq[bb] = NA
			Variant75_regressionconfint = rbind(Variant75_regressionconfint,list(NA,NA))
			Variant75_n[bb]=NA
		}
	}else{
		Variant75_regressioncoef[bb] = NA
		Variant75_adjrsq[bb] = NA
		Variant75_regressionconfint = rbind(Variant75_regressionconfint,list(NA,NA))
		Variant75_n[bb] = NA
	}
}

outputobj$Var75_slope = Variant75_regressioncoef
outputobj$Var75_ci_low = Variant75_regressionconfint[[1]]
outputobj$Var75_ci_high = Variant75_regressionconfint[[2]]
outputobj$Var75_adj_r_sq = Variant75_adjrsq
outputobj$Var75_n = Variant75_n

outputobj = as.data.frame(outputobj)

outputobj = outputobj[-which(is.na(outputobj$Var25_slope)),]

#round to 2 d.p.
roundedOBJ = outputobj
roundedOBJ[,2:16] = round(outputobj[,2:16],2)

write.csv(roundedOBJ,csvname, row.names = FALSE)

return(outputobj)
}
