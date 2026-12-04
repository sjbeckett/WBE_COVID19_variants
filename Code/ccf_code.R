
ccf_withpw <- function(t1,y1,t2,y2,lagmax){
	trange = range(c(t1,t2))  #find time extents
	days = seq.Date(as.Date(min(trange)),as.Date(max(trange)),by="days")
	
	#1. compute ccf with NA on missing days
	y1na  = rep(NA,length(days))
	y2na = rep(NA,length(days))

	for(ii in 1:length(days)){
		if(days[ii] %in% t1){
		jj= which(t1==days[ii])
			y1na[ii] = y1[jj] 
		}
		if(days[ii] %in% t2){
		jjj = which(t2==days[ii])
			y2na[ii] = y2[jjj]
		}
	}
	
	crosscorr_na = ccf(y1na,y2na,plot=FALSE,lag.max=lagmax,na.action=na.exclude)
	
	#2. compute ccf using linear interpolation to fill in timeseries gaps 
	
	#linear interp.
	y1a = approx(t1,y1,xout = days)
	y2a = approx(t2,y2,xout = days)
	
	#raw ccf
	ind = !is.na(y1a$y) & !is.na(y2a$y)
	crosscorr_a = ccf(y1a$y[ind],y2a$y[ind],plot=FALSE,lag.max=lagmax)
	
	#3. perform ccf with a pre-whitening step, if timeseries is autocorrelated.
	ar_modela = ar(y1a$y[ind])
	x_whitea = ar_modela$resid
	phi_hata = ar_modela$ar
	y_filta = stats::filter(y2a$y[ind], filter = c(1, -1*phi_hata), method="convolution", sides = 1)
	
	#pw ccf
	crosscorr_pw_a = ccf(x_whitea[(length(phi_hata)+1):length(x_whitea)], y_filta[(length(phi_hata)+1):length(x_whitea)], plot=FALSE, main = "CCF after pre-whitening",lag.max=lagmax)

	#4. return outcomes
	return(c(data.frame(nused_a = crosscorr_a$n.used, nused_pw_a = crosscorr_pw_a$n.used, nused_na = crosscorr_na$n.used),data.frame(lag=crosscorr_a$lag,ccf_a = crosscorr_a$acf,ccf_pwa =crosscorr_pw_a$acf, ccf_na = crosscorr_na$acf)))#, data.frame(days = days, y1na=y1na,y2na=y2na,y1a=y1a,y2a=y2a)))
}

ccf_ci <- function(ci,nused){
	return (qnorm((1 + ci)/2)/sqrt(nused))
}


significantlags_ccf <- function(ccf_output,ci=0.95){
	#input should be the output of running the ccf_withpw function
	#output are the lags that appear significant at level ci

	a= ccf_output$lag[which(abs(ccf_output$ccf_a)>ccf_ci(ci,ccf_output$nused_a))]
	pw_a = ccf_output$lag[which(abs(ccf_output$ccf_pwa)>ccf_ci(ci,ccf_output$nused_pw_a))]
	n =    ccf_output$lag[which(abs(ccf_output$ccf_na)>ccf_ci(ci,ccf_output$nused_na))]
return(list(a=a,pw_a=pw_a,na = n))
}


