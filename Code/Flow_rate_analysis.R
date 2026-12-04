#Flow rate analysis following Scorza et al. 2022 Sci. Data. https://doi.org/10.1038/s41597-022-01788-3

#read in data
	H = read.csv("https://raw.githubusercontent.com/BioRDM/COVID-Wastewater-Scotland/refs/heads/main/data/SARS-Cov2_RNA_monitoring_ww_scotland_full.csv")
	
#linear models
	SNs = unique(H$Site)
	meanflows=c()
	nums = c()
	for(aa in 1:length(SNs)){
		subset = H[which(H$Site == SNs[aa]),]
		nums[aa] = sum(!is.na(subset$Flow.L_per_day/subset$Population))
		meanflows[aa] = mean(subset$Flow.L_per_day/subset$Population,na.rm=TRUE)
	}

	
	H$Dateyod = yday(H$Date_collected)
	log10pop = log10(H$Population)
	doy = H$Dateyod
	flow_model0 = lm(log10(H$Flow.L_per_day) ~ log10pop)
	flow_model0a = lm(log10(H$Flow.L_per_day) ~ log10pop + doy)
	
	flow_model1 = lm(log10(H$Flow.L_per_day) ~ log10pop + cos(2*pi*doy/365)) #this is best by AIC.
	
	flow_model2 = lm(log10(H$Flow.L_per_day) ~ log10pop + sin(2*pi*doy/365)+ cos(2*pi*doy/365))
	
	summary(flow_model0)
# Call:
# lm(formula = log10(H$Flow.L_per_day) ~ log10pop)

# Residuals:
     # Min       1Q   Median       3Q      Max 
# -1.93183 -0.13241 -0.02411  0.12100  0.93543 

# Coefficients:
            # Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 2.989426   0.026815   111.5   <2e-16 ***
# log10pop    0.947103   0.005705   166.0   <2e-16 ***
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Residual standard error: 0.2058 on 3233 degrees of freedom
  # (7081 observations deleted due to missingness)
# Multiple R-squared:  0.895,     Adjusted R-squared:  0.895 
# F-statistic: 2.756e+04 on 1 and 3233 DF,  p-value: < 2.2e-16

	summary(flow_model1)
# Call:
# lm(formula = log10(H$Flow.L_per_day) ~ log10pop + cos(2 * pi * 
    # doy/365))

# Residuals:
     # Min       1Q   Median       3Q      Max 
# -2.03244 -0.12227 -0.01673  0.10427  0.86822 

# Coefficients:
                      # Estimate Std. Error t value Pr(>|t|)    
# (Intercept)           2.891007   0.025077  115.29   <2e-16 ***
# log10pop              0.963768   0.005309  181.55   <2e-16 ***
# cos(2 * pi * doy/365) 0.117942   0.004949   23.83   <2e-16 ***
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Residual standard error: 0.1898 on 3232 degrees of freedom
  # (7081 observations deleted due to missingness)
# Multiple R-squared:  0.9107,    Adjusted R-squared:  0.9106 
# F-statistic: 1.648e+04 on 2 and 3232 DF,  p-value: < 2.2e-16

	summary(flow_model2)
# Call:
# lm(formula = log10(H$Flow.L_per_day) ~ log10pop + sin(2 * pi * 
    # doy/365) + cos(2 * pi * doy/365))

# Residuals:
     # Min       1Q   Median       3Q      Max 
# -2.03289 -0.12219 -0.01687  0.10441  0.86739 

# Coefficients:
                      # Estimate Std. Error t value Pr(>|t|)    
# (Intercept)           2.890089   0.025411 113.733   <2e-16 ***
# log10pop              0.963970   0.005385 179.012   <2e-16 ***
# sin(2 * pi * doy/365) 0.001073   0.004775   0.225    0.822    
# cos(2 * pi * doy/365) 0.117875   0.004959  23.772   <2e-16 ***
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Residual standard error: 0.1899 on 3231 degrees of freedom
  # (7081 observations deleted due to missingness)
# Multiple R-squared:  0.9107,    Adjusted R-squared:  0.9106 
# F-statistic: 1.098e+04 on 3 and 3231 DF,  p-value: < 2.2e-16

confint(flow_model0)
                # 2.5 %    97.5 %
# (Intercept) 2.9368495 3.0420030
# log10pop    0.9359168 0.9582893
confint(flow_model1)
                          # 2.5 %    97.5 %
# (Intercept)           2.8418399 2.9401748
# log10pop              0.9533597 0.9741772
#cos(2 * pi * doy/365) 0.1082385 0.1276453
confint(flow_model2)
                            # 2.5 %     97.5 %
# (Intercept)            2.84026483 2.93991230
# log10pop               0.95341212 0.97452865
# sin(2 * pi * doy/365) -0.00828994 0.01043636
# cos(2 * pi * doy/365)  0.10815254 0.12759727

 AIC(flow_model0) # -1043.59
 AIC(flow_model1) # -1565.298
 AIC(flow_model2) # -1563.349

	
#plots

col_S = "cyan"
col_P = "brown"
col_PD = "grey"
CL=1.15
file_name="../Figures/FlowRateAnalysis.pdf"
#pdf(file = paste0(file_name), width = 14, height = 12)
pdf(file = paste0(file_name), width = 10.5, height = 9)
#pdf(file = paste0(file_name), width = 7, height = 6)
#all data from Scorza -- shows relation between pop and flowrate
par(mfrow=c(3,4),  mar = c(3, 4, 2, 0))

hist(log10(H$Flow.L_per_day/H$Population),100,main="",xlab="log10 normalised flow (L/person/day)",xlim=c(0.8,4),cex.lab=CL,mgp = c(1.8, 1, 0)) #sampled from 91 scottish ww sites
abline(v=log10(400),col="red",lwd=4)
text(1.5,250,"400 L/person/day \n based on Morvan et al. \n for England",col="red",cex=0.8)
MFppd = mean(H$Flow.L_per_day/H$Population,na.rm=TRUE)
abline(v=log10(MFppd),col="darkblue",lwd=4)
text(2.8,250,paste(round(MFppd)," L/person/day \n Scorza et al. \n for Scotland"),col="darkblue",pos=4,cex=0.8)
mtext("a", side = 3, adj = -0.22, line = -1, cex = 1.5, font = 2)

smoothScatter(log10(H$Population), log10( H$Flow.L_per_day), xlab="log10 Population",ylab="log10 flow rate (L/day)",nrpoints = Inf, main="Scorza et al. dataset",cex.lab=CL,mgp = c(1.8, 1, 0))
#points(log10(H$Population), log10(H$Flow.L_per_day), cex=0.5,pch=19)
legend("bottomright",c("Flow rate per day"),pch=19,pt.cex=0.5,bty="n")
mtext("b", side = 3, adj = -0.22, line = -1, cex = 1.5, font = 2)

newall <- data.frame(log10pop = log10(H$Population),doy = H$Dateyod)
pred0 = predict(flow_model0,newall)
pred1 = predict(flow_model1,newall)
#smoothScatter(log10(H$Population), log10( H$Flow.L_per_day), xlab="log10 Population",ylab="log10 flow rate (L/day)",nrpoints = Inf, main="Scorza et al. population and ammonia \n driven model")
#points(log10(H$Population),log10(H$Modelled_flow.L_per_day), col=col_S)
#legend("bottomright",c("Scorza modeled flow rate per day"),col=col_S,pch=19,bty="n")

smoothScatter(log10(H$Population), log10( H$Flow.L_per_day), xlab="log10 Population",ylab="log10 flow rate (L/day)",nrpoints = Inf, main="Linear models",cex.lab=CL,mgp = c(1.8, 1, 0))
points(log10(H$Population),pred1, col=col_PD,pch="*")
points(log10(H$Population),pred0, col=col_P,pch="*")
legend("bottomright",c(expression("Model P:  log10(F) ~ log10(P)"),expression(paste("Model PD: log10(F) ~ log10(P) + cos(2", pi ,"D/365)"))),pt.cex=1,cex=0.8,col=c(col_P,col_PD),pch="*",bty = "n")
mtext("c", side = 3, adj = -0.22, line = -1, cex = 1.5, font = 2)
 
 
plot(0,0,col=NA,xlab="",ylab="",type="n", axes=FALSE)
legend("left",c("Flow rate per day","Scorza model","Model P","Model PD","400 L/pp/day","630 L/pp/d"),pch = c(1,1,NA,NA,NA,NA),lty=c(NA,NA,1,1,1,1),col=c("black",col_S,col_P,col_PD,"red","darkblue"),bty="n",ncol=1,cex=1.25)

 
 #\n  [" ~ R^2 ~ "= 0.895 ]
 # [" ~ R^2 ~ "= 0.9107]


SNs = unique(H$Site)

par(mar = c(2, 4, 2, 0.5))

aa = 1
subset = H[which(H$Site == SNs[aa]),]
YY = sort(subset$Date_collected,index.return=TRUE)
new <- data.frame(log10pop = log10(subset$Population[YY$ix]),doy = subset$Dateyod[YY$ix])
YLIMh = range(c(subset$Flow.L_per_day[YY$ix],subset$Modelled_flow.L_per_day[YY$ix]),na.rm=TRUE)

plot(as.Date(subset$Date_collected[YY$ix]),subset$Flow.L_per_day[YY$ix],main = paste0(SNs[aa]," (n=",nums[aa],")"),type="p",xlab="",ylab="Flow rate L/day",cex.lab=CL,
ylim=YLIMh)
points(as.Date(subset$Date_collected[YY$ix]),subset$Modelled_flow.L_per_day[YY$ix],col=col_S)
pred0 = predict(flow_model0,new)
pred1 = predict(flow_model1,new)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred0,col=col_P)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred1,col=col_PD)
lines(as.Date(subset$Date_collected[YY$ix]), 400*subset$Population[YY$ix], col="red")
lines(as.Date(subset$Date_collected[YY$ix]), 630*subset$Population[YY$ix], col="darkblue")
mtext("d", side = 3, adj = -0.22, line = -1, cex = 1.5, font = 2)

aa = 106
subset = H[which(H$Site == SNs[aa]),]
YY = sort(subset$Date_collected,index.return=TRUE)
new <- data.frame(log10pop = log10(subset$Population[YY$ix]),doy = subset$Dateyod[YY$ix])
YLIMh = range(c(subset$Flow.L_per_day[YY$ix],subset$Modelled_flow.L_per_day[YY$ix]),na.rm=TRUE)

plot(as.Date(subset$Date_collected[YY$ix]),subset$Flow.L_per_day[YY$ix],main = paste0(SNs[aa]," (n=",nums[aa],")"),type="p",xlab="",ylab="Flow rate L/day",cex.lab=CL,
ylim=YLIMh)
points(as.Date(subset$Date_collected[YY$ix]),subset$Modelled_flow.L_per_day[YY$ix],col=col_S)
pred0 = predict(flow_model0,new)
pred1 = predict(flow_model1,new)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred0,col=col_P)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred1,col=col_PD)
lines(as.Date(subset$Date_collected[YY$ix]), 400*subset$Population[YY$ix], col="red")
lines(as.Date(subset$Date_collected[YY$ix]), 630*subset$Population[YY$ix], col="darkblue")
#legend("bottomleft",c("Flow rate per day","Scorza model","Model P","Model PD","400 L/pp/day","600 L/pp/d"),pch = c(1,19,NA,NA),lty=c(NA,NA,1,1,1,1),col=c("black",col_S,col_P,col_PD,"red","darkblue"),bty="n",ncol=2)
mtext("e", side = 3, adj = -0.22, line = -1, cex = 1.5, font = 2)

aa = 95
subset = H[which(H$Site == SNs[aa]),]
YY = sort(subset$Date_collected,index.return=TRUE)
new <- data.frame(log10pop = log10(subset$Population[YY$ix]),doy = subset$Dateyod[YY$ix])
YLIMh = range(c(subset$Flow.L_per_day[YY$ix],subset$Modelled_flow.L_per_day[YY$ix]),na.rm=TRUE)

plot(as.Date(subset$Date_collected[YY$ix]),subset$Flow.L_per_day[YY$ix],main = paste0(SNs[aa]," (n=",nums[aa],")"),type="p",xlab="",ylab="Flow rate L/day",cex.lab=CL,
ylim=YLIMh)
points(as.Date(subset$Date_collected[YY$ix]),subset$Modelled_flow.L_per_day[YY$ix],col=col_S)
pred0 = predict(flow_model0,new)
pred1 = predict(flow_model1,new)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred0,col=col_P)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred1,col=col_PD)
lines(as.Date(subset$Date_collected[YY$ix]), 400*subset$Population[YY$ix], col="red")
lines(as.Date(subset$Date_collected[YY$ix]), 630*subset$Population[YY$ix], col="darkblue")
mtext("f", side = 3, adj = -0.22, line = -1, cex = 1.5, font = 2)

aa = 88
subset = H[which(H$Site == SNs[aa]),]
YY = sort(subset$Date_collected,index.return=TRUE)
new <- data.frame(log10pop = log10(subset$Population[YY$ix]),doy = subset$Dateyod[YY$ix])
YLIMh = range(c(subset$Flow.L_per_day[YY$ix],subset$Modelled_flow.L_per_day[YY$ix]),na.rm=TRUE)

plot(as.Date(subset$Date_collected[YY$ix]),subset$Flow.L_per_day[YY$ix],main = paste0(SNs[aa]," (n=",nums[aa],")"),type="p",xlab="",ylab="Flow rate L/day",cex.lab=CL,
ylim=YLIMh)
points(as.Date(subset$Date_collected[YY$ix]),subset$Modelled_flow.L_per_day[YY$ix],col=col_S)
pred0 = predict(flow_model0,new)
pred1 = predict(flow_model1,new)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred0,col=col_P)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred1,col=col_PD)
lines(as.Date(subset$Date_collected[YY$ix]), 400*subset$Population[YY$ix], col="red")
lines(as.Date(subset$Date_collected[YY$ix]), 630*subset$Population[YY$ix], col="darkblue")
mtext("g", side = 3, adj = -0.22, line = -1, cex = 1.5, font = 2)

aa = 133
subset = H[which(H$Site == SNs[aa]),]
YY = sort(subset$Date_collected,index.return=TRUE)
new <- data.frame(log10pop = log10(subset$Population[YY$ix]),doy = subset$Dateyod[YY$ix])
YLIMh = range(c(subset$Flow.L_per_day[YY$ix],subset$Modelled_flow.L_per_day[YY$ix]),na.rm=TRUE)

plot(as.Date(subset$Date_collected[YY$ix]),subset$Flow.L_per_day[YY$ix],main = paste0(SNs[aa]," (n=",nums[aa],")"),type="p",xlab="",ylab="Flow rate L/day",cex.lab=CL,
ylim=YLIMh)
points(as.Date(subset$Date_collected[YY$ix]),subset$Modelled_flow.L_per_day[YY$ix],col=col_S)
pred0 = predict(flow_model0,new)
pred1 = predict(flow_model1,new)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred0,col=col_P)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred1,col=col_PD)
lines(as.Date(subset$Date_collected[YY$ix]), 400*subset$Population[YY$ix], col="red")
lines(as.Date(subset$Date_collected[YY$ix]), 630*subset$Population[YY$ix], col="darkblue")
mtext("h", side = 3, adj = -0.22, line = -1, cex = 1.5, font = 2)

aa = 32
subset = H[which(H$Site == SNs[aa]),]
YY = sort(subset$Date_collected,index.return=TRUE)
new <- data.frame(log10pop = log10(subset$Population[YY$ix]),doy = subset$Dateyod[YY$ix])
YLIMh = range(c(subset$Flow.L_per_day[YY$ix],subset$Modelled_flow.L_per_day[YY$ix]),na.rm=TRUE)

plot(as.Date(subset$Date_collected[YY$ix]),subset$Flow.L_per_day[YY$ix],main = paste0(SNs[aa]," (n=",nums[aa],")"),type="p",xlab="",ylab="Flow rate L/day",cex.lab=CL,
ylim=YLIMh)
points(as.Date(subset$Date_collected[YY$ix]),subset$Modelled_flow.L_per_day[YY$ix],col=col_S)
pred0 = predict(flow_model0,new)
pred1 = predict(flow_model1,new)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred0,col=col_P)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred1,col=col_PD)
lines(as.Date(subset$Date_collected[YY$ix]), 400*subset$Population[YY$ix], col="red")
lines(as.Date(subset$Date_collected[YY$ix]), 630*subset$Population[YY$ix], col="darkblue")
mtext("i", side = 3, adj = -0.22, line = -1, cex = 1.5, font = 2)

aa = 125
subset = H[which(H$Site == SNs[aa]),]
YY = sort(subset$Date_collected,index.return=TRUE)
new <- data.frame(log10pop = log10(subset$Population[YY$ix]),doy = subset$Dateyod[YY$ix])
YLIMh = range(c(subset$Flow.L_per_day[YY$ix],subset$Modelled_flow.L_per_day[YY$ix]),na.rm=TRUE)

plot(as.Date(subset$Date_collected[YY$ix]),subset$Flow.L_per_day[YY$ix],main = paste0(SNs[aa]," (n=",nums[aa],")"),type="p",xlab="",ylab="Flow rate L/day",cex.lab=CL,
ylim=YLIMh)
points(as.Date(subset$Date_collected[YY$ix]),subset$Modelled_flow.L_per_day[YY$ix],col=col_S)
pred0 = predict(flow_model0,new)
pred1 = predict(flow_model1,new)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred0,col=col_P)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred1,col=col_PD)
lines(as.Date(subset$Date_collected[YY$ix]), 400*subset$Population[YY$ix], col="red")
lines(as.Date(subset$Date_collected[YY$ix]), 630*subset$Population[YY$ix], col="darkblue")
mtext("j", side = 3, adj = -0.22, line = -1, cex = 1.5, font = 2)

aa = 66
subset = H[which(H$Site == SNs[aa]),]
YY = sort(subset$Date_collected,index.return=TRUE)
new <- data.frame(log10pop = log10(subset$Population[YY$ix]),doy = subset$Dateyod[YY$ix])
YLIMh = range(c(subset$Flow.L_per_day[YY$ix],subset$Modelled_flow.L_per_day[YY$ix]),na.rm=TRUE)

plot(as.Date(subset$Date_collected[YY$ix]),subset$Flow.L_per_day[YY$ix],main = paste0(SNs[aa]," (n=",nums[aa],")"),type="p",xlab="",ylab="Flow rate L/day",cex.lab=CL,
ylim=YLIMh)
points(as.Date(subset$Date_collected[YY$ix]),subset$Modelled_flow.L_per_day[YY$ix],col=col_S)
pred0 = predict(flow_model0,new)
pred1 = predict(flow_model1,new)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred0,col=col_P)
lines(as.Date(subset$Date_collected[YY$ix]),10^pred1,col=col_PD)
lines(as.Date(subset$Date_collected[YY$ix]), 400*subset$Population[YY$ix], col="red")
lines(as.Date(subset$Date_collected[YY$ix]), 630*subset$Population[YY$ix], col="darkblue")
mtext("k", side = 3, adj = -0.22, line = -1, cex = 1.5, font = 2)

dev.off()