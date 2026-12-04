#FigureSlidingRegression.R

#SCO_join and SCO_join2  from phs_sepa_regressions_with_CIS

alphause = 150
wwcol= rgb(205,133,63,maxColorValue=255,alpha=alphause)#sepa
wwcol2 = rgb(139,35,35,maxColorValue=255,alpha=alphause)#phs
phscol = wwcol2
sepacol = wwcol

#overall regression

#
phs_model = lm(I(SCO_join$CIS -0) ~ 0 + SCO_join$WW)
summary(phs_model)$adj.r.squared
# 0.7910635
sepa_model = lm(I(SCO_join2$CIS -0) ~ 0 + SCO_join2$WW)
summary(sepa_model)$adj.r.squared
#  0.6578607

Overall_regressioncoef = coef(lm(I(SCO_join$CIS -0) ~ 0 + SCO_join$WW))
#	0.8769518 
Overall_regressioncoef2 = coef(lm(I(SCO_join2$CIS -0) ~ 0 + SCO_join2$WW))
#	0.6534834
Overall_regressionconfint = confint(lm(I(SCO_join$CIS -0) ~ 0 + SCO_join$WW))
#	0.8437269 0.9101768
Overall_regressionconfint2 = confint(lm(I(SCO_join2$CIS -0) ~ 0 + SCO_join2$WW))
#	0.6184823 0.6884845

summary(lm(I(SCO_join$CIS -0) ~ 0 + SCO_join$WW))$adj.r.squared
#	0.7910635
summary(lm(I(SCO_join2$CIS -0) ~ 0 + SCO_join2$WW))$adj.r.squared
#	0.6528291

print(paste0("Overall, using all data we found slopes of ",round(Overall_regressioncoef[[1]],2),
" (",round(Overall_regressionconfint[1],2),
",",round(Overall_regressionconfint[2],2),
") R^2=",round(summary(lm(I(SCO_join$CIS -0) ~ 0 + SCO_join$WW))$adj.r.squared,2), " using 7-day averaged PHS wastewater data"))


print(paste0("and ",round(Overall_regressioncoef2[[1]],2),
" (",round(Overall_regressionconfint2[1],2),
",",round(Overall_regressionconfint2[2],2),
") R^2=",round(summary(lm(I(SCO_join2$CIS -0) ~ 0 + SCO_join2$WW))$adj.r.squared,2)," using nationally daily aggregated SEPA wastewater data."))

Indy = which(SCO_join$Date > covar$cut25start[4]) #"2021-12-06"
Indy2 = which(SCO_join2$Date > covar$cut25start[4]) #"2021-12-06"

AllOmicron =  coef(lm(I(SCO_join$CIS[Indy] -0) ~ 0 + SCO_join$WW[Indy]))
#	1.059828
AllOmicron2 =  coef(lm(I(SCO_join2$CIS[Indy2] -0) ~ 0 + SCO_join2$WW[Indy2]))
#	0.7880219
AllOmicronconfint =  confint(lm(I(SCO_join$CIS[Indy] -0) ~ 0 + SCO_join$WW[Indy]))
#	1.022071 1.097585
AllOmicronconfint2 =  confint(lm(I(SCO_join2$CIS[Indy2] -0) ~ 0 + SCO_join2$WW[Indy2]))
#	0.7433535 0.8326902

summary(lm(I(SCO_join$CIS[Indy] -0) ~ 0 + SCO_join$WW[Indy]))$adj.r.squared
#	 0.8828303
summary(lm(I(SCO_join2$CIS[Indy2] -0) ~ 0 + SCO_join2$WW[Indy2]))$adj.r.squared
#	0.7474718

print(paste0("Agglomerating analysis across all Omicron associated time periods we find regression slopes of ",
round(AllOmicron,2), " (",round(AllOmicronconfint[1],2),", ",round(AllOmicronconfint[2],2),
") R^2 = ",round(summary(lm(I(SCO_join$CIS[Indy] -0) ~ 0 + SCO_join$WW[Indy]))$adj.r.squared,2),
" using 7-day averaged PHS wastewater data and ",
round(AllOmicron2,2)," (",round(AllOmicronconfint2[1],2), ", ",round(AllOmicronconfint2[2],2),
 ") R^2= ",round(summary(lm(I(SCO_join2$CIS[Indy2] -0) ~ 0 + SCO_join2$WW[Indy2]))$adj.r.squared,2),
 " using nationally daily aggregated SEPA wastewater data."))

WindowLength = 30


slidingregression<-function(aligneddat,WindowLength){
	slidingregcoef=c()
	slidingregconfintlow = c()
	slidingregconfinthigh = c()
	slidedate=c()
	for(aa in 1:(length(aligneddat$Date)-1)){
		INDS = which(aligneddat$Date >= aligneddat$Date[aa] & aligneddat$Date < aligneddat$Date[aa]+WindowLength)
		if(length(INDS)>1){
		slidedate[aa] = mean(aligneddat$Date[INDS])
		slidingregcoef[aa] = coef(lm(I(aligneddat$CIS[INDS] -0) ~ 0 + aligneddat$WW[INDS]))[[1]]
		slidingregconfintlow[aa] = confint(lm(I(aligneddat$CIS[INDS] -0) ~ 0 + aligneddat$WW[INDS]))[1]
		slidingregconfinthigh[aa] = confint(lm(I(aligneddat$CIS[INDS] -0) ~ 0 + aligneddat$WW[INDS]))[2]
		}else{
		slidedate[aa]=NA
		slidingregcoef[aa] = NA
		slidingregconfintlow[aa] = NA
		slidingregconfinthigh[aa] = NA
		}
		
	}
	return(list(slidedate=slidedate,slidingregcoef=slidingregcoef,slidingregconfintlow=slidingregconfintlow,slidingregconfinthigh=slidingregconfinthigh))
}



#PHS
PHS = slidingregression(SCO_join, WindowLength)

#SEPA
SEPA = slidingregression(SCO_join2, WindowLength)

#SEPA subant
SEPA223 = slidingregression(subSCO_join223, WindowLength) 
SEPA224 = slidingregression(subSCO_join224, WindowLength) 
SEPA225 = slidingregression(subSCO_join225, WindowLength) 
SEPA226 = slidingregression(subSCO_join226, WindowLength) 
SEPA227 = slidingregression(subSCO_join227, WindowLength) 
SEPA228 = slidingregression(subSCO_join228, WindowLength) 

subnatcol="plum"
#phscol="darkred"
#sepacol="darkmagenta"
regphs = "black"
regsepa = "darkgrey"


#plot(as.Date(PHS$slidedate),PHS$slidingregcoef,ylim=c(0.025,6),log="",col=NA)
#abline(h=1,lty=2,col="darkgrey")
#points(as.Date(SEPA$slidedate),SEPA$slidingregcoef,col=sepacol)
#points(as.Date(SEPA223$slidedate),SEPA223$slidingregcoef,col="red",pch=20)
#points(as.Date(SEPA224$slidedate),SEPA224$slidingregcoef,col="green",pch=20)
#points(as.Date(SEPA225$slidedate),SEPA225$slidingregcoef,col="blue",pch=20)
#points(as.Date(SEPA226$slidedate),SEPA226$slidingregcoef,col="black",pch=20)
#points(as.Date(SEPA227$slidedate),SEPA227$slidingregcoef,col="brown",pch=20)
#points(as.Date(SEPA228$slidedate),SEPA228$slidingregcoef,col=subnatcol,pch=20)
#points(as.Date(SEPA$slidedate),SEPA$slidingregcoef,col=sepacol)
#points(as.Date(PHS$slidedate),PHS$slidingregcoef,col=phscol)

mm_to_inches<-function(mm){
	return(mm/25.4)
}

file_name="../Figures/Figure_cis_ww_regression_phs.pdf"
pdf(file = paste0(file_name), width = mm_to_inches(180), height = 4)
par(mar=c(2,5,0.5,0.5),oma=c(0,0,0,0))
plot(as.Date(PHS$slidedate),PHS$slidingregcoef,xlab="",ylim=c(0,2.8),ylab=expression(paste("Regression coefficient m (CIS = m ", hat(I)[agg],")")),col=NA)
abline(h = Overall_regressioncoef,lty = 2,lwd = 2,col="black")
#abline(h = Overall_regressionconfint[[1]],lty = 2,lwd = 1,col="black")
#abline(h = Overall_regressionconfint[[2]],lty = 2,lwd = 1,col="black")

polygon(x = c(as.Date(PHS$slidedate)[1]-200,rep(as.Date(PHS$slidedate)[708]+200,2),as.Date(PHS$slidedate)[1]-200),
y = c(rep(Overall_regressionconfint[[2]],2),rep(Overall_regressionconfint[[1]],2)),
col = adjustcolor("black", alpha.f = 0.4),
  border = NA
)

points(as.Date(PHS$slidedate),PHS$slidingregcoef,col="darkgrey",pch=20,cex=0.5)
#points(as.Date(PHS$slidedate),PHS$slidingregconfintlow,col="lightgrey",pch=20,cex=0.1)
#points(as.Date(PHS$slidedate),PHS$slidingregconfinthigh,col="lightgrey",pch=20,cex=0.1)

indswitch=629 #breakpoint in CIS
nlength = length(PHS$slidedate)
polygon(x = c(as.Date(PHS$slidedate)[1:indswitch],rev(as.Date(PHS$slidedate)[1:indswitch])),
y = c(PHS$slidingregconfinthigh[1:indswitch],rev(PHS$slidingregconfintlow[1:indswitch])),col = adjustcolor("gray", alpha.f = 0.4),
  border = NA
)
polygon(x = c(as.Date(PHS$slidedate)[(indswitch+2):nlength],rev(as.Date(PHS$slidedate)[(indswitch+2):nlength])),
y = c(PHS$slidingregconfinthigh[(indswitch+2):nlength],rev(PHS$slidingregconfintlow[(indswitch+2):nlength])),col = adjustcolor("gray", alpha.f = 0.4),
  border = NA
)

offset = c(rep(0.25,3),-0.5,0.2,-0.25,-0.35,-0.35,-0.35,0.35)
offsetx= c(10,rep(0,4),-10,0,0,-10,0)
aligneddata = SCO_join
cc=0
for(bb in 1:length(covar$name25)){
#print(bb)
	if(covar$name25[bb] %in% covar$name50){
		cc=cc+1
	subsetdata = data.table(aligneddata[as.Date(aligneddata$Date)>= as.Date(covar$cut50start[cc]) & as.Date(aligneddata$Date)<= as.Date(covar$cut50end[cc]),])
	if(dim(subsetdata)[1]>0){
	COEF = coef(subsetdata[,as.list(lm(I(CIS -0) ~ 0 + WW)),])
	CONF = confint(subsetdata[,as.list(lm(I(CIS -0) ~ 0 + WW)),])
	lines(as.Date(subsetdata$Date),rep(COEF,length(subsetdata$Date)), col=phscol,lwd=2.5)
	lines(as.Date(subsetdata$Date),rep(CONF[1],length(subsetdata$Date)), col=phscol,lwd=1.25)
	lines(as.Date(subsetdata$Date),rep(CONF[2],length(subsetdata$Date)), col=phscol,lwd=1.25)
	text(mean(subsetdata$Date)+offsetx[cc],CONF[1]-offset[cc], covar$name50[cc],col=phscol,cex=0.75)
	
	
	polygon(x = c(as.Date(subsetdata$Date),rev(as.Date(subsetdata$Date))),
y = c(rep(CONF[2],length(subsetdata$Date)),rev(rep(CONF[1],length(subsetdata$Date)))),col = adjustcolor(phscol, alpha.f = 0.4),
  border = NA
)
}}
}

#legend("topleft",c("Sliding 30 day window", "Variant proportion above 50% cutoff","All data"),pch=c(20,NA,NA),col=c("darkgrey",phscol,"black"),lty = c(NA,1,2),lwd = c(NA,2.5,2),bty="n",title="Regression coefficient and 95% CI") 

legend("topleft",c("", "",""),pch=c(NA,NA,NA),
col=c(adjustcolor("gray", alpha.f = 0.4),adjustcolor(phscol, alpha.f = 0.4),adjustcolor("black", alpha.f = 0.4)),lwd=11,
lty = c(1,1,1),bty="n",title="") 

legend("topleft",c("Sliding 30 day window", "Variant proportion above 50% cutoff","All data"),pch=c(20,NA,NA),
col=c("darkgrey",sepacol,"black"),
lty = c(NA,1,2),lwd = c(NA,2.5,2),bty="n",title="Regression coefficient and 95% CI") 


dev.off()

#### sepa

file_name="../Figures/Figure_cis_ww_regression_sepa.pdf"
pdf(file = paste0(file_name), width = mm_to_inches(180), height = 4)
par(mar=c(2,5,0.5,0.5),oma=c(0,0,0,0))
plot(as.Date(PHS$slidedate),PHS$slidingregcoef,xlab="",ylim=c(0,3.4),ylab=expression(paste("Regression coefficient m (CIS = m ", hat(I)[agg],")")),col=NA)
abline(h = Overall_regressioncoef2,lty = 2,lwd = 2,col="black")
#abline(h = Overall_regressionconfint2[[1]],lty = 2,lwd = 1,col="black")
#abline(h = Overall_regressionconfint2[[2]],lty = 2,lwd = 1,col="black")

polygon(x = c(as.Date(PHS$slidedate)[1]-200,rep(as.Date(PHS$slidedate)[708]+200,2),as.Date(PHS$slidedate)[1]-200),
y = c(rep(Overall_regressionconfint2[[2]],2),rep(Overall_regressionconfint2[[1]],2)),
col = adjustcolor("black", alpha.f = 0.4),
  border = NA
)

points(as.Date(SEPA$slidedate),SEPA$slidingregcoef,col="darkgrey",pch=20,cex=0.5)
#points(as.Date(SEPA$slidedate),SEPA$slidingregconfintlow,col="lightgrey",pch=20,cex=0.1)
#points(as.Date(SEPA$slidedate),SEPA$slidingregconfinthigh,col="lightgrey",pch=20,cex=0.1)
indswitch=631 #breakpoint in CIS
nlength = length(SEPA$slidedate)
polygon(x = c(as.Date(SEPA$slidedate)[1:indswitch],rev(as.Date(SEPA$slidedate)[1:indswitch])),
y = c(SEPA$slidingregconfinthigh[1:indswitch],rev(SEPA$slidingregconfintlow[1:indswitch])),col = adjustcolor("gray", alpha.f = 0.4),
  border = NA
)
polygon(x = c(as.Date(SEPA$slidedate)[(indswitch+2):nlength],rev(as.Date(SEPA$slidedate)[(indswitch+2):nlength])),
y = c(SEPA$slidingregconfinthigh[(indswitch+2):nlength],rev(SEPA$slidingregconfintlow[(indswitch+2):nlength])),col = adjustcolor("gray", alpha.f = 0.4),
  border = NA
)


offset = c(-0.6,rep(0.25,2),-0.7,0.3,-0.25,-0.7,-1.2,0.35,0.35)
offsetx= c(10,rep(0,4),-10,0,0,-10,0)
aligneddata = SCO_join2
cc=0
for(bb in 1:length(covar$name25)){
#print(bb)
	if(covar$name25[bb] %in% covar$name50){
		cc=cc+1
	subsetdata = data.table(aligneddata[as.Date(aligneddata$Date)>= as.Date(covar$cut50start[cc]) & as.Date(aligneddata$Date)<= as.Date(covar$cut50end[cc]),])
	if(dim(subsetdata)[1]>0){
	COEF = coef(subsetdata[,as.list(lm(I(CIS -0) ~ 0 + WW)),])
	CONF = confint(subsetdata[,as.list(lm(I(CIS -0) ~ 0 + WW)),])
	lines(as.Date(subsetdata$Date),rep(COEF,length(subsetdata$Date)), col=sepacol,lwd=2.5)
	lines(as.Date(subsetdata$Date),rep(CONF[1],length(subsetdata$Date)), col=sepacol,lwd=1.25)
	lines(as.Date(subsetdata$Date),rep(CONF[2],length(subsetdata$Date)), col=sepacol,lwd=1.25)
	text(mean(subsetdata$Date)+offsetx[cc],CONF[1]-offset[cc], covar$name50[cc],col=sepacol,cex=0.75)
	
polygon(x = c(as.Date(subsetdata$Date),rev(as.Date(subsetdata$Date))),
y = c(rep(CONF[2],length(subsetdata$Date)),rev(rep(CONF[1],length(subsetdata$Date)))),col = adjustcolor(sepacol, alpha.f = 0.4),
  border = NA
)
	
}}
}


legend("topleft",c("", "",""),pch=c(NA,NA,NA),
col=c(adjustcolor("gray", alpha.f = 0.4),adjustcolor(sepacol, alpha.f = 0.4),adjustcolor("black", alpha.f = 0.4)),lwd=11,
lty = c(1,1,1),bty="n",title="") 

legend("topleft",c("Sliding 30 day window", "Variant proportion above 50% cutoff","All data"),pch=c(20,NA,NA),
col=c("darkgrey",sepacol,"black"),
lty = c(NA,1,2),lwd = c(NA,2.5,2),bty="n",title="Regression coefficient and 95% CI") 

dev.off()