##CCF analysis code

TEST = load_Testing()
HOSP = load_HospAdmissions()
wwall = load_ww_full()
OO = CombiningWWmeasurements(wwall,NA)

###Signals
#Cases    - no NA
#Test %   - no NA
#ww7      - no NA, but not always daily values
#hosp     - NA at beginning (1 day mostly is difference)
#deaths   - NA at end   (1 day diff throughout)

index = which(TEST$HBName == "Scotland") #index for national stats
t_death = TEST$Date[index]
death = TEST$DailyDeaths[index] 
#remove NAs
t_death = t_death[which(!is.na(death))]
death = death[which(!is.na(death))]
t_case = TEST$Date[index]
case = TEST$PositiveTests[index]
t_pos = TEST$Date[index]
pos = TEST$test_positivity[index]
ww7 = load_ww_averaged()  #low resolution!!
t_ww = ww7$Date
ww = ww7$WastewaterSevenDayAverageMgc
t_hosp = TEST$Date[index]
hosp = TEST$HospitalAdmissions[index]
#remove NA
t_hosp = t_hosp[2:length(t_hosp)]
hosp = hosp[2:length(hosp)]
t_OO = as.Date(OO$Date)
OO = OO$pwAvg

##additional testing type data##
t_p1 = TEST$Date[index]
p1 =TEST$PositivePillar1[index]
t_p2 =TEST$Date[index]
p2 =  TEST$PositivePillar2[index]
t_lfd=TEST$Date[index]
lfd = TEST$PositiveTestsLFDOnly[index]
##



###Plotting symbols,colors, etc.
#hosp, death, case, positivity, Pillar I, Pillar II, LFD
COLS =  viridis_pal()(7)
COLS = COLS[c(1,3,5,7,2,4,6)]
PCHsig = list("+",16,18,15,8,17,"^") 
PCHnsig = c(NA,21,NA,22,NA,24,NA)
#deaths and test positivity have some ccf with p>0.05, need open symbols
#and also Pillar II  



file_name="../Figures/FigSuppCrossCorr.pdf"
pdf(file = paste0(file_name), width = 10, height = 8)
par(mfrow=c(2,3))

WW1p = ccf_withpw(t_ww,ww,t_hosp,hosp, 25)
S1p = significantlags_ccf(WW1p)
WW2p = ccf_withpw(t_ww,ww,t_death,death, 25)
S2p = significantlags_ccf(WW2p)
WW3p = ccf_withpw(t_ww,ww,t_case,case, 25)
S3p = significantlags_ccf(WW3p)
WW4p = ccf_withpw(t_ww,ww,t_pos,pos, 25)
S4p = significantlags_ccf(WW4p)

ww3pp1 = ccf_withpw(t_ww,ww,t_p1,p1, 25)
S3pp1 = significantlags_ccf(ww3pp1)
ww3pp2 = ccf_withpw(t_ww,ww,t_p2,p2, 25)
S3pp2 = significantlags_ccf(ww3pp2)
ww3plfd = ccf_withpw(t_ww,ww,t_lfd,lfd, 25)
S3pplfd = significantlags_ccf(ww3plfd)

plot(WW1p$lag,WW1p$ccf_na,ylim=c(0,0.85),pch=PCHsig[[1]],xlab="lag (days) added to the wastewater series", ylab="CCF",main="PHS against",col=COLS[1])
abline(v = WW1p$lag[which(WW1p$ccf_na==max(WW1p$ccf_na))],lty=2,col=COLS[1]) #ww[t-2]
points(WW2p$lag[which(WW2p$lag %in% S2p$na)],WW2p$ccf_na[which(WW2p$lag %in% S2p$na)],col=COLS[2],pch=PCHsig[[2]])
points(WW2p$lag[which(!(WW2p$lag %in% S2p$na))],WW2p$ccf_na[which(!(WW2p$lag %in% S2p$na))],col=COLS[2],pch=PCHnsig[[2]])
abline(v = WW2p$lag[which(WW2p$ccf_na==max(WW2p$ccf_na))],lty=2,col=COLS[2]) # ww[t-11]
points(WW3p$lag,WW3p$ccf_na,col=COLS[3],pch=PCHsig[[3]])
abline(v = WW3p$lag[which(WW3p$ccf_na==max(WW3p$ccf_na))],lty=2,col=COLS[3]) # ww[t+4]
points(WW4p$lag,WW4p$ccf_na,col=COLS[4],pch=PCHsig[[4]])
abline(v = WW4p$lag[which(WW4p$ccf_na==max(WW4p$ccf_na))],lty=1,col=COLS[4]) #0 lag

points(ww3pp1$lag,ww3pp1$ccf_na,col=COLS[5],pch=PCHsig[[5]])
abline(v = ww3pp1$lag[which(ww3pp1$ccf_na==max(ww3pp1$ccf_na))],lty=2,col=COLS[5],lwd=2) #0 lag
points(ww3pp2$lag,ww3pp2$ccf_na,col=COLS[6],pch=PCHsig[[6]])
abline(v = ww3pp2$lag[which(ww3pp2$ccf_na==max(ww3pp2$ccf_na))],lty=2,col=COLS[6]) #0 lag
points(ww3plfd$lag,ww3plfd$ccf_na,col=COLS[7],pch=PCHsig[[7]])
abline(v = ww3plfd$lag[which(ww3plfd$ccf_na==max(ww3plfd$ccf_na))],lty=2,col=COLS[7]) #0 lag

legend("topleft",c("Positive tests","Positivity","Hospital admissions","Daily deaths","Pillar I (PCR)","Pillar II (antigen)","LFD positive"),pch=list(PCHsig[[3]],PCHsig[[4]],as.integer(charToRaw(PCHsig[[1]])),PCHsig[[2]],PCHsig[[5]],PCHsig[[6]],as.integer(charToRaw(PCHsig[[7]]))),col=c(COLS[3],COLS[4],COLS[1],COLS[2],COLS[5],COLS[6],COLS[7]),bty="n")
mtext("a", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)


WWsepaphs = ccf_withpw(t_OO,OO,t_ww,ww, 25)
Sww = significantlags_ccf(WWsepaphs)
plot(WWsepaphs$lag,WWsepaphs$ccf_na,ylim=c(0,0.85),pch=19,xlab="lag (days) added to the wastewater series", ylab="CCF",col="grey",main="SEPA against PHS")
abline(v = WWsepaphs$lag[which(WWsepaphs$ccf_na==max(WWsepaphs$ccf_na))],lty=2,col="grey") #ww[t-2]
mtext("b", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)

#w. SEPA
WW1 = ccf_withpw(t_OO,OO,t_hosp,hosp, 25)
S1 = significantlags_ccf(WW1)
WW2 = ccf_withpw(t_OO,OO,t_death,death, 25)
S2 = significantlags_ccf(WW2)
WW3 = ccf_withpw(t_OO,OO,t_case,case, 25)
S3 = significantlags_ccf(WW3)
WW4 = ccf_withpw(t_OO,OO,t_pos,pos, 25)
S4 = significantlags_ccf(WW4)

ww3p1 = ccf_withpw(t_OO,OO,t_p1,p1, 25)
S3p1 = significantlags_ccf(ww3p1)
ww3p2 = ccf_withpw(t_OO,OO,t_p2,p2, 25)
S3p2 = significantlags_ccf(ww3p2)
ww3lfd = ccf_withpw(t_OO,OO,t_lfd,lfd, 25)
S3lfd = significantlags_ccf(ww3lfd)

plot(WW1$lag,WW1$ccf_na,ylim=c(0,0.85),pch=PCHsig[[1]],xlab="lag (days) added to the wastewater series", ylab="CCF",main="SEPA against",col=COLS[1])
abline(v = WW1$lag[which(WW1$ccf_na==max(WW1$ccf_na))],lty=2,col=COLS[1]) #ww[t-2]
points(WW2$lag[which(WW2$lag %in% S2$na)],WW2$ccf_na[which(WW2$lag %in% S2$na)],col=COLS[2],pch=PCHsig[[2]])
points(WW2$lag[which(!(WW2$lag %in% S2$na))],WW2$ccf_na[which(!(WW2$lag %in% S2$na))],col=COLS[2],pch=PCHnsig[[2]])
abline(v = WW2$lag[which(WW2$ccf_na==max(WW2$ccf_na))],lty=2,col=COLS[2]) # ww[t-11]
points(WW3$lag,WW3$ccf_na,col=COLS[4],pch=PCHsig[[3]])
abline(v = WW3$lag[which(WW3$ccf_na==max(WW3$ccf_na))],lty=1,col=COLS[3]) # ww[t+4]
points(WW4$lag,WW4$ccf_na,col=COLS[4],pch=PCHsig[[4]])
abline(v = WW4$lag[which(WW4$ccf_na==max(WW4$ccf_na))],lty=2,col=COLS[4]) #0 lag


points(ww3p1$lag,ww3p1$ccf_na,col=COLS[5],pch=PCHsig[[5]])
abline(v = ww3p1$lag[which(ww3p1$ccf_na==max(ww3p1$ccf_na))],lty=2,col=COLS[5]) #0 lag
points(ww3p2$lag[which(ww3p2$lag %in% S3p2$na)],ww3p2$ccf_na[which(ww3p2$lag %in% S3p2$na)],col=COLS[6],pch=PCHsig[[6]])
points(ww3p2$lag[which(!(ww3p2$lag %in% S3p2$na))],ww3p2$ccf_na[which(!(ww3p2$lag %in% S3p2$na))],col=COLS[6],pch=PCHnsig[[6]])
abline(v = ww3p2$lag[which(ww3p2$ccf_na==max(ww3p2$ccf_na))],lty=2,col=COLS[6],lwd=2) #0 lag
points(ww3lfd$lag,ww3lfd$ccf_na,col=COLS[7],pch=PCHsig[[7]])
abline(v = ww3lfd$lag[which(ww3lfd$ccf_na==max(ww3lfd$ccf_na))],lty=2,col=COLS[7]) #0 lag
legend("topleft",c("Positive tests","Positivity","Hospital admissions","Daily deaths","Pillar I (PCR)","Pillar II (antigen)","LFD positive"),pch=list(PCHsig[[3]],PCHsig[[4]],as.integer(charToRaw(PCHsig[[1]])),PCHsig[[2]],PCHsig[[5]],PCHsig[[6]],as.integer(charToRaw(PCHsig[[7]]))),col=c(COLS[3],COLS[4],COLS[1],COLS[2],COLS[5],COLS[6],COLS[7]),bty="n")
mtext("c", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)


#with linear interpolation

 plot(WW1p$lag,WW1p$ccf_a,ylim=c(0,0.85),pch=PCHsig[[1]],xlab="lag (days) added to the wastewater series", ylab="CCF",main="PHS against",col=COLS[1])
 abline(v = WW1p$lag[which(WW1p$ccf_a==max(WW1p$ccf_a))],lty=2,col=COLS[1]) #ww[t-2]
 points(WW2p$lag[which(WW2p$lag %in% S2p$a)],WW2p$ccf_a[which(WW2p$lag %in% S2p$a)],col=COLS[2],pch=PCHsig[[2]])
points(WW2p$lag[which(!(WW2p$lag %in% S2p$a))],WW2p$ccf_a[which(!(WW2p$lag %in% S2p$a))],col=COLS[2],pch=PCHnsig[[2]])
 abline(v = WW2p$lag[which(WW2p$ccf_a==max(WW2p$ccf_a))],lty=2,col=COLS[2]) # ww[t-11]
 points(WW3p$lag,WW3p$ccf_a,col=COLS[3],pch=PCHsig[[3]])
 abline(v = WW3p$lag[which(WW3p$ccf_a==max(WW3p$ccf_a))],lty=1,col=COLS[3]) # ww[t+4]
 points(WW4p$lag,WW4p$ccf_a,col=COLS[4],pch=PCHsig[[4]])
 abline(v = WW4p$lag[which(WW4p$ccf_a==max(WW4p$ccf_a))],lty=2,col=COLS[4]) #0 lag
 
 points(ww3pp1$lag,ww3pp1$ccf_a,col=COLS[5],pch=PCHsig[[5]])
abline(v = ww3pp1$lag[which(ww3pp1$ccf_a==max(ww3pp1$ccf_a))],lty=2,col=COLS[5]) #0 lag
points(ww3pp2$lag[which(ww3pp2$lag %in% S3pp2$a)],ww3pp2$ccf_a[which(ww3pp2$lag %in% S3pp2$na)],col=COLS[6],pch=PCHsig[[6]])
points(ww3pp2$lag[which(!(ww3pp2$lag %in% S3pp2$a))],ww3pp2$ccf_a[which(!(ww3pp2$lag %in% S3pp2$a))],col=COLS[6],pch=PCHnsig[[6]])
abline(v = ww3pp2$lag[which(ww3pp2$ccf_a==max(ww3pp2$ccf_a))],lty=2,col=COLS[6],lwd=2) #0 lag
points(ww3plfd$lag,ww3plfd$ccf_a,col=COLS[7],pch=PCHsig[[7]])
abline(v = ww3plfd$lag[which(ww3plfd$ccf_a==max(ww3plfd$ccf_a))],lty=2,col=COLS[7]) #0 lag
legend("topleft",c("Positive tests","Positivity","Hospital admissions","Daily deaths","Pillar I (PCR)","Pillar II (antigen)","LFD positive"),pch=list(PCHsig[[3]],PCHsig[[4]],as.integer(charToRaw(PCHsig[[1]])),PCHsig[[2]],PCHsig[[5]],PCHsig[[6]],as.integer(charToRaw(PCHsig[[7]]))),col=c(COLS[3],COLS[4],COLS[1],COLS[2],COLS[5],COLS[6],COLS[7]),bty="n")
mtext("d", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)

plot(WWsepaphs$lag,WWsepaphs$ccf_a,ylim=c(0,0.85),pch=19,xlab="lag (days) added to the wastewater series", ylab="CCF",col="grey",main="SEPA against PHS")
abline(v = WWsepaphs$lag[which(WWsepaphs$ccf_a==max(WWsepaphs$ccf_a))],lty=2,col="grey") #ww[t-2]
mtext("e", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)

plot(WW1$lag,WW1$ccf_a,ylim=c(0,0.85),pch=PCHsig[[1]],xlab="lag (days) added to the wastewater series", ylab="CCF",main="SEPA against",col=COLS[1])
abline(v = WW1$lag[which(WW1$ccf_a==max(WW1$ccf_a))],lty=1,col=COLS[1]) #ww[t-2]
points(WW2$lag[which(WW2$lag %in% S2$a)],WW2$ccf_a[which(WW2$lag %in% S2$a)],col=COLS[2],pch=PCHsig[[2]])
points(WW2$lag[which(!(WW2$lag %in% S2$a))],WW2$ccf_a[which(!(WW2$lag %in% S2$a))],col=COLS[2],pch=PCHnsig[[2]])
abline(v = WW2$lag[which(WW2$ccf_a==max(WW2$ccf_a))],lty=2,col=COLS[2]) # ww[t-11]
points(WW3$lag,WW3$ccf_a,col=COLS[3],pch=PCHsig[[3]])
abline(v = WW3$lag[which(WW3$ccf_a==max(WW3$ccf_a))],lty=1,col=COLS[3]) # ww[t+4]
points(WW4$lag,WW4$ccf_a,col=COLS[4],pch=PCHsig[[4]])
abline(v = WW4$lag[which(WW4$ccf_a==max(WW4$ccf_a))],lty=2,col=COLS[4]) #0 lag

points(ww3p1$lag,ww3p1$ccf_a,col=COLS[5],pch=PCHsig[[5]])
abline(v = ww3p1$lag[which(ww3p1$ccf_a==max(ww3p1$ccf_a))],lty=2,col=COLS[5],lwd=2) #0 lag
points(ww3p2$lag[which(ww3p2$lag %in% S3p2$a)],ww3p2$ccf_a[which(ww3p2$lag %in% S3p2$a)],col=COLS[6],pch=PCHsig[[6]])
points(ww3p2$lag[which(!(ww3p2$lag %in% S3p2$a))],ww3p2$ccf_a[which(!(ww3p2$lag %in% S3p2$a))],col=COLS[6],pch=PCHnsig[[6]])
abline(v = ww3p2$lag[which(ww3p2$ccf_a==max(ww3p2$ccf_a))],lty=2,col=COLS[6],lwd=2) #0 lag
points(ww3lfd$lag,ww3lfd$ccf_a,col=COLS[7],pch=PCHsig[[7]])
abline(v = ww3lfd$lag[which(ww3lfd$ccf_a==max(ww3lfd$ccf_a))],lty=2,col=COLS[7]) #0 lag
legend("topleft",c("Positive tests","Positivity","Hospital admissions","Daily deaths","Pillar I (PCR)","Pillar II (antigen)","LFD positive"),pch=list(PCHsig[[3]],PCHsig[[4]],as.integer(charToRaw(PCHsig[[1]])),PCHsig[[2]],PCHsig[[5]],PCHsig[[6]],as.integer(charToRaw(PCHsig[[7]]))),col=c(COLS[3],COLS[4],COLS[1],COLS[2],COLS[5],COLS[6],COLS[7]),bty="n")
mtext("f", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)
dev.off()


#free mass testing from 1 April 2022 and the end of universal admissions testing in August 2022
file_name="../Figures/FigSuppCrossCorr_afterFT.pdf"
pdf(file = paste0(file_name), width = 10, height = 8)
dat1 = "2022-04-01"
dat2 = "2023-10-01"

WW1 = ccf_withpw(t_ww[t_ww>=dat1 & t_ww<=dat2],ww[t_ww>=dat1 & t_ww<=dat2],t_hosp[t_hosp>=dat1 & t_hosp<=dat2],hosp[t_hosp>=dat1 & t_hosp<=dat2], 25)
S1 = significantlags_ccf(WW1)
WW2 = ccf_withpw(t_ww[t_ww>=dat1 & t_ww<=dat2],ww[t_ww>=dat1 & t_ww<=dat2],t_death[t_death>=dat1 & t_death<=dat2],death[t_death>=dat1 & t_death<=dat2], 25)
S2 = significantlags_ccf(WW2)
WW3 = ccf_withpw(t_ww[t_ww>=dat1 & t_ww<=dat2],ww[t_ww>=dat1 & t_ww<=dat2],t_case[t_case>=dat1 & t_case<=dat2],case[t_case>=dat1 & t_case<=dat2], 25)
S3 = significantlags_ccf(WW3)
WW4 = ccf_withpw(t_ww[t_ww>=dat1 & t_ww<=dat2],ww[t_ww>=dat1 & t_ww<=dat2],t_pos[t_pos>=dat1 & t_pos<=dat2],pos[t_pos>=dat1 & t_pos<=dat2], 25)
S4 = significantlags_ccf(WW4)
WW5 = ccf_withpw(t_ww[t_ww>=dat1 & t_ww<=dat2],ww[t_ww>=dat1 & t_ww<=dat2],t_lfd[t_lfd>=dat1 & t_lfd<=dat2],lfd[t_lfd>=dat1 & t_lfd<=dat2], 25)
S5 = significantlags_ccf(WW5)
WW6 = ccf_withpw(t_ww[t_ww>=dat1 & t_ww<=dat2],ww[t_ww>=dat1 & t_ww<=dat2],t_p1[t_p1>=dat1 & t_p1<=dat2],p1[t_p1>=dat1 & t_p1<=dat2], 25)
S6 = significantlags_ccf(WW6)
WW7 = ccf_withpw(t_ww[t_ww>=dat1 & t_ww<=dat2],ww[t_ww>=dat1 & t_ww<=dat2],t_p2[t_p2>=dat1 & t_p2<=dat2],p2[t_p2>=dat1 & t_p2<=dat2], 25)
S7 = significantlags_ccf(WW7)

#interp version
par(mfrow=c(1,2))
plot(t_p2,p2,type="l",col=COLS[6],xlab="",ylab="Positive tests")
abline(v=as.Date("2022-04-01"),lty=2,col="darkgrey")
lines(t_p1,p1,col=COLS[5])
lines(t_lfd,lfd,col=COLS[7])
legend("topleft",c("Pillar I (PCR)","Pillar II (antigen)","LFD positive"),pch=list(PCHsig[[5]],PCHsig[[6]],as.integer(charToRaw(PCHsig[[7]]))),col=c(COLS[5],COLS[6],COLS[7]),bty="n")
mtext("a", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)

plot(WW1$lag,WW1$ccf_a,ylim=c(0,0.9),pch=19,xlab="lag (days) added to the wastewater series",ylab="CCF",col=NA)
abline(v = WW1$lag[which(WW1$ccf_a==max(WW1$ccf_a))],lty=2,col=COLS[1]) #ww[t-2]
points(WW1$lag[which(WW1$lag %in% S1$a)],WW1$ccf_a[which(WW1$lag %in% S1$a)],col=COLS[1],pch=PCHsig[[1]])
points(WW1$lag[which(!(WW1$lag %in% S1$a))],WW1$ccf_a[which(!(WW1$lag %in% S1$a))],col=COLS[1],pch=PCHnsig[[1]])
#points(WW2$lag,WW2$ccf_a,col="black",pch=19)
points(WW2$lag[which(WW2$lag %in% S2$a)],WW2$ccf_a[which(WW2$lag %in% S2$a)],col=COLS[2],pch=PCHsig[[2]])
points(WW2$lag[which(!(WW2$lag %in% S2$a))],WW2$ccf_a[which(!(WW2$lag %in% S2$a))],col=COLS[2],pch=PCHnsig[[2]])
abline(v = WW2$lag[which(WW2$ccf_a==max(WW2$ccf_a))],lty=2,col=COLS[2]) # ww[t-11]
#points(WW3$lag,WW3$ccf_a,col="blue",pch=19)
points(WW3$lag[which(WW3$lag %in% S3$a)],WW3$ccf_a[which(WW3$lag %in% S3$a)],col=COLS[3],pch=PCHsig[[3]])
points(WW3$lag[which(!(WW3$lag %in% S3$a))],WW3$ccf_a[which(!(WW3$lag %in% S3$a))],col=COLS[3],pch=PCHnsig[[3]])
abline(v = WW3$lag[which(WW3$ccf_a==max(WW3$ccf_a))],lty=2,col=COLS[3]) # ww[t+4]
#points(WW4$lag,WW4$ccf_a,col="brown",pch=19)
points(WW4$lag[which(WW4$lag %in% S4$a)],WW4$ccf_a[which(WW4$lag %in% S4$a)],col=COLS[4],pch=PCHsig[[4]])
points(WW4$lag[which(!(WW4$lag %in% S4$a))],WW4$ccf_a[which(!(WW4$lag %in% S4$a))],col=COLS[4],pch=PCHnsig[[4]])
abline(v = WW4$lag[which(WW4$ccf_a==max(WW4$ccf_a))],lty=2,col=COLS[4]) #0 lag
#points(WW5$lag,WW5$ccf_a,col="darkblue",pch=19)
points(WW5$lag[which(WW5$lag %in% S5$a)],WW5$ccf_a[which(WW5$lag %in% S5$a)],col=COLS[7],pch=PCHsig[[7]])
points(WW5$lag[which(!(WW5$lag %in% S5$a))],WW5$ccf_a[which(!(WW5$lag %in% S5$a))],col=COLS[7],pch=PCHnsig[[7]])
abline(v = WW5$lag[which(WW5$ccf_a==max(WW5$ccf_a))],lty=2,col=COLS[7]) #0 lag
#points(WW6$lag,WW6$ccf_a,col="purple",pch=19)
points(WW6$lag[which(WW6$lag %in% S6$a)],WW6$ccf_a[which(WW6$lag %in% S6$a)],col=COLS[5],pch=PCHsig[[5]])
points(WW6$lag[which(!(WW6$lag %in% S6$a))],WW6$ccf_a[which(!(WW6$lag %in% S6$a))],col=COLS[5],pch=PCHnsig[[5]])
abline(v = WW6$lag[which(WW6$ccf_a==max(WW6$ccf_a))],lty=2,col=COLS[5]) #0 lag
#points(WW7$lag,WW7$ccf_a,col="pink",pch=19)
points(WW7$lag[which(WW7$lag %in% S7$a)],WW7$ccf_a[which(WW7$lag %in% S7$a)],col=COLS[6],pch=PCHsig[[6]])
points(WW7$lag[which(!(WW7$lag %in% S7$a))],WW7$ccf_a[which(!(WW7$lag %in% S7$a))],col=COLS[6],pch=PCHnsig[[6]])
abline(v = WW7$lag[which(WW7$ccf_a==max(WW7$ccf_a))],lty=2,col=COLS[6]) #0 lag
legend("topleft",c("Positive tests","Positivity","Hospital admissions","Daily deaths"),pch=list(PCHsig[[3]],PCHsig[[4]],as.integer(charToRaw(PCHsig[[1]])),PCHsig[[2]]),col=c(COLS[3],COLS[4],COLS[1],COLS[2]),bty="n")
mtext("b", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)
dev.off()
