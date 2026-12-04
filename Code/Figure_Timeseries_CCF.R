#Figure 1. Signals

## load up data

TEST = load_Testing()
HOSP = load_HospAdmissions()
ww7 = load_ww_averaged()  #low resolution!!
wwall = load_ww_full()
OO = CombiningWWmeasurements(wwall,NA)  #all!
#rough correspondence
#J06000223	Scotland	Na h-Eileanan Siar; Highland; Moray; Orkney Islands; Shetland Islands; Aberdeen City; Aberdeenshire; Argyll and Bute
#J06000224	Scotland	Clackmannanshire; Falkirk; Stirling; Angus; Dundee City; Fife; Perth and Kinross
#J06000225	Scotland	East Renfrewshire; Inverclyde; Renfrewshire; West Dunbartonshire; East Dunbartonshire; Glasgow City
#J06000226	Scotland	East Lothian; Midlothian; City of Edinburgh; West Lothian
#J06000227	Scotland	South Lanarkshire; North Lanarkshire
#J06000228	Scotland	Dumfries and Galloway; East Ayrshire; North Ayrshire; Scottish Borders; South Ayrshire

#(Empty):   Oban, Dunoon, Haddington, Jedburgh

#use GIS to match sites with CIS regions

J06000223 = CombiningWWmeasurements(wwall,"J06000223")
J06000224 = CombiningWWmeasurements(wwall,"J06000224")
J06000225 = CombiningWWmeasurements(wwall,"J06000225")
J06000226 = CombiningWWmeasurements(wwall,"J06000226")
J06000227 = CombiningWWmeasurements(wwall,"J06000227")
J06000228 = CombiningWWmeasurements(wwall,"J06000228")


#ccf 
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

#ccf analysis
WW1p = ccf_withpw(t_ww,ww,t_hosp,hosp, 25)
S1p = significantlags_ccf(WW1p)
WW2p = ccf_withpw(t_ww,ww,t_death,death, 25)
S2p = significantlags_ccf(WW2p)
WW3p = ccf_withpw(t_ww,ww,t_case,case, 25)
S3p = significantlags_ccf(WW3p)
WW4p = ccf_withpw(t_ww,ww,t_pos,pos, 25)
S4p = significantlags_ccf(WW4p)

## plotting
YEARS = as.Date(c("2020-01-01","2021-01-01","2022-01-01","2023-01-01","2024-01-01"))
MONTHS = as.Date(c("2020-02-01","2020-03-01","2020-04-01","2020-05-01","2020-06-01","2020-07-01","2020-08-01","2020-09-01","2020-10-01","2020-11-01","2020-12-01",
"2021-02-01","2021-03-01","2021-04-01","2021-05-01","2021-06-01","2021-07-01","2021-08-01","2021-09-01","2021-10-01","2021-11-01","2021-12-01",
"2022-02-01","2022-03-01","2022-04-01","2022-05-01","2022-06-01","2022-07-01","2022-08-01","2022-09-01","2022-10-01","2022-11-01","2022-12-01",
"2023-02-01","2023-03-01","2023-04-01","2023-05-01","2023-06-01","2023-07-01","2023-08-01","2023-09-01","2023-10-01","2023-11-01","2023-12-01"
))
index = which(TEST$HBName == "Scotland") #index for national stats

###Plotting symbols,colors, etc.
#hosp, death, case, positivity, Pillar I, Pillar II, LFD
COLS =  viridis_pal()(7)
COLS = COLS[c(1,3,5,7,2,4,6)]
PCHsig = list("+",16,18,15,8,17,"^") 
PCHnsig = c(NA,21,NA,22,NA,24,NA)
#deaths and test positivity have some ccf with p>0.05, need open symbols
#and also Pillar II  
 
file_name="../Figures/Fig_ts_data.pdf"
pdf(file = paste0(file_name), width = 7, height = 7)
reps = 1
#mat <- matrix(c(1, rep(6,reps), 2, rep(6,reps), 3, rep(6,reps),4, rep(6,reps),5, rep(6,reps)), nrow = 5, byrow = TRUE)
mat <- matrix(c(1, rep(3,reps), 2, rep(6,reps), 4, rep(6,reps),5, rep(6,reps)), nrow = 4, byrow = TRUE)

layout(mat)

par(mai = c(1, 0.1, 0.1, 0.0),mar = c(2,5,0.6,0.25))

#par(mfrow=c(5,2),mai = c(1, 0.1, 0.1, 0.0),mar = c(2,5,0.25,0.25))
#cases
plot(TEST$Date[index],TEST$PositiveTests[index],xlab="",ylab="Positive tests",type='l',col=COLS[3])
abline(v=MONTHS,lty="3D",col="darkgrey",lwd=0.5)
abline(v=YEARS,lty=2,col="darkgrey",lwd=2)
mtext("a", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)

#positivity
plot(TEST$Date[index],TEST$test_positivity[index],xlab="",ylab="Positivity (%)",type='l',col=COLS[4])
abline(v=MONTHS,lty="3D",col="darkgrey",lwd=0.5)
abline(v=YEARS,lty=2,col="darkgrey",lwd=2)
mtext("b", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)

mylims= par("usr")

#wastewater
ww7 = rbind(ww7,c(TEST$Date[1],NA))
plot(ww7$Date,ww7$WastewaterSevenDayAverageMgc,xaxs="i",xlim=c(mylims[1],mylims[2]),type='l',xlab="",ylab="7 day average \nwastewater (Mgc)")
abline(v=MONTHS,lty="3D",col="darkgrey",lwd=0.5)
abline(v=YEARS,lty=2,col="darkgrey",lwd=2)

mtext("e", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)

#hospitalizations
plot(HOSP$Date,HOSP$NumberAdmitted,xlab="",xaxs="i",xlim=c(mylims[1],mylims[2]),ylab="Hospital admissions",type='l',,col=COLS[1])

abline(v=MONTHS,lty="3D",col="darkgrey",lwd=0.5)
abline(v=YEARS,lty=2,col="darkgrey",lwd=2)
mtext("c", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)

#deaths
plot(TEST$Date[index],TEST$DailyDeaths[index],xaxs="i",xlim=c(mylims[1],mylims[2]),xlab="",ylab="Daily deaths",type='l',axes=F,col=COLS[2])

abline(v=MONTHS[1:27],lty="3D",col="darkgrey",lwd=0.5)
abline(v=YEARS[1:3],lty=2,col="darkgrey",lwd=2)
mylims <- par("usr")
axis(3,at=c(mylims[1],TEST$Date[index[826]]),labels=c("",""),lwd.ticks=0)
axis(2)
lines(c(mylims[1],mylims[1]),c(mylims[3],mylims[4]))
lines(c(TEST$Date[index[826]],TEST$Date[index[826]]),c(mylims[3],mylims[4]))
#axis(1,at=c(as.Date(mylims[1],origin="1970-01-01"),"2021-01-01","2022-01-01",TEST$Date[index[826]]),labels=c("","2021","2022",""),lwd.ticks=0)
axis(1,at=c(as.Date(mylims[1],origin="1970-01-01"),TEST$Date[index[826]]),labels=c("",""),lwd.ticks=0)
axis.Date(1,at=c("2021-01-01","2022-01-01"),labels=c("2021","2022"))
mtext("d", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)

par(mai=c(1.02, 1, 0.82, 0.42),mar=c(5.1, 5.1, 4.1, 0.25))

plot(WW1p$lag,WW1p$ccf_a,ylim=c(0,0.85),pch=PCHsig[[1]],xlab="lag (days) added to the wastewater series", ylab="CCF",col=COLS[1])#main="PHS against",col="red")
abline(v = WW1p$lag[which(WW1p$ccf_a==max(WW1p$ccf_a))],lty=2,col=COLS[1]) #ww[t-2]
points(WW2p$lag[which(WW2p$lag %in% S2p$a)],WW2p$ccf_a[which(WW2p$lag %in% S2p$a)],col=COLS[2],pch=PCHsig[[2]])
points(WW2p$lag[which(!(WW2p$lag %in% S2p$a))],WW2p$ccf_a[which(!(WW2p$lag %in% S2p$a))],col=COLS[2],pch=PCHnsig[[2]])
#abline(v = WW2p$lag[which(WW2p$ccf_a==max(WW2p$ccf_a))],lty=2,col="black") # ww[t-11]
segments(x0=WW2p$lag[which(WW2p$ccf_a==max(WW2p$ccf_a))],x1=WW2p$lag[which(WW2p$ccf_a==max(WW2p$ccf_a))],y0 = -0.5,y1=0.7,col=COLS[2],lty=2)
points(WW3p$lag,WW3p$ccf_a,col=COLS[3],pch=PCHsig[[3]])
abline(v = WW3p$lag[which(WW3p$ccf_a==max(WW3p$ccf_a))],lty=2,col=COLS[3]) # ww[t+4]
points(WW4p$lag,WW4p$ccf_a,col=COLS[4],pch=PCHsig[[4]])
abline(v = WW4p$lag[which(WW4p$ccf_a==max(WW4p$ccf_a))],lty=2,col=COLS[4]) #0 lag
legend("topleft",c("Positive tests","Positivity","Hospital admissions","Daily deaths"),pch=list(PCHsig[[3]],PCHsig[[4]],as.integer(charToRaw(PCHsig[[1]])),PCHsig[[2]]),col=c(COLS[3],COLS[4],COLS[1],COLS[2]),bty="n")
text(-20,0.03,"timeseries\n lags\n wastewater",col="darkgrey",cex=1.1)
text(20,0.03,"timeseries\n leads\n wastewater",col="darkgrey",cex=1.1)
Ys = 0.09
arrows(x0 = -15, y0 = Ys, x1 = -20, y1 = Ys, col = "darkgrey", lwd = 2, length = 0.05)
arrows(x0 = 15, y0 = Ys, x1 = 20, y1 = Ys, col = "darkgrey", lwd = 2, length = 0.05)

mtext("f", side = 3, adj = -0.2, line = -1, cex = 1.5, font = 2)

dev.off()