#subnational CIS plot

#Load in CIS
nationalCIS <- loadCIS()

subnational <- read.csv("../Data/oldrecordsCIS_scotland_forsubnational/combined_dataset.csv")

#Geography Code	Region	Local authority areas
#rough correspondence
#J06000223	Scotland	Na h-Eileanan Siar; Highland; Moray; Orkney Islands; Shetland Islands; Aberdeen City; Aberdeenshire; Argyll and Bute
#J06000224	Scotland	Clackmannanshire; Falkirk; Stirling; Angus; Dundee City; Fife; Perth and Kinross
#J06000225	Scotland	East Renfrewshire; Inverclyde; Renfrewshire; West Dunbartonshire; East Dunbartonshire; Glasgow City
#J06000226	Scotland	East Lothian; Midlothian; City of Edinburgh; West Lothian
#J06000227	Scotland	South Lanarkshire; North Lanarkshire
#J06000228	Scotland	Dumfries and Galloway; East Ayrshire; North Ayrshire; Scottish Borders; South Ayrshire
#(Empty):   Oban, Dunoon, Haddington, Jedburgh

#load wastewater and split into corresponding regions.
wwall = load_ww_full()
SCO = CombiningWWmeasurements(wwall,NA)
J06000223 = CombiningWWmeasurements(wwall,"J06000223")
J06000224 = CombiningWWmeasurements(wwall,"J06000224")
J06000225 = CombiningWWmeasurements(wwall,"J06000225")
J06000226 = CombiningWWmeasurements(wwall,"J06000226")
J06000227 = CombiningWWmeasurements(wwall,"J06000227")
J06000228 = CombiningWWmeasurements(wwall,"J06000228")

#mean dates
Dateplottime=c()
for(aa in 1:dim(subnational)[1]){
	Dateplottime[aa] = as.Date(mean(as.Date(c(subnational$Date1[aa],subnational$Date2[aa]))))
}
##Midpoint plots
logchoice="y"
vlines = as.Date(c("2022-01-01","2023-01-01"))
hlines = c(0.5,5)
style=1
alphause = 150
darkblue = rgb(0,0,139,maxColorValue=255,alpha=alphause)
centralcol = darkblue 
cicol = darkblue 
wwcol= rgb(205,133,63,maxColorValue=255,alpha=alphause)
wwcol2 = rgb(139,35,35,maxColorValue=255,alpha=alphause)

CIplot<-function(dts,lower,higher,cicol="darkgrey",style=1){
	if(style == 1){ # plot CIs as verical lines
		for(aa in 1:length(dts)){
			lines(c(dts[aa],dts[aa]),c(lower[aa],higher[aa]),col=cicol)
		}
	} else if(style == 2){
			points(dts[1],higher[1],col=cicol,pch="-")
			points(dts[1],lower[1],col=cicol,pch="-")   #gap break when gap >31 days
			
			timediffs = diff(dts)
			indy = which(timediffs>31) #more than 31 days
			if(length(indy) == 0){# no gaps{
				lines(dts,higher,col=cicol)
				lines(dts,lower,col=cicol)
			}else{			
				L = length(indy)
				D = length(dts)
				counter = 1
				for(vv in 1:L){
					if(length(counter:indy[vv])==1){ #gap at first index
						points(dts[counter],higher[counter],col=cicol,pch="-")
						points(dts[counter],lower[counter],col=cicol,pch="-") 
					}else{
						lines(dts[counter:indy[vv]],higher[counter:indy[vv]],col=cicol)
						lines(dts[counter:indy[vv]],lower[counter:indy[vv]],col=cicol)
					}
					counter = indy[vv]+1
				}
				
				if(counter == D){
					points(dts[counter],higher[counter],col=cicol,pch="-")
					points(dts[counter],lower[counter],col=cicol,pch="-")
				}else{
					lines(dts[counter:D],higher[counter:D],col=cicol)
					lines(dts[counter:D],lower[counter:D],col=cicol)
				}
			
			}
			
			#lines(dts[2:46],higher[2:46],col=cicol)
			#lines(dts[2:46],lower[2:46],col=cicol)
			#lines(dts[47:length(dts)],higher[47:length(dts)],col=cicol)
			#lines(dts[47:length(dts)],lower[47:length(dts)],col=cicol)
	} else{ #plots each upper and lower CI as point
		points(dts,higher,pch=19,col=cicol)
		points(dts,lower,pch=19,col=cicol)
	}
}

ww7 = load_ww_averaged()  #Just national
### here the conversion needs a constant as flowrate already composed into the ww7 measurement - we divide by the const; then multiply by it on the following line.
Val2getcnst = 100 #arbitrary
###
ww7$wwsevenaveragegcL = ww7$WastewaterSevenDayAverageMgc*(10^6)/(flowrate(Val2getcnst,NA)) #to convert from Mgc/p/d  to gc/L
ww7$ww_est_prev = wastewaterEstimate(ww7$wwsevenaveragegcL,Val2getcnst,NA)

YLIM = c(0.1,25)

par(mfrow = c(2, 3),mar=c(5,5,1,1))
#J06000223	Scotland	Na h-Eileanan Siar; Highland; Moray; Orkney Islands; Shetland Islands; Aberdeen City; Aberdeenshire; Argyll and Bute
plot(as.Date(Dateplottime),subnational$J06000223_95higher,pch=19,col="white",xlab="",main="J06000223",ylim=YLIM,log=logchoice,ylab="% positive")
abline(v=vlines,h=hlines,lty=2,col="grey")

lines(as.Date(J06000223$Date),J06000223$wwEst,lwd=0.5,col=wwcol)
#lines(as.Date(J06000223$Date),wastewaterEstimate(J06000223$high))
#lines(as.Date(J06000223$Date),wastewaterEstimate(J06000223$low))

CIplot(Dateplottime,subnational$J06000223_95lower,subnational$J06000223_95higher,cicol,style)
points(Dateplottime,subnational$J06000223_positive,pch=19,cex=2,col=centralcol)



#J06000224	Scotland	Clackmannanshire; Falkirk; Stirling; Angus; Dundee City; Fife; Perth and Kinross
plot(as.Date(Dateplottime),subnational$J06000224_95higher,pch=19,col="white",xlab="",main="J06000224",ylim=YLIM,log=logchoice,ylab="% positive")
abline(v=vlines,h=hlines,lty=2,col="grey")

lines(as.Date(J06000224$Date),J06000224$wwEst,lwd=0.5,col=wwcol)
#lines(as.Date(J06000224$Date),wastewaterEstimate(J06000224$high))
#lines(as.Date(J06000224$Date),wastewaterEstimate(J06000224$low))

CIplot(Dateplottime,subnational$J06000224_95lower,subnational$J06000224_95higher,cicol,style)
points(Dateplottime,subnational$J06000224_positive,pch=19,cex=2,col=centralcol)

#J06000225	Scotland	East Renfrewshire; Inverclyde; Renfrewshire; West Dunbartonshire; East Dunbartonshire; Glasgow City
plot(as.Date(Dateplottime),subnational$J06000225_95higher,pch=19,col="white",xlab="",main="J06000225",ylim=YLIM,log=logchoice,ylab="% positive")
abline(v=vlines,h=hlines,lty=2,col="grey")

lines(as.Date(J06000225$Date),J06000225$wwEst,lwd=0.5,col=wwcol)
#lines(as.Date(J06000225$Date),wastewaterEstimate(J06000225$high))
#lines(as.Date(J06000225$Date),wastewaterEstimate(J06000225$low))

CIplot(Dateplottime,subnational$J06000225_95lower,subnational$J06000225_95higher,cicol,style)
points(Dateplottime,subnational$J06000225_positive,pch=19,cex=2,col=centralcol)

#J06000226	Scotland	East Lothian; Midlothian; City of Edinburgh; West Lothian
plot(as.Date(Dateplottime),subnational$J06000226_95higher,pch=19,col="white",xlab="",main="J06000226",ylim=YLIM,log=logchoice,ylab="% positive")
abline(v=vlines,h=hlines,lty=2,col="grey")

lines(as.Date(J06000226$Date),J06000226$wwEst,lwd=0.5,col=wwcol)
#lines(as.Date(J06000226$Date),wastewaterEstimate(J06000226$high))
#lines(as.Date(J06000226$Date),wastewaterEstimate(J06000226$low))

CIplot(Dateplottime,subnational$J06000226_95lower,subnational$J06000226_95higher,cicol,style)
points(Dateplottime,subnational$J06000226_positive,pch=19,cex=2,col=centralcol)

#J06000227	Scotland	South Lanarkshire; North Lanarkshire
plot(as.Date(Dateplottime),subnational$J06000227_95higher,pch=19,col="white",xlab="",main="J06000227",ylim=YLIM,log=logchoice,ylab="% positive")
abline(v=vlines,h=hlines,lty=2,col="grey")

lines(as.Date(J06000227$Date),J06000227$wwEst,lwd=0.5,col=wwcol)
#lines(as.Date(J06000227$Date),wastewaterEstimate(J06000227$high))
#lines(as.Date(J06000227$Date),wastewaterEstimate(J06000227$low))

CIplot(Dateplottime,subnational$J06000227_95lower,subnational$J06000227_95higher,cicol,style)
points(Dateplottime,subnational$J06000227_positive,pch=19,cex=2,col=centralcol)


#J06000228	Scotland	Dumfries and Galloway; East Ayrshire; North Ayrshire; Scottish Borders; South Ayrshire
plot(as.Date(Dateplottime),subnational$J06000228_95higher,pch=19,col="white",xlab="",main="J06000228",ylim=YLIM,log=logchoice,ylab="% positive")
abline(v=vlines,h=hlines,lty=2,col="grey")
lines(as.Date(J06000228$Date),J06000228$wwEst,lwd=0.5,col=wwcol)
#lines(as.Date(J06000228$Date),wastewaterEstimate(J06000228$high))
#lines(as.Date(J06000228$Date),wastewaterEstimate(J06000228$low))


CIplot(Dateplottime,subnational$J06000228_95lower,subnational$J06000228_95higher,cicol,style)
points(Dateplottime,subnational$J06000228_positive,pch=19,cex=2,col=centralcol)


ylabtext = "Estimated prevalence (%)"

wwlines = 0
cisptcex = 1

file_name="../Figures/Figure_cis_ww_est.pdf"
pdf(file = paste0(file_name), width = 7, height = 4.6)

G = layout(matrix(c(8,1,1,2,8,1,1,3,4,5,6,7), nrow=3,ncol=4,byrow=TRUE))
#layout.show(G)
#par(mar = c(3,4,2,0.5))  #mai = c(1, 0.1, 1, 0.0),
par(mar = c(2.5,5,2.5,0.25))
#national
plot(as.Date(nationalCIS$midtime),nationalCIS$higher,pch=19,col="white",xlab="",ylim=YLIM,log=logchoice,ylab=ylabtext)
title(main="Scotland",line=0.5,adj=1)
rect(xleft = c(Dateplottime[1]-2000,Dateplottime[length(Dateplottime)]), YLIM[1]*0.49, xright=c(Dateplottime[1],Dateplottime[length(Dateplottime)]+2000), YLIM[2]*1.49, col='whitesmoke', border=NA)
abline(v=vlines,h=hlines,lty=2,col="grey")
abline(v=c(Dateplottime[1],Dateplottime[length(Dateplottime)]))

if(wwlines ==1){
lines(as.Date(SCO$Date),SCO$wwEst,lwd=0.5,col=wwcol)
}else{
points(as.Date(SCO$Date),SCO$wwEst,pch=19,cex=0.5,col=wwcol)
}

lines(as.Date(ww7$Date),ww7$ww_est_prev,lwd=1,col=wwcol2)

CIplot(as.Date(nationalCIS$midtime),nationalCIS$lower,nationalCIS$higher,cicol,style)
points(as.Date(nationalCIS$midtime),nationalCIS$avg,pch=19,cex=cisptcex ,col=centralcol)
#legend("bottomleft",c("CIS","SEPA ","PHS"),col=c(centralcol,wwcol,wwcol2),lty=c(1,NA,1),pch=c(19,19,NA),pt.cex = c(cisptcex,0.2,NA),lwd=c(2,NA,2),bty="o",xpd=TRUE,horiz=TRUE,inset=c(0,1))
leg=legend("bottomleft",c("CIS","SEPA ","PHS"),col=c(centralcol,wwcol,wwcol2),lty=c(NA,NA,1),pch=c(19,19,NA),pt.cex = c(cisptcex,0.2,NA),lwd=c(2,NA,2),bg="white",horiz=TRUE,xpd=TRUE,inset= c(0,1),bty="o")
leg=legend("bottomleft",c("","",""),col=c(centralcol,NA,NA),lty=c(NA,NA,NA),pch=c(124,NA,NA),lwd=c(2,NA,NA),bg="white",horiz=TRUE,xpd=TRUE,inset= c(0,1),bty="n")
mtext("b", side = 3, adj = -0.2, line = 0.5, cex = 1.25, font = 2)
box()

#subnational
#J06000223	Scotland	Na h-Eileanan Siar; Highland; Moray; Orkney Islands; Shetland Islands; Aberdeen City; Aberdeenshire; Argyll and Bute
par(mar = c(2.5,4,1,0.5))
plot(as.Date(Dateplottime),subnational$J06000223_95higher,pch=19,col="white",xlab="",ylim=YLIM,log=logchoice,ylab=ylabtext)
title(main="J06000223",adj=1)
abline(v=vlines,h=hlines,lty=2,col="grey")

if(wwlines ==1){
lines(as.Date(J06000223$Date),wastewaterEstimate(J06000223$pwAvg,as.Date(J06000223$Date)),lwd=0.5,col=wwcol)
}else{
points(as.Date(J06000223$Date),wastewaterEstimate(J06000223$pwAvg,as.Date(J06000223$Date)),pch=19,cex=0.5,col=wwcol)
}
#lines(as.Date(J06000223$Date),wastewaterEstimate(J06000223$high))
#lines(as.Date(J06000223$Date),wastewaterEstimate(J06000223$low))

CIplot(Dateplottime,subnational$J06000223_95lower,subnational$J06000223_95higher,cicol,style)
points(Dateplottime,subnational$J06000223_positive,pch=19,cex=cisptcex ,col=centralcol)

mtext("c", side = 3, adj = -0.3, line = -0.05, cex = 1.25, font = 2)



#J06000224	Scotland	Clackmannanshire; Falkirk; Stirling; Angus; Dundee City; Fife; Perth and Kinross
par(mar = c(2.5,4,1,0.5))
plot(as.Date(Dateplottime),subnational$J06000224_95higher,pch=19,col="white",xlab="",ylim=YLIM,log=logchoice,ylab=ylabtext)
abline(v=vlines,h=hlines,lty=2,col="grey")
title(main="J06000224",adj=1)

if(wwlines ==1){
lines(as.Date(J06000224$Date),wastewaterEstimate(J06000224$pwAvg,as.Date(J06000224$Date)),lwd=0.5,col=wwcol)
}else{
points(as.Date(J06000224$Date),wastewaterEstimate(J06000224$pwAvg, as.Date(J06000224$Date)),pch=19,cex=0.5,col=wwcol)
}
#lines(as.Date(J06000224$Date),wastewaterEstimate(J06000224$high))
#lines(as.Date(J06000224$Date),wastewaterEstimate(J06000224$low))

CIplot(Dateplottime,subnational$J06000224_95lower,subnational$J06000224_95higher,cicol,style)
points(Dateplottime,subnational$J06000224_positive,pch=19,cex=cisptcex ,col=centralcol)

mtext("d", side = 3, adj = -0.3, line = 0, cex = 1.25, font = 2)

#J06000225	Scotland	East Renfrewshire; Inverclyde; Renfrewshire; West Dunbartonshire; East Dunbartonshire; Glasgow City
par(mar = c(2.5,4,1,0.5))
plot(as.Date(Dateplottime),subnational$J06000225_95higher,pch=19,col="white",xlab="",ylim=YLIM,log=logchoice,ylab=ylabtext)
abline(v=vlines,h=hlines,lty=2,col="grey")
title(main="J06000225",adj=1)

if(wwlines ==1){
lines(as.Date(J06000225$Date),wastewaterEstimate(J06000225$pwAvg, as.Date(J06000225$Date)),lwd=0.5,col=wwcol)
}else{
points(as.Date(J06000225$Date),wastewaterEstimate(J06000225$pwAvg, as.Date(J06000225$Date)),pch=19,cex=0.5,col=wwcol)
}
#lines(as.Date(J06000225$Date),wastewaterEstimate(J06000225$high))
#lines(as.Date(J06000225$Date),wastewaterEstimate(J06000225$low))

CIplot(Dateplottime,subnational$J06000225_95lower,subnational$J06000225_95higher,cicol,style)
points(Dateplottime,subnational$J06000225_positive,pch=19,cex=cisptcex ,col=centralcol)

mtext("e", side = 3, adj = -0.3, line = 0, cex = 1.25, font = 2)

#J06000226	Scotland	East Lothian; Midlothian; City of Edinburgh; West Lothian
par(mar = c(2.5,4,1,0.5))
plot(as.Date(Dateplottime),subnational$J06000226_95higher,pch=19,col="white",xlab="",ylim=YLIM,log=logchoice,ylab=ylabtext)
abline(v=vlines,h=hlines,lty=2,col="grey")
title(main="J06000226",adj=1)

if(wwlines ==1){
lines(as.Date(J06000226$Date),wastewaterEstimate(J06000226$pwAvg, as.Date(J06000226$Date)),lwd=0.5,col=wwcol)
}else{
points(as.Date(J06000226$Date),wastewaterEstimate(J06000226$pwAvg, as.Date(J06000226$Date)),pch=19,cex=0.5,col=wwcol)
}
#lines(as.Date(J06000226$Date),wastewaterEstimate(J06000226$high))
#lines(as.Date(J06000226$Date),wastewaterEstimate(J06000226$low))

CIplot(Dateplottime,subnational$J06000226_95lower,subnational$J06000226_95higher,cicol,style)
points(Dateplottime,subnational$J06000226_positive,pch=19,cex=cisptcex ,col=centralcol)

mtext("f", side = 3, adj = -0.3, line = 0, cex = 1.25, font = 2)

#J06000227	Scotland	South Lanarkshire; North Lanarkshire
par(mar = c(2.5,4,1,0.5))
plot(as.Date(Dateplottime),subnational$J06000227_95higher,pch=19,col="white",xlab="",ylim=YLIM,log=logchoice,ylab=ylabtext)
abline(v=vlines,h=hlines,lty=2,col="grey")
title(main="J06000227",adj=1)

if(wwlines ==1){
lines(as.Date(J06000227$Date),wastewaterEstimate(J06000227$pwAvg, as.Date(J06000227$Date)),lwd=0.5,col=wwcol)
}else{
points(as.Date(J06000227$Date),wastewaterEstimate(J06000227$pwAvg, as.Date(J06000227$Date)),pch=19,cex=0.5,col=wwcol)
}
#lines(as.Date(J06000227$Date),wastewaterEstimate(J06000227$high))
#lines(as.Date(J06000227$Date),wastewaterEstimate(J06000227$low))

CIplot(Dateplottime,subnational$J06000227_95lower,subnational$J06000227_95higher,cicol,style)
points(Dateplottime,subnational$J06000227_positive,pch=19,cex=cisptcex,col=centralcol)

mtext("g", side = 3, adj = -0.3, line = 0, cex = 1.25, font = 2)

#J06000228	Scotland	Dumfries and Galloway; East Ayrshire; North Ayrshire; Scottish Borders; South Ayrshire
par(mar = c(2.5,4,1,0.5))
plot(as.Date(Dateplottime),subnational$J06000228_95higher,pch=19,col="white",xlab="",ylim=YLIM,log=logchoice,ylab=ylabtext)
abline(v=vlines,h=hlines,lty=2,col="grey")
title(main="J06000228",adj=1)

if(wwlines ==1){
lines(as.Date(J06000228$Date),wastewaterEstimate(J06000228$pwAvg, as.Date(J06000228$Date)),lwd=0.5,col=wwcol)
}else{
points(as.Date(J06000228$Date),wastewaterEstimate(J06000228$pwAvg, as.Date(J06000228$Date)),pch=19,cex=0.5,col=wwcol)
}
#lines(as.Date(J06000228$Date),wastewaterEstimate(J06000228$high))
#lines(as.Date(J06000228$Date),wastewaterEstimate(J06000228$low))


CIplot(Dateplottime,subnational$J06000228_95lower,subnational$J06000228_95higher,cicol,style)
points(Dateplottime,subnational$J06000228_positive,pch=19,cex=cisptcex ,col=centralcol)

mtext("h", side = 3, adj = -0.3, line = 0, cex = 1.25, font = 2)

############ map ############
#SCOTLAND MAP of CIS regions

checkinggeom = file.exists("../Data/scotland_cis_regions.geojson")
if (checkinggeom==FALSE){
tempdest = tempfile(fileext=".zip")
download.file("https://github.com/pouwelskb/shapefiles/raw/main/Covid_Infection_Survey__December_2020__UK_BUC-shp%20(3).zip", 
              destfile = tempdest , mode='wb')
			  
tempfolder = tempdir()
unzip(tempdest, exdir = tempfolder)		  
	
mysf = read_sf(paste0(tempfolder,"/Covid_Infection_Survey__December_2020__UK_BUC.shp"))
SCOmap =  mysf[123:128,c(2,5)]
colnames(SCOmap) = c("CISregion","geometry")
st_write(SCOmap , "../Data/scotland_cis_regions.geojson", driver = "GeoJSON")

unlink(tempdest)
unlink(tempfolder)
}

#load in ww sampling locations:
wwsites = read.csv("https://github.com/BioRDM/COVID-Wastewater-Scotland/raw/refs/heads/main/data/sampling_sites.csv")

wwpoints = st_as_sf(wwsites, coords = c("Longitude_dd","Latitude_dd"), crs = 4326)

#plotting
scomap = read_sf("../Data/scotland_cis_regions.geojson")

#find which sites are in which regions
wwpoints = st_transform(wwpoints, 27700) #assign to same projection CRS
points_with_regions <- st_join(wwpoints, scomap, join = st_nearest_feature) #strict intersect has some NA values, visually these are likely coastal.
#162 features, but only 122 unique geometries - matching number of sites in data.

#file_name="../Figures/Scotland_ww_CISregions.pdf"
#pdf(file = paste0(file_name), width = 6, height = 6)
bbox <- st_bbox(scomap)

p = ggplot(scomap) + geom_sf(mapping = aes(fill = CISregion), color = NA,alpha=0.5) +
geom_sf(data = wwpoints, color="black", size = 0.25, alpha = 1) +
 coord_sf(
    xlim = c(bbox["xmin"], bbox["xmax"]),
    ylim = c(bbox["ymin"], bbox["ymax"]),
	expand=FALSE
  ) +
theme_minimal() +
theme(legend.position = "inside",
  legend.position.inside = c(0.45, -0.22),
  legend.key.size=unit(8, "pt"), 
  legend.title = element_text(size = 8),
  legend.text = element_text(size=8)) +
theme(plot.margin = margin(t = 0, r = 1, b = 30, l = 1, unit = "pt")) +
 labs(fill = "CIS region") + 
guides(fill = guide_legend(ncol = 2))#theme(legend.position = "none")

library(gridBase)

plot.new() # Advance to the next subplot slot
vps <- baseViewports()
pushViewport(vps$figure)
print(p, vp = viewport(width = 1, height = 1))
popViewport()
mtext("a", side = 3, adj = -0.2, line = -1, cex = 1.25, font = 2)

#dev.off()

#store ww sites linked to CIS regions
write.csv(st_drop_geometry(points_with_regions[,c(2,6)]), file= "../Data/site_CISregion.csv", row.names = FALSE)
############ map ############

dev.off()
