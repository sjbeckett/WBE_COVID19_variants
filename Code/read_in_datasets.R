### READ IN DATASETS
load_Testing <- function(){
	testing = read.csv("../Data/trend_hb_20231004.csv")
	# names(testing)
 # [1] "Date"                          "HB"                           
 # [3] "HBName"                        "DailyPositive"                
 # [5] "CumulativePositive"            "DailyPositivePCROnly"         
 # [7] "CumulativePositivePCROnly"     "DailyPositiveLFDOnly"         
 # [9] "CumulativePositiveLFDOnly"     "DailyPositivePCRAndLFD"       
# [11] "CumulativePositivePCRAndLFD"   "DailyDeaths"                  
# [13] "DailyDeathsQF"                 "CumulativeDeaths"             
# [15] "CumulativeDeathsQF"            "CrudeRateDeaths"              
# [17] "CrudeRateDeathsQF"             "PositiveTests"                
# [19] "PositiveTestsLFDOnly"          "HospitalAdmissions"           
# [21] "HospitalAdmissionsQF"          "ICUAdmissions"                
# [23] "ICUAdmissionsQF"               "PositivePillar1"              
# [25] "PositivePillar2"               "FirstInfections"              
# [27] "FirstInfectionsCumulative"     "Reinfections"                 
# [29] "ReinfectionsCumulative"        "PercentReinfections"          
# [31] "PercentReinfectionsCumulative" "TotalTests"                   
# [33] "TotalPillar1"                  "TotalPillar2"                 
# [35] "TotalLFD"                      "HospitalOccupancy"            
# [37] "ICUOccupancy28daysless"        "ICUOccupancy28daysmore"    
	A = testing[c("Date","HB","HBName","PositiveTests","TotalTests","HospitalAdmissions","DailyDeaths","PositivePillar1","PositivePillar2","PositiveTestsLFDOnly")]
	A$Date  = as.Date(as.character(testing$Date),format="%Y%m%d")
	A$test_positivity = A$PositiveTests/A$TotalTests * 100
	return( A )	
}


load_HospAdmissions <- function(){
	hospadmissions = read.csv("../Data/daily_covid_admissions_20231004.csv")
	hop = hospadmissions[c("Date", "NumberAdmitted")]
	hop = hop[-c(1264:1270),]  # remove partially recorded data
	
	hop$Date = as.Date(as.character(hop$Date),format="%Y%m%d")
	return( hop )	
}


load_ww_averaged <- function(){
	ww7 = read.csv("../Data/Seven day average of wastewater sample.csv")
	ww7$Date = as.Date(as.character(ww7$Date),format="%Y%m%d")
	return( ww7 )
}

load_ww_full <- function(){
	AA = read.csv("../Data/RNAMonitoring_Public_23May2025.csv", skipNul=TRUE, sep="\t", header=TRUE, check.names = FALSE)
	names(AA) = c("HealthArea","SiteName","Date","PopulationBand","Population","Result","N1genecopiesperL","DaysSinceSampled")
	AA$Date = as.character(as.Date(AA$Date,format="%m/%d/%Y"))
	AA$Population[which(AA$Population=="(Empty)")] = NA
	AA$Population = as.double(AA$Population)	
	#additional population data to replace NA; as mid 2021 estimates (citypopulation.de from General Records of Scotland)
	AA$Population[which(AA$SiteName=="Dunoon")] = 7710
	AA$Population[which(AA$SiteName=="Oban")] = 8060
	AA$Population[which(AA$SiteName=="Haddington")] = 10500
	AA$Population[which(AA$SiteName=="Jedburgh")] = 3920
	
	A <- AA[c("Date","HealthArea","SiteName","Population","N1genecopiesperL")]
	
	return( A )
}


CombiningWWmeasurements <- function(AA, CISregion){
	if(is.na(CISregion)){#if NA do all Scotland.
			Subset = AA
	}else{
		VALID = c("J06000223","J06000224","J06000225","J06000226","J06000227","J06000228")
		if(!(CISregion %in% VALID)){
			stop("This is not a valid region, choose from NA (all Scotland), or J06000223, J06000224, J06000225, J06000226, J06000227, J06000228")
		}
		#load file to connect sites and CISregions
		cislists = read.csv("../Data/site_CISregion.csv")
		cisindex = which(cislists$CISregion == CISregion)
		#connect these to full dataset
		subindex = which(AA$SiteName %in% cislists$Site[cisindex])
		Subset = AA[subindex,]
	}
	
	Sites = unique(Subset$SiteName)
	Pop =c()
	
	#for date, add up pop weighted gene copies!
	
	uniqueD = unique(Subset$Date)
	uniqueD = sort(uniqueD)
	pops=c()
	pwAvg=c()
	pwVar=c()
	wwEst = c()
	wwEst2 = c()
	
	A = 128
	B = 4.48E7
	C = 0.492

	for(aa in 1:length(uniqueD)){
		subsubset = Subset[which(Subset$Date == uniqueD[aa]),]
		pops[aa] = sum(subsubset$Population)
		wt = subsubset$Population/pops[aa]
		pwAvg[aa] = sum(wt*subsubset$N1genecopiesperL) #pop weighted average
		pwVar[aa] = sum(wt*(subsubset$N1genecopiesperL/subsubset$Population - pwAvg[aa])^2) #pop weighted sample variance  or: pwVar[aa] = sum(wt*(subsubset$N1genecopiesperL - pwAvg[aa])^2)/nrow()
	
		wwEst[aa] = 100*((sum(wt*flowrate(subsubset$Population,uniqueD[aa])*subsubset$N1genecopiesperL))/(A*B*C))
	}

	difference = 1.96*sqrt(pwVar/pops)
	high = pwAvg + difference
	low = pwAvg - difference
	
	JJ = data.frame(Date = uniqueD, Population = pops, pwAvg = pwAvg, pwVar = pwVar,high=high,low=low,wwEst = wwEst)
	return(JJ)
}

loadCIS <- function(){
	#ONS Covid-19 infection survey
	A <- read_excel("../Data/20230324covidinfectionsurveyheadlinedataset.xlsx",sheet = "1j",.name_repair = "unique_quiet")
	#ONS Winter Covid-19 infection survey
	B <- read_excel("../Data/wintercovid19infectionsurvey2023111620240306.xlsx",sheet="2g",.name_repair = "unique_quiet")
	
	#colnames  in A[4,]
	CISa = data.frame(A[5:dim(A)[1],])
	colnames(CISa) = c("Time.period","avg","lower","upper")
	#colnames  in B[7,]
	CISw = data.frame(B[8:dim(B)[1],])
	colnames(CISw) = c("Time.period","region","avg","lower","upper")
	CISw = CISw[which(CISw$region=="Scotland"),]
	
	D1=c()
	D2=c()
	midDates = c()
	for(aa in 1:(dim(CISa)[1])){
		D1[aa] = as.character(as.Date((strsplit(CISa$Time.period[aa]," to "))[[1]][1],format="%d %B %Y")) #start times
		D2[aa] = as.character(as.Date((strsplit(CISa$Time.period[aa]," to "))[[1]][2],format="%d %B %Y")) #end times
		midDates[aa] = as.character(mean(c(as.Date(D1[aa]),as.Date(D2[aa])))) #mid times
	}
	
	D1w=c()
	D2w=c()
	midDatesw = c()
	for(aa in 1:(dim(CISw)[1])){
		D1w[aa] = as.character(as.Date((strsplit(CISw$Time.period[aa]," to "))[[1]][1],format="%d %B %Y")) #start times
		D2w[aa] = as.character(as.Date((strsplit(CISw$Time.period[aa]," to "))[[1]][2],format="%d %B %Y")) #end times
		midDatesw[aa] = as.character(mean(c(as.Date(D1w[aa]),as.Date(D2w[aa])))) #mid times
	}

	combinedCIS = data.frame(starttime = cbind(c(D1, D1w)) ,endtime = cbind(c(D2,D2w)), midtime = cbind(c(midDates, midDatesw)),
	avg = as.numeric(cbind(c(CISa$avg,CISw$avg))),
	lower = as.numeric(cbind(c(CISa$lower,CISw$lower))),
	higher = as.numeric(cbind(c(CISa$upper,CISw$upper)))
	)
	
	return(combinedCIS)

}



load_covariants <- function(){

#read in data
#WORLD_COVAR = jsonlite::fromJSON("https://github.com/hodcroftlab/covariants/raw/master/web/data/perCountryData.json")# old link
#WORLD_COVAR = jsonlite::fromJSON("https://github.com/hodcroftlab/covariants/raw/master/web/public/data/perCountryData.json")# updated 30 May 2025
WORLD_COVAR =jsonlite::fromJSON("../Data/perCountryData_30May2025.json") #offline version

places=WORLD_COVAR$regions$distributions[[1]]
#want to normalize by total_sequences, as there are unknown categorizations (especially in early pandemic)

#zoom to UK
index = which(places$country=="United Kingdom")
UK = places$distribution[[index]]
cc = UK$cluster_counts
CC = rowSums(cc)
ZEROind = which(CC==0) #remove entries with no genome surveillance
cc = cc[-ZEROind,]
normcc = matrix(0,dim(cc)[1],dim(cc)[2])
for(aa in 1:dim(cc)[1]){
	normcc[aa,] = as.double(cc[aa,])/UK$total_sequences[-ZEROind][aa]
}
rownames(normcc) = UK$week[-ZEROind]
colnames(normcc) = colnames(cc)
levelplot(normcc,scales=list(x=list(rot=90)),xlab="",ylab="",main="UK") #

#subset to focus timeline
#wastewater and CIS go through Spring 2024
afterwards = which(rownames(normcc)>"2024-04-08")

updated = normcc[-afterwards,]
ucolsumindex = which(1/apply(updated,2,max)>1000) #identify those variants with a maximum frequency at any time being less than 1/1000.

#update to trim variant list
newupdate = updated[,-ucolsumindex]


##look at cutoffs:
#dates associated with 25, 50, 75% cutoffs
Var25prop = newupdate>(1/4)
Var50prop = newupdate>(1/2)
Var75prop = newupdate>(3/4)
datesasnames = rownames(newupdate)

#capture start and end dates for variants, and wrap everything in OBJ.
OBJ = c()
OBJ$covariants  = newupdate
OBJ$covariants25  = Var25prop
OBJ$covariants50  = Var50prop
OBJ$covariants75  = Var75prop

inding = 1
inding2 = 1
inding3 = 1
for(aa in 1:dim(newupdate)[2]){
	indexing = which(Var25prop[,aa]==TRUE)
	if(length(indexing)>0){
		OBJ$name25[inding] = colnames(newupdate)[aa]
		RANGE = range(as.Date(datesasnames[indexing]))
		OBJ$cut25start[inding] = as.Date(RANGE[1])
		OBJ$cut25end[inding] = as.Date(RANGE[2])
		inding = inding+1
	}
	indexing2 = which(Var50prop[,aa]==TRUE)
	if(length(indexing2)>0){
		OBJ$name50[inding2] = colnames(newupdate)[aa]
		RANGE = range(as.Date(datesasnames[indexing2]))
		OBJ$cut50start[inding2] = as.Date(RANGE[1])
		OBJ$cut50end[inding2] = as.Date(RANGE[2])
		inding2 = inding2+1
	}
	indexing3 = which(Var75prop[,aa]==TRUE)
	if(length(indexing3)>0){
		OBJ$name75[inding3] = colnames(newupdate)[aa]
		RANGE = range(as.Date(datesasnames[indexing3]))
		OBJ$cut75start[inding3] = as.Date(RANGE[1])
		OBJ$cut75end[inding3] = as.Date(RANGE[2])
		inding3 = inding3+1
	}
}


return(OBJ)
}


