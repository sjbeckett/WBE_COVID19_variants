
#packages
packages_used = c("data.table","DescTools","dplyr","ggplot2","grid","gridBase","gridExtra","jsonlite","lattice","lubridate","purrr","readxl","sf","viridis")

#install packages
#install.packages(packages_used)  #run this line if you don't have these packages installed.

#load packages
for(aa in packages_used){
	library(aa, character.only = TRUE)
}


#load up code
source("read_in_datasets.R")
source("ccf_code.R")
#source("data_smooth_window.R")
source("wwcis_regression_wVarcuts.R")

#additional useful functions

flowrate <- function(Pop,Date){
#population normalized flow rate, using coefficients inferred via linear model analysis in Eq. 1 of the manuscript.
#inputs: Pop, population size;  Date, day of year
#output: flow, the flow rate per population size [L per person per day]
x = 2.891007
y = 0.9637685
z = 0.1179419
if (sum(is.na(Date))==1){
	flow = 630 #average population normalized flow rate in Scorza et al. 2022 dataset.
}else{
	DoY = yday(Date) #converts date to day of year.
	flow = 10^(x+y*log10(Pop)+z*cos(2*pi*DoY/365))
	flow = flow/Pop
}
return(flow)
}


wastewaterEstimate <- function(val,pop=NA,obj=NA){
	Q = flowrate(pop,obj)
	A = 128
	B = 4.48E7
	C = 0.492
	return (100*val * Q /( A*B*C) )
}


mm_to_inches<-function(mm){
	return(mm/25.4)
}