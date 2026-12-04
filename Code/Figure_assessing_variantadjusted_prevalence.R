#Figure_assessing_variantadjusted_prevalence.R

alphause = 150
wwcol= rgb(205,133,63,maxColorValue=255,alpha=alphause)#sepa
wwcol2 = rgb(139,35,35,maxColorValue=255,alpha=alphause)#phs
phscol = wwcol2
sepacol = wwcol

#1. subselect timeseries at times where a variant regression coefficient was computed
#using the 50% cutoff defn.
starttimes = covar$cut50start
endtimes = covar$cut50end
phsSlope_dropna = na.omit(PHS_table$Var50_slope)
sepaSlope_dropna = na.omit(SEPA_table$Var50_slope)
#add variable to check if have a variant slope and should evaluate.
SCO_join$include = 0
SCO_join2$include = 0
#slope adjusted prevalence estimate
SCO_join$WWadj = 0
SCO_join2$WWadj = 0
for(aa in 1:length(starttimes)){
A1 = which(SCO_join$Date == as.Date(starttimes[aa])) #phs
A2 = which(SCO_join$Date == as.Date(endtimes[aa]))
B1 = which(SCO_join2$Date == as.Date(starttimes[aa])) #sepa
B2 = which(SCO_join2$Date == as.Date(endtimes[aa]))
#if var appears prior to timeseries
if(length(A1)==0){ 
A1 = 1
}
if(length(B1)==0){
B1=1
}
#if var ends after timeseries
if(length(A2)==0){ 
A2 = length(SCO_join$Date)
}
if(length(B2)==0){
B2 = length(SCO_join2$Date)
}

SCO_join$include[A1:A2] = 1
SCO_join2$include[B1:B2] = 1

SCO_join$WWadj[A1:A2] = SCO_join$WW[A1:A2]*phsSlope_dropna[aa]
SCO_join2$WWadj[B1:B2] = SCO_join2$WW[B1:B2]*sepaSlope_dropna[aa]

}
indexSJ = which(SCO_join$include==1)
indexSJ2 = which(SCO_join2$include==1)

ssresidualPHS = sum(((SCO_join$WW - SCO_join$CIS)^2)[indexSJ])
ssresidualPHSadj = sum(((SCO_join$WWadj - SCO_join$CIS)^2)[indexSJ])

ssresidualSEPA = sum(((SCO_join2$WW - SCO_join2$CIS)^2)[indexSJ2])
ssresidualSEPAadj = sum(((SCO_join2$WWadj - SCO_join2$CIS)^2)[indexSJ2])

#concordance correlation coefficient analysis
#phs
ccc1u = CCC(SCO_join$CIS[indexSJ],SCO_join$WW[indexSJ])
ccc1a = CCC(SCO_join$CIS[indexSJ],SCO_join$WWadj[indexSJ])
#sepa
ccc2u = CCC(SCO_join2$CIS[indexSJ2],SCO_join2$WW[indexSJ2])
ccc2a = CCC(SCO_join2$CIS[indexSJ2],SCO_join2$WWadj[indexSJ2])

print(paste0(" at the 50% viral variant cutoff level. Assessing agreement we find that the",
 " concordance correlation coefficient between CIS and PHS-derived prevalence estimates increases from r_c =",round(ccc1u$rho.c[1],2),
 " (",round(ccc1u$rho.c[2],2),",", round(ccc1u$rho.c[3],2),") without adjustments to r_c=",round(ccc1a$rho.c[1],2),
 " (",round(ccc1a$rho.c[2],2),",", round(ccc1a$rho.c[3],2),") when incorporating variant-specific regression coefficients."))
 
print(paste0("Between CIS and unadjusted SEPA-derived prevalence estimates we find r_c =",round(ccc2u$rho.c[1],2),
 " (",round(ccc2u$rho.c[2],2),",", round(ccc2u$rho.c[3],2),"), which increases to r_c=",round(ccc2a$rho.c[1],2),
 " (",round(ccc2a$rho.c[2],2),",", round(ccc2a$rho.c[3],2),") when incorporating variant-specific regression coefficients."))

ABLINECOL= "black"

options(scipen = 999)
file_name="../Figures/Figure_variant_eval.pdf"
pdf(file = paste0(file_name), width = mm_to_inches(180), height = 4)
par(mar=c(4,5,1.1,0.5),oma=c(0,0,0,0),mfrow=c(1,2))
XLIM=c(0.1,12)
YLIM=c(0.003,30)
#unadjusted
plot(SCO_join2$CIS[indexSJ2],SCO_join2$WW[indexSJ2],xlab="CIS (%)",ylab=expression(paste(hat(I)[agg],"   (%)")),log="xy",col=NA,xlim=XLIM,ylim=YLIM) #phs
title(main="Unadjusted")

points(SCO_join$CIS[indexSJ],SCO_join$WW[indexSJ],pch=4,col=phscol) #phs
points(SCO_join2$CIS[indexSJ2],SCO_join2$WW[indexSJ2],pch=1,col=sepacol) #sepa
abline(0,1,lty=2,col=ABLINECOL,lwd=2) #y = x
 DIFF = 0.25
 abline(DIFF,1,lty=2,col=ABLINECOL,lwd=2) #y = x+DIFF
 abline(-DIFF,1,lty=2,col=ABLINECOL,lwd=2) #y = x-DIFF

#legend("bottomright",c(paste0("PHS,    RSS=",round(ssresidualPHS)),paste0("SEPA,  rho_c=",round(ssresidualSEPA))),pch=c(4,1),col=c(phscol,sepacol),cex=0.8)
legend("bottomright",legend=as.expression(list(
bquote("PHS,   " * r[c] == .(round(ccc1u$rho.c[[1]],2))),
bquote("SEPA,  " * r[c] == .(round(ccc2u$rho.c[[1]],2)))
)),pch=c(4,1),col=c(phscol,sepacol),cex=0.8)

mtext("a", side = 3, adj = -0.25, line = -1, cex = 1.5, font = 2)

#adjusted
plot(SCO_join2$CIS[indexSJ2],SCO_join2$WWadj[indexSJ2],xlab="CIS (%)",ylab=expression(paste(m*hat(I)[agg],"   (%)")),log="xy",col=NA,xlim=XLIM,ylim=YLIM)
title(main="Variant adjusted")
#abline(0,1,lty=2,col="lightgrey",lwd=2)
# abline(DIFF,1) #y = x+DIFF
# abline(-DIFF,1) #y = x-DIFF
points(SCO_join$CIS[indexSJ],SCO_join$WWadj[indexSJ],pch=4,col=phscol) #phs
points(SCO_join2$CIS[indexSJ2],SCO_join2$WWadj[indexSJ2],pch=1,col=sepacol) #sepa
abline(0,1,lty=2,col=ABLINECOL,lwd=2) #y = x
 DIFF = 0.25
 abline(DIFF,1,lty=2,col=ABLINECOL,lwd=2) #y = x+DIFF
 abline(-DIFF,1,lty=2,col=ABLINECOL,lwd=2) #y = x-DIFF

#legend("bottomright",c(paste0("PHS,    RSS=",round(ssresidualPHSadj)),paste0("SEPA,  RSS=",round(ssresidualSEPAadj))),pch=c(4,1),col=c(phscol,sepacol),cex=0.8)
legend("bottomright",legend=as.expression(list(
bquote("PHS,   " * r[c] == .(round(ccc1a$rho.c[[1]],2))),
bquote("SEPA,  " * r[c] == .(round(ccc2a$rho.c[[1]],2)))
)),pch=c(4,1),col=c(phscol,sepacol),cex=0.8)


mtext("b", side = 3, adj = -0.25, line = -1, cex = 1.5, font = 2)
dev.off()
options(scipen=0)


#summary figure
diff1 = abs(SCO_join2$CIS[indexSJ2]-SCO_join2$WW[indexSJ2])
diff2 = abs(SCO_join2$CIS[indexSJ2]-SCO_join2$WWadj[indexSJ2])
diff1p = abs(SCO_join$CIS[indexSJ]-SCO_join$WW[indexSJ])
diff2p = abs(SCO_join$CIS[indexSJ]-SCO_join$WWadj[indexSJ])
x = 10^(seq(-3,1,length.out = 1000))
Jam1= c()
Jam2= c()
Jam1p= c()
Jam2p= c()
for(aa in 1:length(x)){
Jam1[aa] = sum(diff1<x[aa])/length(diff1)
Jam2[aa] = sum(diff2<x[aa])/length(diff2)
Jam1p[aa] = sum(diff1p<x[aa])/length(diff1p)
Jam2p[aa] = sum(diff2p<x[aa])/length(diff2p)
}

file_name="../Figures/Figure_variant_eval_summary.pdf"
pdf(file = paste0(file_name), width = 6, height = 6)
#summary
options(scipen=999)
plot(x,Jam1,type="l",xlab="absolute difference from CIS (%)",lty=2,col=sepacol,lwd=3,ylab="proportion of data",log="x")
lines(x,Jam2,col=sepacol,lwd=3)
lines(x,Jam1p,col=phscol,lty=2,lwd=3)
lines(x,Jam2p,col=phscol,lwd=3)
legend("topleft",c("Unadjusted","PHS","SEPA","Variant adjusted","PHS","SEPA"),col=c(NA,phscol,sepacol,NA,phscol,sepacol),lwd=3,lty=c(NA,2,2,NA,1,1),text.font=c(2,1,1,2,1,1),ncol=2,text.width = 0.8,bty="n")
dev.off()
options(scipen=0)

