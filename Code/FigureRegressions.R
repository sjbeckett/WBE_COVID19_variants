
#plotting
phscol="darkred"
sepacol="darkmagenta"
subnatcol="plum"

natpch = 15
subnatpch = 20

var_labs = PHS_table$Variant
phs_x_points = 1:10-0.25-0.1
sepa_x_points = 1:10-0.15-0.1
sb_x_points1 = 2:9-0.05-0.1
sb_x_points2 = 2:9+0.05-0.1
sb_x_points3 = 2:9+0.15-0.1
sb_x_points4 = 2:9+0.25-0.1
sb_x_points5 = 2:9+0.35-0.1
sb_x_points6 = 2:9+0.45-0.1


##### 25% cutoff
file_name = "../Figures/Regression_slopes_25cut"
pdf(file = paste0(file_name,".pdf"), width = 12, height = 6)

par(mar = c(6, 4, 4, 2) + 0.1)
plot(phs_x_points,PHS_table$Var25_slope,pch=natpch,ylim=c(0,4),xlim=c(0.5,10.5),xaxs="i",col=NA,ylab="Regression coefficient (CIS ~ a*WW)",xaxt="n",xlab="")
axis(1,labels=var_labs,at= 1:10,las=2,cex.axis=0.8)
abline(h=1,lty=1,col="darkgrey",lwd=2)
abline(v=1.5:9.5,lty=2,col="darkgrey")

for(aa in 1:length(phs_x_points)){
lines(c(phs_x_points[aa],phs_x_points[aa]),c(PHS_table$Var25_ci_low[aa],PHS_table$Var25_ci_high[aa]),col=phscol)
}
points(phs_x_points,PHS_table$Var25_slope,pch=natpch,col=phscol)

for(aa in 1:length(sepa_x_points)){
lines(c(sepa_x_points[aa],sepa_x_points[aa]),c(SEPA_table$Var25_ci_low[aa],SEPA_table$Var25_ci_high[aa]),col=sepacol)
}
points(sepa_x_points,SEPA_table$Var25_slope,pch=natpch,col=sepacol)

for(aa in 1:length(sb_x_points1)){
lines(c(sb_x_points1[aa],sb_x_points1[aa]),c(SEPA_table_223$Var25_ci_low[aa],SEPA_table_223$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points1,SEPA_table_223$Var25_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points2)){
lines(c(sb_x_points2[aa],sb_x_points2[aa]),c(SEPA_table_224$Var25_ci_low[aa],SEPA_table_224$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points2,SEPA_table_224$Var25_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points3)){
lines(c(sb_x_points3[aa],sb_x_points3[aa]),c(SEPA_table_225$Var25_ci_low[aa],SEPA_table_225$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points3,SEPA_table_225$Var25_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points4)){
lines(c(sb_x_points4[aa],sb_x_points4[aa]),c(SEPA_table_226$Var25_ci_low[aa],SEPA_table_226$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points4,SEPA_table_226$Var25_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points5)){
lines(c(sb_x_points5[aa],sb_x_points5[aa]),c(SEPA_table_227$Var25_ci_low[aa],SEPA_table_227$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points5,SEPA_table_227$Var25_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points6)){
lines(c(sb_x_points6[aa],sb_x_points6[aa]),c(SEPA_table_228$Var25_ci_low[aa],SEPA_table_228$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points6,SEPA_table_228$Var25_slope,pch=subnatpch,col=subnatcol)
legend("topleft",c("PHS","SEPA","subnational SEPA"),pch=c(natpch,natpch,subnatpch),bg="white",col=c(phscol,sepacol,subnatcol))
dev.off()

####### 50% cutoff

file_name = "../Figures/Regression_slopes_50cut"
pdf(file = paste0(file_name,".pdf"), width = 12, height = 6)
par(mar = c(6, 4, 4, 2) + 0.1)
plot(phs_x_points,PHS_table$Var50_slope,pch=natpch,ylim=c(0,4),xlim=c(0.5,10.5),xaxs="i",col=NA,ylab="Regression coefficient (CIS ~ a*WW)",xaxt="n",xlab="")
axis(1,labels=var_labs,at= 1:10,las=2,cex.axis=0.8)
abline(h=1,lty=1,col="darkgrey",lwd=2)
abline(v=1.5:9.5,lty=2,col="darkgrey")

for(aa in 1:length(phs_x_points)){
lines(c(phs_x_points[aa],phs_x_points[aa]),c(PHS_table$Var50_ci_low[aa],PHS_table$Var50_ci_high[aa]),col=phscol)
}
points(phs_x_points,PHS_table$Var50_slope,pch=natpch,col=phscol)

for(aa in 1:length(sepa_x_points)){
lines(c(sepa_x_points[aa],sepa_x_points[aa]),c(SEPA_table$Var50_ci_low[aa],SEPA_table$Var50_ci_high[aa]),col=sepacol)
}
points(sepa_x_points,SEPA_table$Var50_slope,pch=natpch,col=sepacol)

for(aa in 1:length(sb_x_points1)){
lines(c(sb_x_points1[aa],sb_x_points1[aa]),c(SEPA_table_223$Var50_ci_low[aa],SEPA_table_223$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points1,SEPA_table_223$Var50_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points2)){
lines(c(sb_x_points2[aa],sb_x_points2[aa]),c(SEPA_table_224$Var50_ci_low[aa],SEPA_table_224$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points2,SEPA_table_224$Var50_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points3)){
lines(c(sb_x_points3[aa],sb_x_points3[aa]),c(SEPA_table_225$Var50_ci_low[aa],SEPA_table_225$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points3,SEPA_table_225$Var50_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points4)){
lines(c(sb_x_points4[aa],sb_x_points4[aa]),c(SEPA_table_226$Var50_ci_low[aa],SEPA_table_226$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points4,SEPA_table_226$Var50_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points5)){
lines(c(sb_x_points5[aa],sb_x_points5[aa]),c(SEPA_table_227$Var50_ci_low[aa],SEPA_table_227$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points5,SEPA_table_227$Var50_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points6)){
lines(c(sb_x_points6[aa],sb_x_points6[aa]),c(SEPA_table_228$Var50_ci_low[aa],SEPA_table_228$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points6,SEPA_table_228$Var50_slope,pch=subnatpch,col=subnatcol)
legend("topleft",c("PHS","SEPA","subnational SEPA"),pch=c(natpch,natpch,subnatpch),bg="white",col=c(phscol,sepacol,subnatcol))
dev.off()

########## 75% cutoff

file_name = "../Figures/Regression_slopes_75cut"
pdf(file = paste0(file_name,".pdf"), width = 12, height = 6)
par(mar = c(6, 4, 4, 2) + 0.1)
plot(phs_x_points,PHS_table$Var75_slope,pch=natpch,ylim=c(0,4),xlim=c(0.5,10.5),xaxs="i",col=NA,ylab="Regression coefficient (CIS ~ a*WW)",xaxt="n",xlab="")
axis(1,labels=var_labs,at= 1:10,las=2,cex.axis=0.8)
abline(h=1,lty=1,col="darkgrey",lwd=2)
abline(v=1.5:9.5,lty=2,col="darkgrey")

for(aa in 1:length(phs_x_points)){
lines(c(phs_x_points[aa],phs_x_points[aa]),c(PHS_table$Var75_ci_low[aa],PHS_table$Var75_ci_high[aa]),col=phscol)
}
points(phs_x_points,PHS_table$Var75_slope,pch=natpch,col=phscol)

for(aa in 1:length(sepa_x_points)){
lines(c(sepa_x_points[aa],sepa_x_points[aa]),c(SEPA_table$Var75_ci_low[aa],SEPA_table$Var75_ci_high[aa]),col=sepacol)
}
points(sepa_x_points,SEPA_table$Var75_slope,pch=natpch,col=sepacol)

for(aa in 1:length(sb_x_points1)){
lines(c(sb_x_points1[aa],sb_x_points1[aa]),c(SEPA_table_223$Var75_ci_low[aa],SEPA_table_223$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points1,SEPA_table_223$Var75_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points2)){
lines(c(sb_x_points2[aa],sb_x_points2[aa]),c(SEPA_table_224$Var75_ci_low[aa],SEPA_table_224$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points2,SEPA_table_224$Var75_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points3)){
lines(c(sb_x_points3[aa],sb_x_points3[aa]),c(SEPA_table_225$Var75_ci_low[aa],SEPA_table_225$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points3,SEPA_table_225$Var75_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points4)){
lines(c(sb_x_points4[aa],sb_x_points4[aa]),c(SEPA_table_226$Var75_ci_low[aa],SEPA_table_226$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points4,SEPA_table_226$Var75_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points5)){
lines(c(sb_x_points5[aa],sb_x_points5[aa]),c(SEPA_table_227$Var75_ci_low[aa],SEPA_table_227$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points5,SEPA_table_227$Var75_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points6)){
lines(c(sb_x_points6[aa],sb_x_points6[aa]),c(SEPA_table_228$Var75_ci_low[aa],SEPA_table_228$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points6,SEPA_table_228$Var75_slope,pch=subnatpch,col=subnatcol)

legend("topleft",c("PHS","SEPA","subnational SEPA"),pch=c(natpch,natpch,subnatpch),bg="white",col=c(phscol,sepacol,subnatcol))

dev.off()





####### combining into one figure


file_name = "../Figures/Regression_slopes_combined"
pdf(file = paste0(file_name,".pdf"), width = 8, height = 8)
par(mfrow = c(3, 1), mar = c(0.5, 5, 0.5, 2), oma = c(8, 0, 2, 1))


#text position for n
nypos = -0.25
ntextcex = 0.8	
plotntext = 1 #plot the n values? 1 = yes, otherwise no
YLIM=c(-0.2,2.5)
# Top plot: no x-axis

plot(phs_x_points,PHS_table$Var75_slope,pch=natpch,ylim=YLIM,xlim=c(0.5,10.5),xaxs="i",col=NA,ylab="",xaxt="n",xlab="")
#axis(1,labels=var_labs,at= 1:10,las=2,cex.axis=0.8)
abline(h=1,lty=1,col="darkgrey",lwd=2)
abline(v=1.5:9.5,lty=2,col="darkgrey")

for(aa in 1:length(phs_x_points)){
lines(c(phs_x_points[aa],phs_x_points[aa]),c(PHS_table$Var75_ci_low[aa],PHS_table$Var75_ci_high[aa]),col=phscol)
}
points(phs_x_points,PHS_table$Var75_slope,pch=natpch,col=phscol)

for(aa in 1:length(sepa_x_points)){
lines(c(sepa_x_points[aa],sepa_x_points[aa]),c(SEPA_table$Var75_ci_low[aa],SEPA_table$Var75_ci_high[aa]),col=sepacol)
}
points(sepa_x_points,SEPA_table$Var75_slope,pch=natpch,col=sepacol)

for(aa in 1:length(sb_x_points1)){
lines(c(sb_x_points1[aa],sb_x_points1[aa]),c(SEPA_table_223$Var75_ci_low[aa],SEPA_table_223$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points1,SEPA_table_223$Var75_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points2)){
lines(c(sb_x_points2[aa],sb_x_points2[aa]),c(SEPA_table_224$Var75_ci_low[aa],SEPA_table_224$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points2,SEPA_table_224$Var75_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points3)){
lines(c(sb_x_points3[aa],sb_x_points3[aa]),c(SEPA_table_225$Var75_ci_low[aa],SEPA_table_225$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points3,SEPA_table_225$Var75_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points4)){
lines(c(sb_x_points4[aa],sb_x_points4[aa]),c(SEPA_table_226$Var75_ci_low[aa],SEPA_table_226$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points4,SEPA_table_226$Var75_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points5)){
lines(c(sb_x_points5[aa],sb_x_points5[aa]),c(SEPA_table_227$Var75_ci_low[aa],SEPA_table_227$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points5,SEPA_table_227$Var75_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points6)){
lines(c(sb_x_points6[aa],sb_x_points6[aa]),c(SEPA_table_228$Var75_ci_low[aa],SEPA_table_228$Var75_ci_high[aa]),col=subnatcol)
}
points(sb_x_points6,SEPA_table_228$Var75_slope,pch=subnatpch,col=subnatcol)
legend("topleft",c("PHS","SEPA","subnational SEPA"),pch=c(natpch,natpch,subnatpch),bg="white",col=c(phscol,sepacol,subnatcol))

if(plotntext==1){
text(phs_x_points,nypos,SEPA_table$Var75_n,cex=ntextcex,srt = 90, adj = 0,col=phscol)
text(sepa_x_points,nypos,SEPA_table$Var75_n,cex=ntextcex,srt = 90, adj = 0,col=sepacol)
text(sb_x_points1,nypos,SEPA_table_223$Var75_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points2,nypos,SEPA_table_224$Var75_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points3,nypos,SEPA_table_225$Var75_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points4,nypos,SEPA_table_226$Var75_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points5,nypos,SEPA_table_227$Var75_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points6,nypos,SEPA_table_228$Var75_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
}
mtext("75% cutoff", side = 4, line = 1)


# Middle plot: no x-axis
plot(phs_x_points,PHS_table$Var50_slope,pch=natpch,ylim=YLIM,xlim=c(0.5,10.5),xaxs="i",col=NA,ylab="",xaxt="n",xlab="")
#axis(1,labels=var_labs,at= 1:10,las=2,cex.axis=0.8)
abline(h=1,lty=1,col="darkgrey",lwd=2)
abline(v=1.5:9.5,lty=2,col="darkgrey")

for(aa in 1:length(phs_x_points)){
lines(c(phs_x_points[aa],phs_x_points[aa]),c(PHS_table$Var50_ci_low[aa],PHS_table$Var50_ci_high[aa]),col=phscol)
}
points(phs_x_points,PHS_table$Var50_slope,pch=natpch,col=phscol)

for(aa in 1:length(sepa_x_points)){
lines(c(sepa_x_points[aa],sepa_x_points[aa]),c(SEPA_table$Var50_ci_low[aa],SEPA_table$Var50_ci_high[aa]),col=sepacol)
}
points(sepa_x_points,SEPA_table$Var50_slope,pch=natpch,col=sepacol)

for(aa in 1:length(sb_x_points1)){
lines(c(sb_x_points1[aa],sb_x_points1[aa]),c(SEPA_table_223$Var50_ci_low[aa],SEPA_table_223$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points1,SEPA_table_223$Var50_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points2)){
lines(c(sb_x_points2[aa],sb_x_points2[aa]),c(SEPA_table_224$Var50_ci_low[aa],SEPA_table_224$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points2,SEPA_table_224$Var50_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points3)){
lines(c(sb_x_points3[aa],sb_x_points3[aa]),c(SEPA_table_225$Var50_ci_low[aa],SEPA_table_225$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points3,SEPA_table_225$Var50_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points4)){
lines(c(sb_x_points4[aa],sb_x_points4[aa]),c(SEPA_table_226$Var50_ci_low[aa],SEPA_table_226$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points4,SEPA_table_226$Var50_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points5)){
lines(c(sb_x_points5[aa],sb_x_points5[aa]),c(SEPA_table_227$Var50_ci_low[aa],SEPA_table_227$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points5,SEPA_table_227$Var50_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points6)){
lines(c(sb_x_points6[aa],sb_x_points6[aa]),c(SEPA_table_228$Var50_ci_low[aa],SEPA_table_228$Var50_ci_high[aa]),col=subnatcol)
}
points(sb_x_points6,SEPA_table_228$Var50_slope,pch=subnatpch,col=subnatcol)
#legend("topleft",c("PHS","SEPA","subnational SEPA"),pch=c(natpch,natpch,subnatpch),bg="white",col=c(phscol,sepacol,subnatcol))

if(plotntext==1){
text(phs_x_points,nypos,SEPA_table$Var50_n,cex=ntextcex,srt = 90, adj = 0,col=phscol)
text(sepa_x_points,nypos,SEPA_table$Var50_n,cex=ntextcex,srt = 90, adj = 0,col=sepacol)
text(sb_x_points1,nypos,SEPA_table_223$Var50_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points2,nypos,SEPA_table_224$Var50_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points3,nypos,SEPA_table_225$Var50_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points4,nypos,SEPA_table_226$Var50_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points5,nypos,SEPA_table_227$Var50_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points6,nypos,SEPA_table_228$Var50_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
}

mtext(expression(paste("Regression coefficient m (CIS = m ", hat(I)[agg],")")), side = 2, line = 2.5)
mtext("50% cutoff", side = 4, line = 1)

# Bottom plot: has x-axis
plot(phs_x_points,PHS_table$Var25_slope,pch=natpch,ylim=YLIM,xlim=c(0.5,10.5),xaxs="i",col=NA,ylab="",xaxt="n",xlab="")
axis(1,labels=var_labs,at= 1:10,las=2,cex.axis=1.2)
abline(h=1,lty=1,col="darkgrey",lwd=2)
abline(v=1.5:9.5,lty=2,col="darkgrey")

for(aa in 1:length(phs_x_points)){
lines(c(phs_x_points[aa],phs_x_points[aa]),c(PHS_table$Var25_ci_low[aa],PHS_table$Var25_ci_high[aa]),col=phscol)
}
points(phs_x_points,PHS_table$Var25_slope,pch=natpch,col=phscol)

for(aa in 1:length(sepa_x_points)){
lines(c(sepa_x_points[aa],sepa_x_points[aa]),c(SEPA_table$Var25_ci_low[aa],SEPA_table$Var25_ci_high[aa]),col=sepacol)
}
points(sepa_x_points,SEPA_table$Var25_slope,pch=natpch,col=sepacol)

for(aa in 1:length(sb_x_points1)){
lines(c(sb_x_points1[aa],sb_x_points1[aa]),c(SEPA_table_223$Var25_ci_low[aa],SEPA_table_223$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points1,SEPA_table_223$Var25_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points2)){
lines(c(sb_x_points2[aa],sb_x_points2[aa]),c(SEPA_table_224$Var25_ci_low[aa],SEPA_table_224$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points2,SEPA_table_224$Var25_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points3)){
lines(c(sb_x_points3[aa],sb_x_points3[aa]),c(SEPA_table_225$Var25_ci_low[aa],SEPA_table_225$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points3,SEPA_table_225$Var25_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points4)){
lines(c(sb_x_points4[aa],sb_x_points4[aa]),c(SEPA_table_226$Var25_ci_low[aa],SEPA_table_226$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points4,SEPA_table_226$Var25_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points5)){
lines(c(sb_x_points5[aa],sb_x_points5[aa]),c(SEPA_table_227$Var25_ci_low[aa],SEPA_table_227$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points5,SEPA_table_227$Var25_slope,pch=subnatpch,col=subnatcol)

for(aa in 1:length(sb_x_points6)){
lines(c(sb_x_points6[aa],sb_x_points6[aa]),c(SEPA_table_228$Var25_ci_low[aa],SEPA_table_228$Var25_ci_high[aa]),col=subnatcol)
}
points(sb_x_points6,SEPA_table_228$Var25_slope,pch=subnatpch,col=subnatcol)
#legend("topleft",c("PHS","SEPA","subnational SEPA"),pch=c(natpch,natpch,subnatpch),bg="white",col=c(phscol,sepacol,subnatcol))

if(plotntext==1){
text(phs_x_points,nypos,SEPA_table$Var25_n,cex=ntextcex,srt = 90, adj = 0,col=phscol)
text(sepa_x_points,nypos,SEPA_table$Var25_n,cex=ntextcex,srt = 90, adj = 0,col=sepacol)
text(sb_x_points1,nypos,SEPA_table_223$Var25_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points2,nypos,SEPA_table_224$Var25_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points3,nypos,SEPA_table_225$Var25_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points4,nypos,SEPA_table_226$Var25_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points5,nypos,SEPA_table_227$Var25_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
text(sb_x_points6,nypos,SEPA_table_228$Var25_n,cex=ntextcex,srt = 90, adj = 0,col=subnatcol)
}
mtext("25% cutoff", side = 4, line = 1)
dev.off()