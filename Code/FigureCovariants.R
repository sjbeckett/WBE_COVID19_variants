#FigureCovariants.R
#makes plots showing variant timeseries using covariants.org data


#load covariants data and cutoff info.

covariants = load_covariants()


file_name = "../Figures/UK_covariants"
png(filename = paste0(file_name,".png"), width = 12, height = 6, units = "in", res = 400)
p = levelplot(covariants$covariants,scales=list(x=list(rot=90)),xlab="",ylab="")
print(p)
dev.off()
pdf(file = paste0(file_name,".pdf"), width = 12, height = 6)
p = levelplot(covariants$covariants,scales=list(x=list(rot=90)),xlab="",ylab="")
print(p)
dev.off()


#binary when more than 50%
pdf(file = paste0(file_name,"_half.pdf"), width = 12, height = 6)
p = levelplot(covariants$covariants50,scales=list(x=list(rot=90)),xlab="",ylab="",main="more than 50%")
print(p)
dev.off()
#binary when more than 25%
pdf(file = paste0(file_name,"_quarter.pdf"), width = 12, height = 6)
p = levelplot(covariants$covariants25,scales=list(x=list(rot=90)),xlab="",ylab="",main="more than 25%")
print(p)
dev.off()

#binary when more than 75%
pdf(file = paste0(file_name,"_3quarters.pdf"), width = 12, height = 6)
p = levelplot(covariants$covariants75,scales=list(x=list(rot=90)),xlab="",ylab="",main="more than 75%")
print(p)
dev.off()


#plot in layout showing cutoffs
gs = list(levelplot(covariants$covariants,scales=list(x=list(rot=90)),xlab="",ylab="",cex=0.9),
levelplot(covariants$covariants25,scales=list(x=list(rot=90),draw=FALSE),xlab="",ylab="",main=">25%",colorkey=FALSE),
levelplot(covariants$covariants50,scales=list(x=list(rot=90),draw=FALSE),xlab="",ylab="",main=">50%",colorkey=FALSE),
levelplot(covariants$covariants75,scales=list(x=list(rot=90),draw=FALSE),xlab="",ylab="",main=">75%",colorkey=FALSE))


lay <- rbind(c(1,1,1,1,1,1,1,2),
             c(1,1,1,1,1,1,1,3),
             c(1,1,1,1,1,1,1,4))
pdf(file = paste0(file_name,"_combined.pdf"), width = 14, height = 6)
p = grid.arrange(grobs = gs, layout_matrix = lay)
print(p)
dev.off()