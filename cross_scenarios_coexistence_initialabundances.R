###compare estimates when abundances start at 100, at the equilibrium, or at 300
###load summaries of parameter values
load("data/summary_data1ddpriorexp.Rdata")
inv1_par1_init100 <- summary_inv1
inv2_par1_init100 <- summary_inv2
Ralpha1_par1_init100 <- summary_Ralpha1
Ralpha2_par1_init100 <- summary_Ralpha2
Rbeta1_par1_init100 <- summary_Rbeta1
Rbeta2_par1_init100 <- summary_Rbeta2
alpha_par1_init100 <- summary_alpha
beta_par1_init100 <- summary_beta
overlap_alpha_par1_init100 <- alpha.overlap
overlap_beta_par1_init100 <- beta.overlap
qt_inv1est_par1_init100 <- qt_inv1est
qt_inv2est_par1_init100 <- qt_inv2est
competoutcome_par1_init100 <- competoutcome
remove(summary_inv1,summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)
load("data/summary_data2ddpriorexp.Rdata")
inv1_par2_init100 <- summary_inv1
inv2_par2_init100 <- summary_inv2
Ralpha1_par2_init100 <- summary_Ralpha1
Ralpha2_par2_init100 <- summary_Ralpha2
Rbeta1_par2_init100 <- summary_Rbeta1
Rbeta2_par2_init100 <- summary_Rbeta2
alpha_par2_init100 <- summary_alpha
beta_par2_init100 <- summary_beta
overlap_alpha_par2_init100 <- alpha.overlap
overlap_beta_par2_init100 <- beta.overlap
qt_inv1est_par2_init100 <- qt_inv1est
qt_inv2est_par2_init100 <- qt_inv2est
competoutcome_par2_init100 <- competoutcome
remove(summary_inv1,summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)
load("data/summary_data3ddpriorexp.Rdata")
inv1_par3_init100 <- summary_inv1
inv2_par3_init100 <- summary_inv2
Ralpha1_par3_init100 <- summary_Ralpha1
Ralpha2_par3_init100 <- summary_Ralpha2
Rbeta1_par3_init100 <- summary_Rbeta1
Rbeta2_par3_init100 <- summary_Rbeta2
alpha_par3_init100 <- summary_alpha
beta_par3_init100 <- summary_beta
overlap_alpha_par3_init100 <- alpha.overlap
overlap_beta_par3_init100 <- beta.overlap
qt_inv1est_par3_init100 <- qt_inv1est
qt_inv2est_par3_init100 <- qt_inv2est
competoutcome_par3_init100 <- competoutcome
remove(summary_inv1,summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)

load("data/summary_data_equilibrium1ddpriorexp.Rdata")
inv1_par1_equilibrium <- summary_inv1
inv2_par1_equilibrium <- summary_inv2
Ralpha1_par1_equilibrium <- summary_Ralpha1
Ralpha2_par1_equilibrium <- summary_Ralpha2
Rbeta1_par1_equilibrium <- summary_Rbeta1
Rbeta2_par1_equilibrium <- summary_Rbeta2
alpha_par1_equilibrium <- summary_alpha
beta_par1_equilibrium <- summary_beta
overlap_alpha_par1_equilibrium <- alpha.overlap
overlap_beta_par1_equilibrium <- beta.overlap
qt_inv1est_par1_equilibrium <- qt_inv1est
qt_inv2est_par1_equilibrium <- qt_inv2est
competoutcome_par1_equilibrium <- competoutcome
remove(summary_inv1,summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)
load("data/summary_data_equilibrium2ddpriorexp.Rdata")
inv1_par2_equilibrium <- summary_inv1
inv2_par2_equilibrium <- summary_inv2
Ralpha1_par2_equilibrium <- summary_Ralpha1
Ralpha2_par2_equilibrium <- summary_Ralpha2
Rbeta1_par2_equilibrium <- summary_Rbeta1
Rbeta2_par2_equilibrium <- summary_Rbeta2
alpha_par2_equilibrium <- summary_alpha
beta_par2_equilibrium <- summary_beta
overlap_alpha_par2_equilibrium <- alpha.overlap
overlap_beta_par2_equilibrium <- beta.overlap
qt_inv1est_par2_equilibrium <- qt_inv1est
qt_inv2est_par2_equilibrium <- qt_inv2est
competoutcome_par2_equilibrium <- competoutcome
remove(summary_inv1,summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)
load("data/summary_data_equilibrium3ddpriorexp.Rdata")
inv1_par3_equilibrium <- summary_inv1
inv2_par3_equilibrium <- summary_inv2
Ralpha1_par3_equilibrium <- summary_Ralpha1
Ralpha2_par3_equilibrium <- summary_Ralpha2
Rbeta1_par3_equilibrium <- summary_Rbeta1
Rbeta2_par3_equilibrium <- summary_Rbeta2
alpha_par3_equilibrium <- summary_alpha
beta_par3_equilibrium <- summary_beta
overlap_alpha_par3_equilibrium <- alpha.overlap
overlap_beta_par3_equilibrium <- beta.overlap
qt_inv1est_par3_equilibrium <- qt_inv1est
qt_inv2est_par3_equilibrium <- qt_inv2est
competoutcome_par3_equilibrium <- competoutcome
remove(summary_inv1,summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)

load("data/summary_data_highpopsize1ddpriorexp.Rdata")
inv1_par1_highpopsize <- summary_inv1
inv2_par1_highpopsize <- summary_inv2
Ralpha1_par1_highpopsize <- summary_Ralpha1
Ralpha2_par1_highpopsize <- summary_Ralpha2
Rbeta1_par1_highpopsize <- summary_Rbeta1
Rbeta2_par1_highpopsize <- summary_Rbeta2
alpha_par1_highpopsize <- summary_alpha
beta_par1_highpopsize <- summary_beta
overlap_alpha_par1_highpopsize <- alpha.overlap
overlap_beta_par1_highpopsize <- beta.overlap
qt_inv1est_par1_highpopsize <- qt_inv1est
qt_inv2est_par1_highpopsize <- qt_inv2est
competoutcome_par1_highpopsize <- competoutcome
remove(summary_inv1,summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)
load("data/summary_data_highpopsize2ddpriorexp.Rdata")
inv1_par2_highpopsize <- summary_inv1
inv2_par2_highpopsize <- summary_inv2
Ralpha1_par2_highpopsize <- summary_Ralpha1
Ralpha2_par2_highpopsize <- summary_Ralpha2
Rbeta1_par2_highpopsize <- summary_Rbeta1
Rbeta2_par2_highpopsize <- summary_Rbeta2
alpha_par2_highpopsize <- summary_alpha
beta_par2_highpopsize <- summary_beta
overlap_alpha_par2_highpopsize <- alpha.overlap
overlap_beta_par2_highpopsize <- beta.overlap
qt_inv1est_par2_highpopsize <- qt_inv1est
qt_inv2est_par2_highpopsize <- qt_inv2est
competoutcome_par2_highpopsize <- competoutcome
remove(summary_inv1,summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)
load("data/summary_data_highpopsize3ddpriorexp.Rdata")
inv1_par3_highpopsize <- summary_inv1
inv2_par3_highpopsize <- summary_inv2
Ralpha1_par3_highpopsize <- summary_Ralpha1
Ralpha2_par3_highpopsize <- summary_Ralpha2
Rbeta1_par3_highpopsize <- summary_Rbeta1
Rbeta2_par3_highpopsize <- summary_Rbeta2
alpha_par3_highpopsize <- summary_alpha
beta_par3_highpopsize <- summary_beta
overlap_alpha_par3_highpopsize <- alpha.overlap
overlap_beta_par3_highpopsize <- beta.overlap
qt_inv1est_par3_highpopsize <- qt_inv1est
qt_inv2est_par3_highpopsize <- qt_inv2est
competoutcome_par3_highpopsize <- competoutcome
remove(summary_inv1,summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)
### compare estimates of invasion criteria

pdf(file=paste("plots/compare_invasion_initialabundances.pdf",sep=""),width=8.6,height=8.6)
par(mfrow=c(2,2),mar=c(2,3,2,2),omi=c(0.1,0,0.5,0))

plot(x='n',ylim=c(0,10),xlim=c(0.5,4.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,c(1,1.5,2),c(inv1_par1_init100[4],inv1_par1_equilibrium[4],inv1_par1_highpopsize[4]),c(1,1.5,2),c(inv1_par1_init100[3],inv1_par1_equilibrium[3],inv1_par1_highpopsize[3]))
points(pch=c(21,22,23),x=c(1,1.5,2),c(inv1_par1_init100[2],inv1_par1_equilibrium[2],inv1_par1_highpopsize[2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(1,1.5,2),c(inv1_par1_init100[1],inv1_par1_equilibrium[1],inv1_par1_highpopsize[1]),col="red",cex=1)

segments(lwd=5,c(3,3.5,4),c(inv2_par1_init100[4],inv2_par1_equilibrium[4],inv2_par1_highpopsize[4]),c(3,3.5,4),c(inv2_par1_init100[3],inv2_par1_equilibrium[3],inv2_par1_highpopsize[3]))
points(pch=c(21,22,23),x=c(3,3.5,4),c(inv2_par1_init100[2],inv2_par1_equilibrium[2],inv2_par1_highpopsize[2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(3,3.5,4),c(inv2_par1_init100[1],inv2_par1_equilibrium[1],inv2_par1_highpopsize[1]),col="red",cex=1)
abline(h=1)
mtext("A",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topleft',legend="Parameter set 1",bty = "n")
plot(x='n',ylim=c(0,10),xlim=c(0.5,4.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,c(1,1.5,2),c(inv1_par2_init100[4],inv1_par2_equilibrium[4],inv1_par2_highpopsize[4]),c(1,1.5,2),c(inv1_par2_init100[3],inv1_par2_equilibrium[3],inv1_par2_highpopsize[3]))
points(pch=c(21,22,23),x=c(1,1.5,2),c(inv1_par2_init100[2],inv1_par2_equilibrium[2],inv1_par2_highpopsize[2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(1,1.5,2),c(inv1_par2_init100[1],inv1_par2_equilibrium[1],inv1_par2_highpopsize[1]),col="red",cex=1)

segments(lwd=5,c(3,3.5,4),c(inv2_par2_init100[4],inv2_par2_equilibrium[4],inv2_par2_highpopsize[4]),c(3,3.5,4),c(inv2_par2_init100[3],inv2_par2_equilibrium[3],inv2_par2_highpopsize[3]))
points(pch=c(21,22,23),x=c(3,3.5,4),c(inv2_par2_init100[2],inv2_par2_equilibrium[2],inv2_par2_highpopsize[2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(3,3.5,4),c(inv2_par2_init100[1],inv2_par2_equilibrium[1],inv2_par2_highpopsize[1]),col="red",cex=1)
abline(h=1)
mtext("B",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topleft',legend="Parameter set 2",bty = "n")
mtext(par(las=1),text=c("Species 1","Species 2"),
      at=c(1.5,3.5), side=1,line=1,adj=NA,cex=1,padj=NA)
mtext("Mean estimated invasion criteria", side = 3, line = 1, outer = TRUE,cex=1.2)
plot(x='n',ylim=c(0,10),xlim=c(0.5,4.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,c(1,1.5,2),c(inv1_par3_init100[4],inv1_par3_equilibrium[4],inv1_par3_highpopsize[4]),c(1,1.5,2),c(inv1_par3_init100[3],inv1_par3_equilibrium[3],inv1_par3_highpopsize[3]))
points(pch=c(21,22,23),x=c(1,1.5,2),c(inv1_par3_init100[2],inv1_par3_equilibrium[2],inv1_par3_highpopsize[2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(1,1.5,2),c(inv1_par3_init100[1],inv1_par3_equilibrium[1],inv1_par3_highpopsize[1]),col="red",cex=1)

segments(lwd=5,c(3,3.5,4),c(inv2_par3_init100[4],inv2_par3_equilibrium[4],inv2_par3_highpopsize[4]),c(3,3.5,4),c(inv2_par3_init100[3],inv2_par3_equilibrium[3],inv2_par3_highpopsize[3]))
points(pch=c(21,22,23),x=c(3,3.5,4),c(inv2_par3_init100[2],inv2_par3_equilibrium[2],inv2_par3_highpopsize[2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(3,3.5,4),c(inv2_par3_init100[1],inv2_par3_equilibrium[1],inv2_par3_highpopsize[1]),col="red",cex=1)
abline(h=1)
mtext("C",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topleft',legend="Parameter set 3",bty = "n")
mtext(par(las=1),text=c("Species 1","Species 2"),
      at=c(1.5,3.5), line=1)
legend('topright',col=c("black","black","black",'red'),legend=c("Ni=100","Equilibrium","Ni=300","true value"),pch=c(21,22,23,19))
dev.off()

####estimates alpha interactions (fecundity)
pdf(file=paste("plots/compare_alpha_estimates_initialabundances.pdf",sep=""),width=8.6,height=8.6)
par(mfrow=c(2,2),mar=c(2,3,2,2),omi=c(0.1,0,0.5,0))

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,c(1,1.5,2),c(alpha_par1_init100[1,1,4],alpha_par1_equilibrium[1,1,4],alpha_par1_highpopsize[1,1,4]),c(1,1.5,2),c(alpha_par1_init100[1,1,3],alpha_par1_equilibrium[1,1,3],alpha_par1_highpopsize[1,1,3]))
points(pch=c(21,22,23),x=c(1,1.5,2),c(alpha_par1_init100[1,1,2],alpha_par1_equilibrium[1,1,2],alpha_par1_highpopsize[1,1,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(1,1.5,2),c(alpha_par1_init100[1,1,1],alpha_par1_equilibrium[1,1,1],alpha_par1_highpopsize[1,1,1]),col="red",cex=1)

segments(lwd=5,c(3,3.5,4),c(alpha_par1_init100[2,2,4],alpha_par1_equilibrium[2,2,4],alpha_par1_highpopsize[2,2,4]),c(3,3.5,4),c(alpha_par1_init100[2,2,3],alpha_par1_equilibrium[2,2,3],alpha_par1_highpopsize[2,2,3]))
points(pch=c(21,22,23),x=c(3,3.5,4),c(alpha_par1_init100[2,2,2],alpha_par1_equilibrium[2,2,2],alpha_par1_highpopsize[2,2,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(3,3.5,4),c(alpha_par1_init100[2,2,1],alpha_par1_equilibrium[2,2,1],alpha_par1_highpopsize[2,2,1]),col="red",cex=1)

segments(lwd=5,c(5,5.5,6),c(alpha_par1_init100[1,2,4],alpha_par1_equilibrium[1,2,4],alpha_par1_highpopsize[1,2,4]),c(5,5.5,6),c(alpha_par1_init100[1,2,3],alpha_par1_equilibrium[1,2,3],alpha_par1_highpopsize[1,2,3]))
points(pch=c(21,22,23),x=c(5,5.5,6),c(alpha_par1_init100[1,2,2],alpha_par1_equilibrium[1,2,2],alpha_par1_highpopsize[1,2,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(5,5.5,6),c(alpha_par1_init100[1,2,1],alpha_par1_equilibrium[1,2,1],alpha_par1_highpopsize[1,2,1]),col="red",cex=1)

segments(lwd=5,c(7,7.5,8),c(alpha_par1_init100[2,1,4],alpha_par1_equilibrium[2,1,4],alpha_par1_highpopsize[2,1,4]),c(7,7.5,8),c(alpha_par1_init100[2,1,3],alpha_par1_equilibrium[2,1,3],alpha_par1_highpopsize[2,1,3]))
points(pch=c(21,22,23),x=c(7,7.5,8),c(alpha_par1_init100[2,1,2],alpha_par1_equilibrium[2,1,2],alpha_par1_highpopsize[2,1,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(7,7.5,8),c(alpha_par1_init100[2,1,1],alpha_par1_equilibrium[2,1,1],alpha_par1_highpopsize[2,1,1]),col="red",cex=1)
abline(h=0)
mtext("A",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 1",bty = "n")
mtext("Mean estimated intra and inter species interactions on fecundity (alpha)", side = 3, line = 1, outer = TRUE,cex=1.2)

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,c(1,1.5,2),c(alpha_par2_init100[1,1,4],alpha_par2_equilibrium[1,1,4],alpha_par2_highpopsize[1,1,4]),c(1,1.5,2),c(alpha_par2_init100[1,1,3],alpha_par2_equilibrium[1,1,3],alpha_par2_highpopsize[1,1,3]))
points(pch=c(21,22,23),x=c(1,1.5,2),c(alpha_par2_init100[1,1,2],alpha_par2_equilibrium[1,1,2],alpha_par2_highpopsize[1,1,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(1,1.5,2),c(alpha_par2_init100[1,1,1],alpha_par2_equilibrium[1,1,1],alpha_par2_highpopsize[1,1,1]),col="red",cex=1)

segments(lwd=5,c(3,3.5,4),c(alpha_par2_init100[2,2,4],alpha_par2_equilibrium[2,2,4],alpha_par2_highpopsize[2,2,4]),c(3,3.5,4),c(alpha_par2_init100[2,2,3],alpha_par2_equilibrium[2,2,3],alpha_par2_highpopsize[2,2,3]))
points(pch=c(21,22,23),x=c(3,3.5,4),c(alpha_par2_init100[2,2,2],alpha_par2_equilibrium[2,2,2],alpha_par2_highpopsize[2,2,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(3,3.5,4),c(alpha_par2_init100[2,2,1],alpha_par2_equilibrium[2,2,1],alpha_par2_highpopsize[2,2,1]),col="red",cex=1)

segments(lwd=5,c(5,5.5,6),c(alpha_par2_init100[1,2,4],alpha_par2_equilibrium[1,2,4],alpha_par2_highpopsize[1,2,4]),c(5,5.5,6),c(alpha_par2_init100[1,2,3],alpha_par2_equilibrium[1,2,3],alpha_par2_highpopsize[1,2,3]))
points(pch=c(21,22,23),x=c(5,5.5,6),c(alpha_par2_init100[1,2,2],alpha_par2_equilibrium[1,2,2],alpha_par2_highpopsize[1,2,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(5,5.5,6),c(alpha_par2_init100[1,2,1],alpha_par2_equilibrium[1,2,1],alpha_par2_highpopsize[1,2,1]),col="red",cex=1)

segments(lwd=5,c(7,7.5,8),c(alpha_par2_init100[2,1,4],alpha_par2_equilibrium[2,1,4],alpha_par2_highpopsize[2,1,4]),c(7,7.5,8),c(alpha_par2_init100[2,1,3],alpha_par2_equilibrium[2,1,3],alpha_par2_highpopsize[2,1,3]))
points(pch=c(21,22,23),x=c(7,7.5,8),c(alpha_par2_init100[2,1,2],alpha_par2_equilibrium[2,1,2],alpha_par2_highpopsize[2,1,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(7,7.5,8),c(alpha_par2_init100[2,1,1],alpha_par2_equilibrium[2,1,1],alpha_par2_highpopsize[2,1,1]),col="red",cex=1)

abline(h=0)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),side=1,line=1,adj=NA,cex=1,padj=NA)
mtext("B",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 2",bty = "n")

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,c(1,1.5,2),c(alpha_par3_init100[1,1,4],alpha_par3_equilibrium[1,1,4],alpha_par3_highpopsize[1,1,4]),c(1,1.5,2),c(alpha_par3_init100[1,1,3],alpha_par3_equilibrium[1,1,3],alpha_par3_highpopsize[1,1,3]))
points(pch=c(21,22,23),x=c(1,1.5,2),c(alpha_par3_init100[1,1,2],alpha_par3_equilibrium[1,1,2],alpha_par3_highpopsize[1,1,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(1,1.5,2),c(alpha_par3_init100[1,1,1],alpha_par3_equilibrium[1,1,1],alpha_par3_highpopsize[1,1,1]),col="red",cex=1)

segments(lwd=5,c(3,3.5,4),c(alpha_par3_init100[2,2,4],alpha_par3_equilibrium[2,2,4],alpha_par3_highpopsize[2,2,4]),c(3,3.5,4),c(alpha_par3_init100[2,2,3],alpha_par3_equilibrium[2,2,3],alpha_par3_highpopsize[2,2,3]))
points(pch=c(21,22,23),x=c(3,3.5,4),c(alpha_par3_init100[2,2,2],alpha_par3_equilibrium[2,2,2],alpha_par3_highpopsize[2,2,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(3,3.5,4),c(alpha_par3_init100[2,2,1],alpha_par3_equilibrium[2,2,1],alpha_par3_highpopsize[2,2,1]),col="red",cex=1)

segments(lwd=5,c(5,5.5,6),c(alpha_par3_init100[1,2,4],alpha_par3_equilibrium[1,2,4],alpha_par3_highpopsize[1,2,4]),c(5,5.5,6),c(alpha_par3_init100[1,2,3],alpha_par3_equilibrium[1,2,3],alpha_par3_highpopsize[1,2,3]))
points(pch=c(21,22,23),x=c(5,5.5,6),c(alpha_par3_init100[1,2,2],alpha_par3_equilibrium[1,2,2],alpha_par3_highpopsize[1,2,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(5,5.5,6),c(alpha_par3_init100[1,2,1],alpha_par3_equilibrium[1,2,1],alpha_par3_highpopsize[1,2,1]),col="red",cex=1)

segments(lwd=5,c(7,7.5,8),c(alpha_par3_init100[2,1,4],alpha_par3_equilibrium[2,1,4],alpha_par3_highpopsize[2,1,4]),c(7,7.5,8),c(alpha_par3_init100[2,1,3],alpha_par3_equilibrium[2,1,3],alpha_par3_highpopsize[2,1,3]))
points(pch=c(21,22,23),x=c(7,7.5,8),c(alpha_par3_init100[2,1,2],alpha_par3_equilibrium[2,1,2],alpha_par3_highpopsize[2,1,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(7,7.5,8),c(alpha_par3_init100[2,1,1],alpha_par3_equilibrium[2,1,1],alpha_par3_highpopsize[2,1,1]),col="red",cex=1)

abline(h=0)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),line=1,cex=1)

mtext("C",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 3",bty = "n")

abline(h=0)
legend('topleft',col=c("black","black","black",'red'),legend=c("Ni=100","Equilibrium","Ni=300","true value"),pch=c(21,22,23,19))
dev.off()
##
####estimates beta interactions (survival)
pdf(file=paste("plots/compare_beta_estimates_initialabundances.pdf",sep=""),width=8.6,height=8.6)
par(mfrow=c(2,2),mar=c(2,3,2,2),omi=c(0.1,0,0.5,0))

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,c(1,1.5,2),c(beta_par1_init100[1,1,4],beta_par1_equilibrium[1,1,4],beta_par1_highpopsize[1,1,4]),c(1,1.5,2),c(beta_par1_init100[1,1,3],beta_par1_equilibrium[1,1,3],beta_par1_highpopsize[1,1,3]))
points(pch=c(21,22,23),x=c(1,1.5,2),c(beta_par1_init100[1,1,2],beta_par1_equilibrium[1,1,2],beta_par1_highpopsize[1,1,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(1,1.5,2),c(beta_par1_init100[1,1,1],beta_par1_equilibrium[1,1,1],beta_par1_highpopsize[1,1,1]),col="red",cex=1)

segments(lwd=5,c(3,3.5,4),c(beta_par1_init100[2,2,4],beta_par1_equilibrium[2,2,4],beta_par1_highpopsize[2,2,4]),c(3,3.5,4),c(beta_par1_init100[2,2,3],beta_par1_equilibrium[2,2,3],beta_par1_highpopsize[2,2,3]))
points(pch=c(21,22,23),x=c(3,3.5,4),c(beta_par1_init100[2,2,2],beta_par1_equilibrium[2,2,2],beta_par1_highpopsize[2,2,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(3,3.5,4),c(beta_par1_init100[2,2,1],beta_par1_equilibrium[2,2,1],beta_par1_highpopsize[2,2,1]),col="red",cex=1)

segments(lwd=5,c(5,5.5,6),c(beta_par1_init100[1,2,4],beta_par1_equilibrium[1,2,4],beta_par1_highpopsize[1,2,4]),c(5,5.5,6),c(beta_par1_init100[1,2,3],beta_par1_equilibrium[1,2,3],beta_par1_highpopsize[1,2,3]))
points(pch=c(21,22,23),x=c(5,5.5,6),c(beta_par1_init100[1,2,2],beta_par1_equilibrium[1,2,2],beta_par1_highpopsize[1,2,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(5,5.5,6),c(beta_par1_init100[1,2,1],beta_par1_equilibrium[1,2,1],beta_par1_highpopsize[1,2,1]),col="red",cex=1)

segments(lwd=5,c(7,7.5,8),c(beta_par1_init100[2,1,4],beta_par1_equilibrium[2,1,4],beta_par1_highpopsize[2,1,4]),c(7,7.5,8),c(beta_par1_init100[2,1,3],beta_par1_equilibrium[2,1,3],beta_par1_highpopsize[2,1,3]))
points(pch=c(21,22,23),x=c(7,7.5,8),c(beta_par1_init100[2,1,2],beta_par1_equilibrium[2,1,2],beta_par1_highpopsize[2,1,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(7,7.5,8),c(beta_par1_init100[2,1,1],beta_par1_equilibrium[2,1,1],beta_par1_highpopsize[2,1,1]),col="red",cex=1)
abline(h=0)
mtext("A",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 1",bty = "n")
mtext("Mean estimated intra and inter species interactions on survival (beta)", side = 3, line = 1, outer = TRUE,cex=1.2)

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,c(1,1.5,2),c(beta_par2_init100[1,1,4],beta_par2_equilibrium[1,1,4],beta_par2_highpopsize[1,1,4]),c(1,1.5,2),c(beta_par2_init100[1,1,3],beta_par2_equilibrium[1,1,3],beta_par2_highpopsize[1,1,3]))
points(pch=c(21,22,23),x=c(1,1.5,2),c(beta_par2_init100[1,1,2],beta_par2_equilibrium[1,1,2],beta_par2_highpopsize[1,1,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(1,1.5,2),c(beta_par2_init100[1,1,1],beta_par2_equilibrium[1,1,1],beta_par2_highpopsize[1,1,1]),col="red",cex=1)

segments(lwd=5,c(3,3.5,4),c(beta_par2_init100[2,2,4],beta_par2_equilibrium[2,2,4],beta_par2_highpopsize[2,2,4]),c(3,3.5,4),c(beta_par2_init100[2,2,3],beta_par2_equilibrium[2,2,3],beta_par2_highpopsize[2,2,3]))
points(pch=c(21,22,23),x=c(3,3.5,4),c(beta_par2_init100[2,2,2],beta_par2_equilibrium[2,2,2],beta_par2_highpopsize[2,2,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(3,3.5,4),c(beta_par2_init100[2,2,1],beta_par2_equilibrium[2,2,1],beta_par2_highpopsize[2,2,1]),col="red",cex=1)

segments(lwd=5,c(5,5.5,6),c(beta_par2_init100[1,2,4],beta_par2_equilibrium[1,2,4],beta_par2_highpopsize[1,2,4]),c(5,5.5,6),c(beta_par2_init100[1,2,3],beta_par2_equilibrium[1,2,3],beta_par2_highpopsize[1,2,3]))
points(pch=c(21,22,23),x=c(5,5.5,6),c(beta_par2_init100[1,2,2],beta_par2_equilibrium[1,2,2],beta_par2_highpopsize[1,2,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(5,5.5,6),c(beta_par2_init100[1,2,1],beta_par2_equilibrium[1,2,1],beta_par2_highpopsize[1,2,1]),col="red",cex=1)

segments(lwd=5,c(7,7.5,8),c(beta_par2_init100[2,1,4],beta_par2_equilibrium[2,1,4],beta_par2_highpopsize[2,1,4]),c(7,7.5,8),c(beta_par2_init100[2,1,3],beta_par2_equilibrium[2,1,3],beta_par2_highpopsize[2,1,3]))
points(pch=c(21,22,23),x=c(7,7.5,8),c(beta_par2_init100[2,1,2],beta_par2_equilibrium[2,1,2],beta_par2_highpopsize[2,1,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(7,7.5,8),c(beta_par2_init100[2,1,1],beta_par2_equilibrium[2,1,1],beta_par2_highpopsize[2,1,1]),col="red",cex=1)

abline(h=0)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),side=1,line=1,adj=NA,cex=1,padj=NA)
mtext("B",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 2",bty = "n")

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,c(1,1.5,2),c(beta_par3_init100[1,1,4],beta_par3_equilibrium[1,1,4],beta_par3_highpopsize[1,1,4]),c(1,1.5,2),c(beta_par3_init100[1,1,3],beta_par3_equilibrium[1,1,3],beta_par3_highpopsize[1,1,3]))
points(pch=c(21,22,23),x=c(1,1.5,2),c(beta_par3_init100[1,1,2],beta_par3_equilibrium[1,1,2],beta_par3_highpopsize[1,1,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(1,1.5,2),c(beta_par3_init100[1,1,1],beta_par3_equilibrium[1,1,1],beta_par3_highpopsize[1,1,1]),col="red",cex=1)

segments(lwd=5,c(3,3.5,4),c(beta_par3_init100[2,2,4],beta_par3_equilibrium[2,2,4],beta_par3_highpopsize[2,2,4]),c(3,3.5,4),c(beta_par3_init100[2,2,3],beta_par3_equilibrium[2,2,3],beta_par3_highpopsize[2,2,3]))
points(pch=c(21,22,23),x=c(3,3.5,4),c(beta_par3_init100[2,2,2],beta_par3_equilibrium[2,2,2],beta_par3_highpopsize[2,2,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(3,3.5,4),c(beta_par3_init100[2,2,1],beta_par3_equilibrium[2,2,1],beta_par3_highpopsize[2,2,1]),col="red",cex=1)

segments(lwd=5,c(5,5.5,6),c(beta_par3_init100[1,2,4],beta_par3_equilibrium[1,2,4],beta_par3_highpopsize[1,2,4]),c(5,5.5,6),c(beta_par3_init100[1,2,3],beta_par3_equilibrium[1,2,3],beta_par3_highpopsize[1,2,3]))
points(pch=c(21,22,23),x=c(5,5.5,6),c(beta_par3_init100[1,2,2],beta_par3_equilibrium[1,2,2],beta_par3_highpopsize[1,2,2]),col="black",bg= "#7fa626",cex=2)
points(pch=19,x=c(5,5.5,6),c(beta_par3_init100[1,2,1],beta_par3_equilibrium[1,2,1],beta_par3_highpopsize[1,2,1]),col="red",cex=1)

segments(lwd=5,c(7,7.5,8),c(beta_par3_init100[2,1,4],beta_par3_equilibrium[2,1,4],beta_par3_highpopsize[2,1,4]),c(7,7.5,8),c(beta_par3_init100[2,1,3],beta_par3_equilibrium[2,1,3],beta_par3_highpopsize[2,1,3]))
points(pch=c(21,22,23),x=c(7,7.5,8),c(beta_par3_init100[2,1,2],beta_par3_equilibrium[2,1,2],beta_par3_highpopsize[2,1,2]),col="black",bg="#2997af",cex=2)
points(pch=19,x=c(7,7.5,8),c(beta_par3_init100[2,1,1],beta_par3_equilibrium[2,1,1],beta_par3_highpopsize[2,1,1]),col="red",cex=1)

abline(h=0)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),line=1,cex=1)
mtext("C",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 3",bty = "n")

abline(h=0)
legend('topleft',col=c("black","black","black",'red'),legend=c("Ni=100","Equilibrium","Ni=300","true value"),pch=c(21,22,23,19))
dev.off()
