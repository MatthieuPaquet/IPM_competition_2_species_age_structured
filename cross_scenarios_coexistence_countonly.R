library(latex2exp)
library(xtable)
nyears <- 30
###load summaries of parameter values
load(file = paste("data/summary_data_count_only",nyears,"years1ddpriorexp.Rdata",sep=""))
inv1_par1_priorexp <- summary_inv1
inv2_par1_priorexp <- summary_inv2
Ralpha1_par1_priorexp <- summary_Ralpha1
Ralpha2_par1_priorexp <- summary_Ralpha2
Rbeta1_par1_priorexp <- summary_Rbeta1
Rbeta2_par1_priorexp <- summary_Rbeta2
alpha_par1_priorexp <- summary_alpha
beta_par1_priorexp <- summary_beta
fert1_par1_priorexp <- summary_fert1
fert2_par1_priorexp <- summary_fert2
phi1_par1_priorexp <- summary_phi1
phi2_par1_priorexp <- summary_phi2
overlap_alpha_par1_priorexp <- alpha.overlap
overlap_beta_par1_priorexp <- beta.overlap
qt_inv1est_par1_priorexp <- qt_inv1est
qt_inv2est_par1_priorexp <- qt_inv2est
competoutcome_par1_priorexp <- competoutcome
paramvalues_1 <- paramvalues
remove(paramvalues,
       summary_fert1, summary_fert2,
       summary_phi1, summary_phi2,
       summary_inv1,summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)
load(file = paste("data/summary_data_count_only",nyears,"years2ddpriorexp.Rdata",sep=""))
inv1_par2_priorexp <- summary_inv1
inv2_par2_priorexp <- summary_inv2
Ralpha1_par2_priorexp <- summary_Ralpha1
Ralpha2_par2_priorexp <- summary_Ralpha2
Rbeta1_par2_priorexp <- summary_Rbeta1
Rbeta2_par2_priorexp <- summary_Rbeta2
alpha_par2_priorexp <- summary_alpha
beta_par2_priorexp <- summary_beta
fert1_par2_priorexp <- summary_fert1
fert2_par2_priorexp <- summary_fert2
phi1_par2_priorexp <- summary_phi1
phi2_par2_priorexp <- summary_phi2
overlap_alpha_par2_priorexp <- alpha.overlap
overlap_beta_par2_priorexp <- beta.overlap
qt_inv1est_par2_priorexp <- qt_inv1est
qt_inv2est_par2_priorexp <- qt_inv2est
competoutcome_par2_priorexp <- competoutcome
paramvalues_2 <- paramvalues
remove(paramvalues,
       summary_fert1, summary_fert2,
       summary_phi1, summary_phi2,
       summary_inv1,summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)
load(file = paste("data/summary_data_count_only",nyears,"years3ddpriorexp.Rdata",sep=""))
inv1_par3_priorexp <- summary_inv1
inv2_par3_priorexp <- summary_inv2
Ralpha1_par3_priorexp <- summary_Ralpha1
Ralpha2_par3_priorexp <- summary_Ralpha2
Rbeta1_par3_priorexp <- summary_Rbeta1
Rbeta2_par3_priorexp <- summary_Rbeta2
alpha_par3_priorexp <- summary_alpha
beta_par3_priorexp <- summary_beta
fert1_par3_priorexp <- summary_fert1
fert2_par3_priorexp <- summary_fert2
phi1_par3_priorexp <- summary_phi1
phi2_par3_priorexp <- summary_phi2
overlap_alpha_par3_priorexp <- alpha.overlap
overlap_beta_par3_priorexp <- beta.overlap
qt_inv1est_par3_priorexp <- qt_inv1est
qt_inv2est_par3_priorexp <- qt_inv2est
competoutcome_par3_priorexp <- competoutcome
paramvalues_3 <- paramvalues
remove(paramvalues,
       summary_fert1, summary_fert2,
       summary_phi1, summary_phi2,
       summary_inv1, summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)
load(file = paste("data/summary_data_count_only",nyears,"years4ddpriorexp.Rdata",sep=""))
inv1_par4_priorexp <- summary_inv1
inv2_par4_priorexp <- summary_inv2
Ralpha1_par4_priorexp <- summary_Ralpha1
Ralpha2_par4_priorexp <- summary_Ralpha2
Rbeta1_par4_priorexp <- summary_Rbeta1
Rbeta2_par4_priorexp <- summary_Rbeta2
alpha_par4_priorexp <- summary_alpha
beta_par4_priorexp <- summary_beta
fert1_par4_priorexp <- summary_fert1
fert2_par4_priorexp <- summary_fert2
phi1_par4_priorexp <- summary_phi1
phi2_par4_priorexp <- summary_phi2
overlap_alpha_par4_priorexp <- alpha.overlap
overlap_beta_par4_priorexp <- beta.overlap
qt_inv1est_par4_priorexp <- qt_inv1est
qt_inv2est_par4_priorexp <- qt_inv2est
competoutcome_par4_priorexp <- competoutcome
paramvalues_4 <- paramvalues
remove(paramvalues,
       summary_fert1, summary_fert2,
       summary_phi1, summary_phi2,
       summary_inv1, summary_inv2,
       summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
       summary_alpha,summary_beta,
       alpha.overlap,beta.overlap,
       qt_inv1est,
       qt_inv2est,
       competoutcome)
#write and save table S1 summarizing outcome of competition with and without uncertainty
getrowtable <- function(competoutcome) {
  table <- matrix(NA,nrow=2,ncol=6)
  table[1,1] <- "No" #uncertainty accounted for?
  table[2,1] <- "Yes"
  table[1,2] <- sum(competoutcome[,"outcome_no_uncertainty"]=="coexist") 
  table[2,2] <- sum(competoutcome[,"outcome_uncertainty"]=="coexist")
  table[1,3] <- sum(competoutcome[,"outcome_no_uncertainty"]=="1wins") 
  table[2,3] <- sum(competoutcome[,"outcome_uncertainty"]=="1wins" )
  table[1,4] <- sum(competoutcome[,"outcome_no_uncertainty"]=="2wins") 
  table[2,4] <- sum(competoutcome[,"outcome_uncertainty"]=="2wins" ) 
  table[1,5] <- sum(competoutcome[,"outcome_no_uncertainty"]=="priority") 
  table[2,5] <- sum(competoutcome[,"outcome_uncertainty"]=="priority" )
  table[1,6] <- sum(competoutcome[,"outcome_no_uncertainty"]=="uncertain") 
  table[2,6] <- sum(competoutcome[,"outcome_uncertainty"]=="uncertain") 
  return(table)
}
tableresults <- matrix(NA,nrow=24,ncol=8)
colnames(tableresults) <- c("Prior","Parameter set","Uncertainty","Coexist","Sp.1 wins","Sp.2 wins","Priority","Uncertain")
tableresults[,"Prior"] <- c(rep(1,8),rep(2,8),rep(3,8))
tableresults[,"Parameter set"] <- rep(rep(1:4, each = 2),3)
tableresults[c(1,2),c(3:ncol(tableresults))] <- getrowtable(competoutcome_par1_priorexp)
tableresults[c(3,4),c(3:ncol(tableresults))] <- getrowtable(competoutcome_par2_priorexp)
tableresults[c(5,6),c(3:ncol(tableresults))] <- getrowtable(competoutcome_par3_priorexp)
tableresults[c(7,8),c(3:ncol(tableresults))] <- getrowtable(competoutcome_par4_priorexp)
print(xtable(tableresults),include.rownames=FALSE)
write.csv(tableresults,file=paste("plots/tableresults_coexistence_count_only",nyears,"years.csv",sep=""))

###Invasion criteria for both species
pdf(file=paste("plots/compare_invasion_count_only",nyears,"years.pdf",sep=""),width=8.6,height=8.6)
par(mfrow=c(2,2),mar=c(2,3,2,2),omi=c(0.1,0,0.5,0))

plot(x='n',ylim=c(0,15),xlim=c(0.5,4.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,inv1_par1_priorexp[4],1.5,inv1_par1_priorexp[3])
points(pch=21,x=1.5,inv1_par1_priorexp[2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,inv1_par1_priorexp[1],col="red",cex=1)
segments(lwd=5,3.5,inv2_par1_priorexp[4],3.5,inv2_par1_priorexp[3])
points(pch=21,x=3.5,inv2_par1_priorexp[2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,inv2_par1_priorexp[1],col="red",cex=1)
abline(h=1)
mtext("A",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topleft',legend="Parameter set 1",bty = "n")

plot(x='n',ylim=c(0,15),xlim=c(0.5,4.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,inv1_par2_priorexp[4],1.5,inv1_par2_priorexp[3])
points(pch=21,x=1.5,inv1_par2_priorexp[2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,inv1_par2_priorexp[1],col="red",cex=1)
segments(lwd=5,3.5,inv2_par2_priorexp[4],3.5,inv2_par2_priorexp[3])
points(pch=21,x=3.5,inv2_par2_priorexp[2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,inv2_par2_priorexp[1],col="red",cex=1)
abline(h=1)
mtext("B",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topleft',legend="Parameter set 2",bty = "n")
mtext("Mean estimated invasion criteria", side = 3, line = 1, outer = TRUE,cex=1.2)

plot(x='n',ylim=c(0,15),xlim=c(0.5,4.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,inv1_par3_priorexp[4],1.5,inv1_par3_priorexp[3])
points(pch=21,x=1.5,inv1_par3_priorexp[2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,inv1_par3_priorexp[1],col="red",cex=1)
segments(lwd=5,3.5,inv2_par3_priorexp[4],3.5,inv2_par3_priorexp[3])
points(pch=21,x=3.5,inv2_par3_priorexp[2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,inv2_par3_priorexp[1],col="red",cex=1)
abline(h=1)
mtext("C",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topleft',legend="Parameter set 3",bty = "n")
mtext(par(las=1),text=c("Species 1","Species 2"),
      at=c(1.5,3.5), side=1,line=1,adj=NA,cex=1,padj=NA)

plot(x='n',ylim=c(0,15),xlim=c(0.5,4.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,inv1_par4_priorexp[4],1.5,inv1_par4_priorexp[3])
points(pch=21,x=1.5,inv1_par4_priorexp[2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,inv1_par4_priorexp[1],col="red",cex=1)
segments(lwd=5,3.5,inv2_par4_priorexp[4],3.5,inv2_par4_priorexp[3])
points(pch=21,x=3.5,inv2_par4_priorexp[2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,inv2_par4_priorexp[1],col="red",cex=1)
abline(h=1)
legend('topleft',legend="Parameter set 4",bty = "n")
mtext(par(las=1),text=c("Species 1","Species 2"),
      at=c(1.5,3.5),line=1)
mtext("D",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',col=c("black",'red'),legend=c("prior 1","true value"),pch=c(21,19))
dev.off()

####Plot estimates alpha interactions (fecundity)
pdf(file=paste("plots/compare_alpha_estimates_count_only",nyears,"years.pdf",sep=""),width=8.6,height=8.6)
par(mfrow=c(2,2),mar=c(2,3,2,2),omi=c(0.1,0,0.5,0))

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,alpha_par1_priorexp[1,1,4],1.5,alpha_par1_priorexp[1,1,3])
points(pch=21,x=1.5,alpha_par1_priorexp[1,1,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,alpha_par1_priorexp[1,1,1],col="red",cex=1)
segments(lwd=5,3.5,alpha_par1_priorexp[2,2,4],3.5,alpha_par1_priorexp[2,2,3])
points(pch=21,x=3.5,alpha_par1_priorexp[2,2,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,alpha_par1_priorexp[2,2,1],col="red",cex=1)
segments(lwd=5,5.5,alpha_par1_priorexp[1,2,4],5.5,alpha_par1_priorexp[1,2,3])
points(pch=21,x=5.5,alpha_par1_priorexp[1,2,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=5.5,alpha_par1_priorexp[1,2,1],col="red",cex=1)
segments(lwd=5,7.5,alpha_par1_priorexp[2,1,4],7.5,alpha_par1_priorexp[2,1,3])
points(pch=21,x=7.5,alpha_par1_priorexp[2,1,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=7.5,alpha_par1_priorexp[2,1,1],col="red",cex=1)
abline(h=0)
mtext("A",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 1",bty = "n")
mtext("Mean estimated intra and inter species interactions on fecundity (alpha)", side = 3, line = 1, outer = TRUE,cex=1.2)

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,alpha_par2_priorexp[1,1,4],1.5,alpha_par2_priorexp[1,1,3])
points(pch=21,x=1.5,alpha_par2_priorexp[1,1,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,alpha_par2_priorexp[1,1,1],col="red",cex=1)
segments(lwd=5,3.5,alpha_par2_priorexp[2,2,4],3.5,alpha_par2_priorexp[2,2,3])
points(pch=21,x=3.5,alpha_par2_priorexp[2,2,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,alpha_par2_priorexp[2,2,1],col="red",cex=1)
segments(lwd=5,5.5,alpha_par2_priorexp[1,2,4],5.5,alpha_par2_priorexp[1,2,3])
points(pch=21,x=5.5,alpha_par2_priorexp[1,2,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=5.5,alpha_par2_priorexp[1,2,1],col="red",cex=1)
segments(lwd=5,7.5,alpha_par2_priorexp[2,1,4],7.5,alpha_par2_priorexp[2,1,3])
points(pch=21,x=7.5,alpha_par2_priorexp[2,1,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=7.5,alpha_par2_priorexp[2,1,1],col="red",cex=1)
abline(h=0)
mtext("B",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 2",bty = "n")

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,alpha_par3_priorexp[1,1,4],1.5,alpha_par3_priorexp[1,1,3])
points(pch=21,x=1.5,alpha_par3_priorexp[1,1,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,alpha_par3_priorexp[1,1,1],col="red",cex=1)
segments(lwd=5,3.5,alpha_par3_priorexp[2,2,4],3.5,alpha_par3_priorexp[2,2,3])
points(pch=21,x=3.5,alpha_par3_priorexp[2,2,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,alpha_par3_priorexp[2,2,1],col="red",cex=1)
segments(lwd=5,5.5,alpha_par3_priorexp[1,2,4],5.5,alpha_par3_priorexp[1,2,3])
points(pch=21,x=5.5,alpha_par3_priorexp[1,2,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=5.5,alpha_par3_priorexp[1,2,1],col="red",cex=1)
segments(lwd=5,7.5,alpha_par3_priorexp[2,1,4],7.5,alpha_par3_priorexp[2,1,3])
points(pch=21,x=7.5,alpha_par3_priorexp[2,1,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=7.5,alpha_par3_priorexp[2,1,1],col="red",cex=1)
abline(h=0)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),side=1,line=1,adj=NA,cex=1,padj=NA)
mtext("C",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 3",bty = "n")

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,alpha_par4_priorexp[1,1,4],1.5,alpha_par4_priorexp[1,1,3])
points(pch=21,x=1.5,alpha_par4_priorexp[1,1,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,alpha_par4_priorexp[1,1,1],col="red",cex=1)
segments(lwd=5,3.5,alpha_par4_priorexp[2,2,4],3.5,alpha_par4_priorexp[2,2,3])
points(pch=21,x=3.5,alpha_par4_priorexp[2,2,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,alpha_par4_priorexp[2,2,1],col="red",cex=1)
segments(lwd=5,5.5,alpha_par4_priorexp[1,2,4],5.5,alpha_par4_priorexp[1,2,3])
points(pch=21,x=5.5,alpha_par4_priorexp[1,2,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=5.5,alpha_par4_priorexp[1,2,1],col="red",cex=1)
segments(lwd=5,7.5,alpha_par4_priorexp[2,1,4],7.5,alpha_par4_priorexp[2,1,3])
points(pch=21,x=7.5,alpha_par4_priorexp[2,1,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=7.5,alpha_par4_priorexp[2,1,1],col="red",cex=1)
abline(h=0)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),line=1)
mtext("D",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 4",bty = "n")
legend('topleft',col=c("black",'red'),legend=c("prior 1","true value"),pch=c(21,19))
dev.off()
####Plot estimates beta interactions (survival)
pdf(file=paste("plots/compare_beta_estimates_count_only",nyears,"years.pdf",sep=""),width=8.6,height=8.6)
par(mfrow=c(2,2),mar=c(2,3,2,2),omi=c(0.1,0,0.5,0))

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,beta_par1_priorexp[1,1,4],1.5,beta_par1_priorexp[1,1,3])
points(pch=21,x=1.5,beta_par1_priorexp[1,1,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,beta_par1_priorexp[1,1,1],col="red",cex=1)
segments(lwd=5,3.5,beta_par1_priorexp[2,2,4],3.5,beta_par1_priorexp[2,2,3])
points(pch=21,x=3.5,beta_par1_priorexp[2,2,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,beta_par1_priorexp[2,2,1],col="red",cex=1)
segments(lwd=5,5.5,beta_par1_priorexp[1,2,4],5.5,beta_par1_priorexp[1,2,3])
points(pch=21,x=5.5,beta_par1_priorexp[1,2,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=5.5,beta_par1_priorexp[1,2,1],col="red",cex=1)
segments(lwd=5,7.5,beta_par1_priorexp[2,1,4],7.5,beta_par1_priorexp[2,1,3])
points(pch=21,x=7.5,beta_par1_priorexp[2,1,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=7.5,beta_par1_priorexp[2,1,1],col="red",cex=1)
abline(h=0)
mtext("A",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 1",bty = "n")
mtext("Mean estimated intra and inter species interactions on survival (beta)", side = 3, line = 1, outer = TRUE,cex=1.2)

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,beta_par2_priorexp[1,1,4],1.5,beta_par2_priorexp[1,1,3])
points(pch=21,x=1.5,beta_par2_priorexp[1,1,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,beta_par2_priorexp[1,1,1],col="red",cex=1)
segments(lwd=5,3.5,beta_par2_priorexp[2,2,4],3.5,beta_par2_priorexp[2,2,3])
points(pch=21,x=3.5,beta_par2_priorexp[2,2,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,beta_par2_priorexp[2,2,1],col="red",cex=1)
segments(lwd=5,5.5,beta_par2_priorexp[1,2,4],5.5,beta_par2_priorexp[1,2,3])
points(pch=21,x=5.5,beta_par2_priorexp[1,2,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=5.5,beta_par2_priorexp[1,2,1],col="red",cex=1)
segments(lwd=5,7.5,beta_par2_priorexp[2,1,4],7.5,beta_par2_priorexp[2,1,3])
points(pch=21,x=7.5,beta_par2_priorexp[2,1,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=7.5,beta_par2_priorexp[2,1,1],col="red",cex=1)
abline(h=0)
mtext("B",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 2",bty = "n")

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,beta_par3_priorexp[1,1,4],1.5,beta_par3_priorexp[1,1,3])
points(pch=21,x=1.5,beta_par3_priorexp[1,1,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,beta_par3_priorexp[1,1,1],col="red",cex=1)
segments(lwd=5,3.5,beta_par3_priorexp[2,2,4],3.5,beta_par3_priorexp[2,2,3])
points(pch=21,x=3.5,beta_par3_priorexp[2,2,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,beta_par3_priorexp[2,2,1],col="red",cex=1)
segments(lwd=5,5.5,beta_par3_priorexp[1,2,4],5.5,beta_par3_priorexp[1,2,3])
points(pch=21,x=5.5,beta_par3_priorexp[1,2,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=5.5,beta_par3_priorexp[1,2,1],col="red",cex=1)
segments(lwd=5,7.5,beta_par3_priorexp[2,1,4],7.5,beta_par3_priorexp[2,1,3])
points(pch=21,x=7.5,beta_par3_priorexp[2,1,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=7.5,beta_par3_priorexp[2,1,1],col="red",cex=1)
abline(h=0)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),side=1,line=1,adj=NA,cex=1,padj=NA)
mtext("C",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 3",bty = "n")

plot(x='n',ylim=c(0,1.2),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,beta_par4_priorexp[1,1,4],1.5,beta_par4_priorexp[1,1,3])
points(pch=21,x=1.5,beta_par4_priorexp[1,1,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=1.5,beta_par4_priorexp[1,1,1],col="red",cex=1)
segments(lwd=5,3.5,beta_par4_priorexp[2,2,4],3.5,beta_par4_priorexp[2,2,3])
points(pch=21,x=3.5,beta_par4_priorexp[2,2,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=3.5,beta_par4_priorexp[2,2,1],col="red",cex=1)
segments(lwd=5,5.5,beta_par4_priorexp[1,2,4],5.5,beta_par4_priorexp[1,2,3])
points(pch=21,x=5.5,beta_par4_priorexp[1,2,2],col="black",bg= "#7fa626",cex=2)
points(pch=19,x=5.5,beta_par4_priorexp[1,2,1],col="red",cex=1)
segments(lwd=5,7.5,beta_par4_priorexp[2,1,4],7.5,beta_par4_priorexp[2,1,3])
points(pch=21,x=7.5,beta_par4_priorexp[2,1,2],col="black",bg="#2997af",cex=2)
points(pch=19,x=7.5,beta_par4_priorexp[2,1,1],col="red",cex=1)
abline(h=0)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),line=1)
mtext("D",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 4",bty = "n")
legend('topleft',col=c("black",'red'),legend=c("prior 1","true value"),pch=c(21,19))
dev.off()

##prior posterior overlap summaries
#### pp overlap alpha interactions (fecundity)
pdf(file=paste("plots/ppoverlap_alpha_countonly",nyears,"years.pdf",sep=""),width=8.6,height=8.6)
par(mfrow=c(2,2),mar=c(2,3,2,2),omi=c(0.1,0,0.5,0))

plot(x='n',ylim=c(0,1),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,quantile(overlap_alpha_par1_priorexp[1,1,],0.975),1.5,quantile(overlap_alpha_par1_priorexp[1,1,],0.025))
points(pch=21,x=1.5,mean(overlap_alpha_par1_priorexp[1,1,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,3.5,quantile(overlap_alpha_par1_priorexp[2,2,],0.975),3.5,quantile(overlap_alpha_par1_priorexp[2,2,],0.025))
points(pch=21,x=3.5,mean(overlap_alpha_par1_priorexp[2,2,]),col="black",bg= "#2997af",cex=2)
segments(lwd=5,5.5,quantile(overlap_alpha_par1_priorexp[1,2,],0.975),5.5,quantile(overlap_alpha_par1_priorexp[1,2,],0.025))
points(pch=21,x=5.5,mean(overlap_alpha_par1_priorexp[1,2,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,7.5,quantile(overlap_alpha_par1_priorexp[2,1,],0.975),7.5,quantile(overlap_alpha_par1_priorexp[2,1,],0.025))
points(pch=21,x=7.5,mean(overlap_alpha_par1_priorexp[2,1,]),col="black",bg= "#2997af",cex=2)
abline(h=0.35,lty=2,col="red")
mtext("A",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 1",bty = "n")
mtext("Prior posterior overlap for intra and inter species interactions on fecundity (alpha)", side = 3, line = 1, outer = TRUE,cex=1.2)

plot(x='n',ylim=c(0,1),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,quantile(overlap_alpha_par2_priorexp[1,1,],0.975),1.5,quantile(overlap_alpha_par2_priorexp[1,1,],0.025))
points(pch=21,x=1.5,mean(overlap_alpha_par2_priorexp[1,1,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,3.5,quantile(overlap_alpha_par2_priorexp[2,2,],0.975),3.5,quantile(overlap_alpha_par2_priorexp[2,2,],0.025))
points(pch=21,x=3.5,mean(overlap_alpha_par2_priorexp[2,2,]),col="black",bg= "#2997af",cex=2)
segments(lwd=5,5.5,quantile(overlap_alpha_par2_priorexp[1,2,],0.975),5.5,quantile(overlap_alpha_par2_priorexp[1,2,],0.025))
points(pch=21,x=5.5,mean(overlap_alpha_par2_priorexp[1,2,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,7.5,quantile(overlap_alpha_par2_priorexp[2,1,],0.975),7.5,quantile(overlap_alpha_par2_priorexp[2,1,],0.025))
points(pch=21,x=7.5,mean(overlap_alpha_par2_priorexp[2,1,]),col="black",bg= "#2997af",cex=2)
abline(h=0.35,lty=2,col="red")
mtext("B",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 2",bty = "n")

plot(x='n',ylim=c(0,1),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,quantile(overlap_alpha_par3_priorexp[1,1,],0.975),1.5,quantile(overlap_alpha_par3_priorexp[1,1,],0.025))
points(pch=21,x=1.5,mean(overlap_alpha_par3_priorexp[1,1,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,3.5,quantile(overlap_alpha_par3_priorexp[2,2,],0.975),3.5,quantile(overlap_alpha_par3_priorexp[2,2,],0.025))
points(pch=21,x=3.5,mean(overlap_alpha_par3_priorexp[2,2,]),col="black",bg= "#2997af",cex=2)
segments(lwd=5,5.5,quantile(overlap_alpha_par3_priorexp[1,2,],0.975),5.5,quantile(overlap_alpha_par3_priorexp[1,2,],0.025))
points(pch=21,x=5.5,mean(overlap_alpha_par3_priorexp[1,2,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,7.5,quantile(overlap_alpha_par3_priorexp[2,1,],0.975),7.5,quantile(overlap_alpha_par3_priorexp[2,1,],0.025))
points(pch=21,x=7.5,mean(overlap_alpha_par3_priorexp[2,1,]),col="black",bg= "#2997af",cex=2)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),side=1,line=1,adj=NA,cex=1,padj=NA)
abline(h=0.35,lty=2,col="red")
mtext("C",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 3",bty = "n")

plot(x='n',ylim=c(0,1),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,quantile(overlap_alpha_par4_priorexp[1,1,],0.975),1.5,quantile(overlap_alpha_par4_priorexp[1,1,],0.025))
points(pch=21,x=1.5,mean(overlap_alpha_par4_priorexp[1,1,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,3.5,quantile(overlap_alpha_par4_priorexp[2,2,],0.975),3.5,quantile(overlap_alpha_par4_priorexp[2,2,],0.025))
points(pch=21,x=3.5,mean(overlap_alpha_par4_priorexp[2,2,]),col="black",bg= "#2997af",cex=2)
segments(lwd=5,5.5,quantile(overlap_alpha_par4_priorexp[1,2,],0.975),5.5,quantile(overlap_alpha_par4_priorexp[1,2,],0.025))
points(pch=21,x=5.5,mean(overlap_alpha_par4_priorexp[1,2,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,7.5,quantile(overlap_alpha_par4_priorexp[2,1,],0.975),7.5,quantile(overlap_alpha_par4_priorexp[2,1,],0.025))
points(pch=21,x=7.5,mean(overlap_alpha_par4_priorexp[2,1,]),col="black",bg= "#2997af",cex=2)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),line=1)
abline(h=0.35,lty=2,col="red")
mtext("D",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 4",bty = "n")
dev.off()
#### Figure pp overlap beta interactions (survival)
pdf(file=paste("plots/ppoverlap_beta_count_only",nyears,"years.pdf",sep=""),width=8.6,height=8.6)
par(mfrow=c(2,2),mar=c(2,3,2,2),omi=c(0.1,0,0.5,0))

plot(x='n',ylim=c(0,1),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,quantile(overlap_beta_par1_priorexp[1,1,],0.975),1.5,quantile(overlap_beta_par1_priorexp[1,1,],0.025))
points(pch=21,x=1.5,mean(overlap_beta_par1_priorexp[1,1,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,3.5,quantile(overlap_beta_par1_priorexp[2,2,],0.975),3.5,quantile(overlap_beta_par1_priorexp[2,2,],0.025))
points(pch=21,x=3.5,mean(overlap_beta_par1_priorexp[2,2,]),col="black",bg= "#2997af",cex=2)
segments(lwd=5,5.5,quantile(overlap_beta_par1_priorexp[1,2,],0.975),5.5,quantile(overlap_beta_par1_priorexp[1,2,],0.025))
points(pch=21,x=5.5,mean(overlap_beta_par1_priorexp[1,2,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,7.5,quantile(overlap_beta_par1_priorexp[2,1,],0.975),7.5,quantile(overlap_beta_par1_priorexp[2,1,],0.025))
points(pch=21,x=7.5,mean(overlap_beta_par1_priorexp[2,1,]),col="black",bg= "#2997af",cex=2)
abline(h=0.35,lty=2,col="red")
mtext("A",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 1",bty = "n")
mtext("Prior posterior overlap for intra and inter species interactions on survival (beta)", side = 3, line = 1, outer = TRUE,cex=1.2)

plot(x='n',ylim=c(0,1),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,quantile(overlap_beta_par2_priorexp[1,1,],0.975),1.5,quantile(overlap_beta_par2_priorexp[1,1,],0.025))
points(pch=21,x=1.5,mean(overlap_beta_par2_priorexp[1,1,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,3.5,quantile(overlap_beta_par2_priorexp[2,2,],0.975),3.5,quantile(overlap_beta_par2_priorexp[2,2,],0.025))
points(pch=21,x=3.5,mean(overlap_beta_par2_priorexp[2,2,]),col="black",bg= "#2997af",cex=2)
segments(lwd=5,5.5,quantile(overlap_beta_par2_priorexp[1,2,],0.975),5.5,quantile(overlap_beta_par2_priorexp[1,2,],0.025))
points(pch=21,x=5.5,mean(overlap_beta_par2_priorexp[1,2,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,7.5,quantile(overlap_beta_par2_priorexp[2,1,],0.975),7.5,quantile(overlap_beta_par2_priorexp[2,1,],0.025))
points(pch=21,x=7.5,mean(overlap_beta_par2_priorexp[2,1,]),col="black",bg= "#2997af",cex=2)
abline(h=0.35,lty=2,col="red")
mtext("B",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 2",bty = "n")

plot(x='n',ylim=c(0,1),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,quantile(overlap_beta_par3_priorexp[1,1,],0.975),1.5,quantile(overlap_beta_par3_priorexp[1,1,],0.025))
points(pch=21,x=1.5,mean(overlap_beta_par3_priorexp[1,1,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,3.5,quantile(overlap_beta_par3_priorexp[2,2,],0.975),3.5,quantile(overlap_beta_par3_priorexp[2,2,],0.025))
points(pch=21,x=3.5,mean(overlap_beta_par3_priorexp[2,2,]),col="black",bg= "#2997af",cex=2)
segments(lwd=5,5.5,quantile(overlap_beta_par3_priorexp[1,2,],0.975),5.5,quantile(overlap_beta_par3_priorexp[1,2,],0.025))
points(pch=21,x=5.5,mean(overlap_beta_par3_priorexp[1,2,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,7.5,quantile(overlap_beta_par3_priorexp[2,1,],0.975),7.5,quantile(overlap_beta_par3_priorexp[2,1,],0.025))
points(pch=21,x=7.5,mean(overlap_beta_par3_priorexp[2,1,]),col="black",bg= "#2997af",cex=2)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),side=1,line=1,adj=NA,cex=1,padj=NA)
abline(h=0.35,lty=2,col="red")
mtext("C",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 3",bty = "n")

plot(x='n',ylim=c(0,1),xlim=c(0.5,8.5),pch=16,xaxt='n',xlab='',ylab='')
segments(lwd=5,1.5,quantile(overlap_beta_par4_priorexp[1,1,],0.975),1.5,quantile(overlap_beta_par4_priorexp[1,1,],0.025))
points(pch=21,x=1.5,mean(overlap_beta_par4_priorexp[1,1,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,3.5,quantile(overlap_beta_par4_priorexp[2,2,],0.975),3.5,quantile(overlap_beta_par4_priorexp[2,2,],0.025))
points(pch=21,x=3.5,mean(overlap_beta_par4_priorexp[2,2,]),col="black",bg= "#2997af",cex=2)
segments(lwd=5,5.5,quantile(overlap_beta_par4_priorexp[1,2,],0.975),5.5,quantile(overlap_beta_par4_priorexp[1,2,],0.025))
points(pch=21,x=5.5,mean(overlap_beta_par4_priorexp[1,2,]),col="black",bg= "#7fa626",cex=2)
segments(lwd=5,7.5,quantile(overlap_beta_par4_priorexp[2,1,],0.975),7.5,quantile(overlap_beta_par4_priorexp[2,1,],0.025))
points(pch=21,x=7.5,mean(overlap_beta_par4_priorexp[2,1,]),col="black",bg= "#2997af",cex=2)
mtext(par(las=1),text=c("Sp.1/1","Sp.2/2","Sp.1/2","Sp.2/1"),
      at=c(1.5,3.5,5.5,7.5),line=1)
abline(h=0.35,lty=2,col="red")
mtext("D",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
legend('topright',legend="Parameter set 4",bty = "n")
dev.off()
sessionInfo()