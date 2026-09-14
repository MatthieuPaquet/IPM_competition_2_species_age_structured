
PRIOR <- "EXP"
#PRIOR <- "LOGLOW"
#PRIOR <- "LOGHIGH"
if (PRIOR == "EXP") {
  ddpriors <- "ddpriorexp"
} else {
  if (PRIOR == "LOGLOW") {
    ddpriors <- "ddpriorlognormlow"} 
  else {
    if (PRIOR == "LOGHIGH") {
      ddpriors <- "ddpriorlognormhigh"
    }}}
###load summaries of parameter values
load(paste0("data/summary_data_abundances1",ddpriors,".Rdata"))
nyears <- dim(summary_N1j)[2]
N1j_par1 <- summary_N1j
N1a_par1 <- summary_N1a
N2j_par1 <- summary_N2j
N2a_par1 <- summary_N2a
remove(summary_N1j,summary_N1a,summary_N2j,summary_N2a)
load(paste0("data/summary_data_abundances2",ddpriors,".Rdata"))
N1j_par2 <- summary_N1j
N1a_par2 <- summary_N1a
N2j_par2 <- summary_N2j
N2a_par2 <- summary_N2a
remove(summary_N1j,summary_N1a,summary_N2j,summary_N2a)
load(paste0("data/summary_data_abundances3",ddpriors,".Rdata"))
N1j_par3 <- summary_N1j
N1a_par3 <- summary_N1a
N2j_par3 <- summary_N2j
N2a_par3 <- summary_N2a
remove(summary_N1j,summary_N1a,summary_N2j,summary_N2a)
load(paste0("data/summary_data_abundances4",ddpriors,".Rdata"))
N1j_par4 <- summary_N1j
N1a_par4 <- summary_N1a
N2j_par4 <- summary_N2j
N2a_par4 <- summary_N2a
remove(summary_N1j,summary_N1a,summary_N2j,summary_N2a)
dimnames(N1j_par1)[[3]]
#[1] "simul. value" "obs. value"   "est. mean"    "2.5%"         "97.5%"        "coverage 95%"
pdf(file=paste0("plots/compare_timeseries_",ddpriors,".pdf"),width=8.6,height=8.6)
par(mfrow=c(2,2))
plot(1:nyears, N1j_par1[1,,3], type='l', lwd=3, ylim=c(0,300), #estimated means
     col='#7fa626', ylab='population size', xlab='years')
polygon(x = c(1:nyears,nyears:1), y = c(N1j_par1[1,,4], N1j_par1[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N1a_par1[1,,4], N1a_par1[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2j_par1[1,,4], N2j_par1[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2a_par1[1,,4], N2a_par1[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
lines(1:nyears, N1j_par1[1,,3], type='l', lwd=3, col='#7fa626')
lines(1:nyears, N1a_par1[1,,3], type='l', lwd=3, col='#2d5f17')
lines(1:nyears,  N2j_par1[1,,3], type='l', lwd=3, col='#2997af')
lines(1:nyears, N2a_par1[1,,3], type='l', lwd=3, col='#085a6b')
lines(1:nyears, N1j_par1[1,,2], type='p', lwd=3, col='#7fa626')
lines(1:nyears, N1a_par1[1,,2], type='p', lwd=3, col='#2d5f17')
lines(1:nyears, N2j_par1[1,,2], type='p', lwd=3, col='#2997af')
lines(1:nyears, N2a_par1[1,,2], type='p', lwd=3, col='#085a6b')
lines(1:nyears, N1j_par1[1,,1], type='p',pch=20, lwd=3, col='#7fa626')
lines(1:nyears, N1a_par1[1,,1], type='p',pch=20, lwd=3, col='#2d5f17')
lines(1:nyears, N2j_par1[1,,1], type='p',pch=20, lwd=3, col='#2997af')
lines(1:nyears, N2a_par1[1,,1], type='p',pch=20, lwd=3, col='#085a6b')
abline(h=0)
legend('topleft',legend="Parameter set 1",bty = "n")
mtext("A",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
plot(1:nyears, N1j_par2[1,,3], type='l', lwd=3, ylim=c(0,300), #estimated means
     col='#7fa626', ylab='population size', xlab='years')
polygon(x = c(1:nyears,nyears:1), y = c(N1j_par2[1,,4], N1j_par2[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N1a_par2[1,,4], N1a_par2[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2j_par2[1,,4], N2j_par2[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2a_par2[1,,4], N2a_par2[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
lines(1:nyears, N1j_par2[1,,3], type='l', lwd=3, col='#7fa626')
lines(1:nyears, N1a_par2[1,,3], type='l', lwd=3, col='#2d5f17')
lines(1:nyears,  N2j_par2[1,,3], type='l', lwd=3, col='#2997af')
lines(1:nyears, N2a_par2[1,,3], type='l', lwd=3, col='#085a6b')
lines(1:nyears, N1j_par2[1,,2], type='p', lwd=3, col='#7fa626')
lines(1:nyears, N1a_par2[1,,2], type='p', lwd=3, col='#2d5f17')
lines(1:nyears, N2j_par2[1,,2], type='p', lwd=3, col='#2997af')
lines(1:nyears, N2a_par2[1,,2], type='p', lwd=3, col='#085a6b')
lines(1:nyears, N1j_par2[1,,1], type='p',pch=20, lwd=3, col='#7fa626')
lines(1:nyears, N1a_par2[1,,1], type='p',pch=20, lwd=3, col='#2d5f17')
lines(1:nyears, N2j_par2[1,,1], type='p',pch=20, lwd=3, col='#2997af')
lines(1:nyears, N2a_par2[1,,1], type='p',pch=20, lwd=3, col='#085a6b')
abline(h=0)
legend('topleft',legend="Parameter set 2",bty = "n")
mtext("B",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
plot(1:nyears, N1j_par3[1,,3], type='l', lwd=3, ylim=c(0,300), #estimated means
     col='#7fa626', ylab='population size', xlab='years')
polygon(x = c(1:nyears,nyears:1), y = c(N1j_par3[1,,4], N1j_par3[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N1a_par3[1,,4], N1a_par3[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2j_par3[1,,4], N2j_par3[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2a_par3[1,,4], N2a_par3[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
lines(1:nyears, N1j_par3[1,,3], type='l', lwd=3, col='#7fa626')
lines(1:nyears, N1a_par3[1,,3], type='l', lwd=3, col='#2d5f17')
lines(1:nyears,  N2j_par3[1,,3], type='l', lwd=3, col='#2997af')
lines(1:nyears, N2a_par3[1,,3], type='l', lwd=3, col='#085a6b')
lines(1:nyears, N1j_par3[1,,2], type='p', lwd=3, col='#7fa626')
lines(1:nyears, N1a_par3[1,,2], type='p', lwd=3, col='#2d5f17')
lines(1:nyears, N2j_par3[1,,2], type='p', lwd=3, col='#2997af')
lines(1:nyears, N2a_par3[1,,2], type='p', lwd=3, col='#085a6b')
lines(1:nyears, N1j_par3[1,,1], type='p',pch=20, lwd=3, col='#7fa626')
lines(1:nyears, N1a_par3[1,,1], type='p',pch=20, lwd=3, col='#2d5f17')
lines(1:nyears, N2j_par3[1,,1], type='p',pch=20, lwd=3, col='#2997af')
lines(1:nyears, N2a_par3[1,,1], type='p',pch=20, lwd=3, col='#085a6b')
abline(h=0)
legend('topleft',legend="Parameter set 3",bty = "n")
mtext("C",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
plot(1:nyears, N1j_par4[1,,3], type='l', lwd=3, ylim=c(0,300), #estimated means
     col='#7fa626', ylab='population size', xlab='years')
polygon(x = c(1:nyears,nyears:1), y = c(N1j_par4[1,,4], N1j_par4[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N1a_par4[1,,4], N1a_par4[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2j_par4[1,,4], N2j_par4[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2a_par4[1,,4], N2a_par4[1,nyears:1,5]),col = rgb(0.9,0.9,0.9,0.8), border = NA)
lines(1:nyears, N1j_par4[1,,3], type='l', lwd=3, col='#7fa626')
lines(1:nyears, N1a_par4[1,,3], type='l', lwd=3, col='#2d5f17')
lines(1:nyears,  N2j_par4[1,,3], type='l', lwd=3, col='#2997af')
lines(1:nyears, N2a_par4[1,,3], type='l', lwd=3, col='#085a6b')
lines(1:nyears, N1j_par4[1,,2], type='p', lwd=3, col='#7fa626')
lines(1:nyears, N1a_par4[1,,2], type='p', lwd=3, col='#2d5f17')
lines(1:nyears, N2j_par4[1,,2], type='p', lwd=3, col='#2997af')
lines(1:nyears, N2a_par4[1,,2], type='p', lwd=3, col='#085a6b')
lines(1:nyears, N1j_par4[1,,1], type='p',pch=20, lwd=3, col='#7fa626')
lines(1:nyears, N1a_par4[1,,1], type='p',pch=20, lwd=3, col='#2d5f17')
lines(1:nyears, N2j_par4[1,,1], type='p',pch=20, lwd=3, col='#2997af')
lines(1:nyears, N2a_par4[1,,1], type='p',pch=20, lwd=3, col='#085a6b')
abline(h=0)
legend('topleft',legend="Parameter set 4",bty = "n")
legend('topright',col=c('#7fa626','#2d5f17','#2997af','#085a6b'),legend=c("juveniles sp.1","adults sp.1","juveniles sp.2","adults sp.2"),lty=1,lwd=3)
mtext("D",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
dev.off()
#zoom in figures for adult abundances
pdf(file=paste0("plots/compare_timeseries_adults_",ddpriors,".pdf"),width=8.6,height=8.6)
par(mfrow=c(2,2))
plot(1:nyears, N1a_par1[1,,3], type='l', lwd=3, ylim=c(0,110), #estimated means
     col='#2d5f17', ylab='population size', xlab='years')
polygon(x = c(1:nyears,nyears:1), y = c(N1a_par1[1,,4], N1a_par1[1,nyears:1,5]),col = rgb(0.7,0.7,0.7,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2a_par1[1,,4], N2a_par1[1,nyears:1,5]),col = rgb(0.7,0.7,0.7,0.8), border = NA)
lines(1:nyears, N1a_par1[1,,3], type='l', lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par1[1,,3], type='l', lwd=3, col='#085a6b')
lines(1:nyears, N1a_par1[1,,2], type='p', lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par1[1,,2], type='p', lwd=3, col='#085a6b')
lines(1:nyears, N1a_par1[1,,1], type='p',pch=20, lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par1[1,,1], type='p',pch=20, lwd=3, col='#085a6b')
abline(h=0)
legend('topleft',legend="Parameter set 1",bty = "n")
mtext("A",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
plot(1:nyears, N1a_par2[1,,3], type='l', lwd=3, ylim=c(0,110), #estimated means
     col='#2d5f17', ylab='population size', xlab='years')
polygon(x = c(1:nyears,nyears:1), y = c(N1a_par2[1,,4], N1a_par2[1,nyears:1,5]),col = rgb(0.7,0.7,0.7,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2a_par2[1,,4], N2a_par2[1,nyears:1,5]),col = rgb(0.7,0.7,0.7,0.8), border = NA)
lines(1:nyears, N1a_par2[1,,3], type='l', lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par2[1,,3], type='l', lwd=3, col='#085a6b')
lines(1:nyears, N1a_par2[1,,2], type='p', lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par2[1,,2], type='p', lwd=3, col='#085a6b')
lines(1:nyears, N1a_par2[1,,1], type='p',pch=20, lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par2[1,,1], type='p',pch=20, lwd=3, col='#085a6b')
abline(h=0)
legend('topleft',legend="Parameter set 2",bty = "n")
mtext("B",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
plot(1:nyears, N1a_par3[1,,3], type='l', lwd=3, ylim=c(0,110), #estimated means
     col='#2d5f17', ylab='population size', xlab='years')
polygon(x = c(1:nyears,nyears:1), y = c(N1a_par3[1,,4], N1a_par3[1,nyears:1,5]),col = rgb(0.7,0.7,0.7,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2a_par3[1,,4], N2a_par3[1,nyears:1,5]),col = rgb(0.7,0.7,0.7,0.8), border = NA)
lines(1:nyears, N1a_par3[1,,3], type='l', lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par3[1,,3], type='l', lwd=3, col='#085a6b')
lines(1:nyears, N1a_par3[1,,2], type='p', lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par3[1,,2], type='p', lwd=3, col='#085a6b')
lines(1:nyears, N1a_par3[1,,1], type='p',pch=20, lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par3[1,,1], type='p',pch=20, lwd=3, col='#085a6b')
abline(h=0)
legend('topleft',legend="Parameter set 3",bty = "n")
mtext("C",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
plot(1:nyears, N1a_par4[1,,3], type='l', lwd=3, ylim=c(0,110), #estimated means
     col='#2d5f17', ylab='population size', xlab='years')
polygon(x = c(1:nyears,nyears:1), y = c(N1a_par4[1,,4], N1a_par4[1,nyears:1,5]),col = rgb(0.7,0.7,0.7,0.8), border = NA)
polygon(x = c(1:nyears,nyears:1), y = c(N2a_par4[1,,4], N2a_par4[1,nyears:1,5]),col = rgb(0.7,0.7,0.7,0.8), border = NA)
lines(1:nyears, N1a_par4[1,,3], type='l', lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par4[1,,3], type='l', lwd=3, col='#085a6b')
lines(1:nyears, N1a_par4[1,,2], type='p', lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par4[1,,2], type='p', lwd=3, col='#085a6b')
lines(1:nyears, N1a_par4[1,,1], type='p',pch=20, lwd=3, col='#2d5f17')
lines(1:nyears, N2a_par4[1,,1], type='p',pch=20, lwd=3, col='#085a6b')
abline(h=0)
legend('topleft',legend="Parameter set 4",bty = "n")
legend('topright',col=c('#2d5f17','#085a6b'),legend=c("adults sp.1","adults sp.2"),lty=1,lwd=3)
mtext("D",side = 3, adj = 0.05, line = 1,cex=1.5,padj = 0.5)
dev.off()
#mean coverages
mean(N1j_par1[,,6])
mean(N1a_par1[,,6])
mean(N2j_par1[,,6])
mean(N2a_par1[,,6])
mean(N1j_par2[,,6])
mean(N1a_par2[,,6])
mean(N2j_par2[,,6])
mean(N2a_par2[,,6])
mean(N1j_par3[,,6])
mean(N1a_par3[,,6])
mean(N2j_par3[,,6])
mean(N2a_par3[,,6])
mean(N1j_par4[,,6])
mean(N1a_par4[,,6])
mean(N2j_par4[,,6])
mean(N2a_par4[,,6])