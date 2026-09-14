library(coda)
#parameter set
parameterset <- 1
samplers <- "AF_slice"
#samplers <- "defaultsamplers"
#samplers <- "RW_block"
#Use exponential or lognormal priors for density dependent slope parameters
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
#sample sizes
nyears <- 30
nmarked <- 100
nnests <- 50
load(file = paste("data/data_coexistence_model_param",parameterset,samplers,nmarked,"juvmarked",nnests,"nests",nyears,"nyears",ddpriors,".Rdata",sep=""))
list2env(paramvalues,.GlobalEnv)
#If want some plots that takes time to run
n.simul <- length(list.samples)
n.param <- dim(list.samples[[1]]$chain1)[2]
n.years <- length(list.simul[[1]]$N1a)

gelman.table <- matrix(NA,n.simul,n.param)
effective.size <- matrix(NA,n.simul,n.param)
for(s in 1:n.simul){
  for(i in 1:n.param){
    gelman.table[s,i] <- gelman.diag(list(as.mcmc(list.samples[[s]]$chain2[,i]),
                                          as.mcmc(list.samples[[s]]$chain1[,i])))$psrf[1,2]
    effective.size[s,i] <- effectiveSize(list(as.mcmc(list.samples[[s]]$chain2[,i]),
                                              as.mcmc(list.samples[[s]]$chain1[,i])))
  }#i
}#s
colnames(gelman.table) <- colnames( effective.size)<-names(list.samples[[1]]$chain1[1,])
#select subset for which "alpha" parameters (i.e., on the density dependent functions)
#converged and mix OK (based on gelman diagnostic and effective sample size)
gelman.table.alphas<-gelman.table[,c("alphs[1, 1]", "alphs[2, 1]", "alphs[1, 2]", "alphs[2, 2]",
                                     "betas[1, 1]", "betas[2, 1]", "betas[1, 2]", "betas[2, 2]",
                                     "fert1","fert2","phi1","phi2")]
effective.size<-effective.size[,c("alphs[1, 1]", "alphs[2, 1]", "alphs[1, 2]", "alphs[2, 2]",
                                  "betas[1, 1]", "betas[2, 1]", "betas[1, 2]", "betas[2, 2]",
                                  "fert1","fert2","phi1","phi2")]
max(gelman.table.alphas)
incl <- which(gelman.table.alphas[,"alphs[1, 1]"]<1.1&
                gelman.table.alphas[,"alphs[2, 1]"]<1.1&
                gelman.table.alphas[,"alphs[1, 2]"]<1.1&
                gelman.table.alphas[,"alphs[2, 2]"]<1.1&
                gelman.table.alphas[,"betas[1, 1]"]<1.1&
                gelman.table.alphas[,"betas[2, 1]"]<1.1&
                gelman.table.alphas[,"betas[1, 2]"]<1.1&
                gelman.table.alphas[,"betas[2, 2]"]<1.1&
                gelman.table.alphas[,"fert1"]<1.1&
                gelman.table.alphas[,"fert2"]<1.1&
                gelman.table.alphas[,"phi1"]<1.1&
                gelman.table.alphas[,"phi2"]<1.1&
                effective.size[,"alphs[1, 1]"]>50&
                effective.size[,"alphs[2, 1]"]>50&
                effective.size[,"alphs[1, 2]"]>50&
                effective.size[,"alphs[2, 2]"]>50&
                effective.size[,"betas[1, 1]"]>50&
                effective.size[,"betas[2, 1]"]>50&
                effective.size[,"betas[1, 2]"]>50&
                effective.size[,"betas[2, 2]"]>50&
                effective.size[,"fert1"]>50&
                effective.size[,"fert2"]>50&
                effective.size[,"phi1"]>50&
                effective.size[,"phi2"]>50)
length(incl)
x <- list()
for (i in 1:length(list.samples)) {
  x[[i]] <- rbind(list.samples[[i]]$chain1,list.samples[[i]]$chain2)
}#i
list.samples.converg <- x[incl]
list.simul <- list.simul[incl]
n.simul.conv <- length(list.samples.converg)
n.samples <- nrow(list.samples.converg[[1]])
n.param <- length( list.samples.converg[[1]][1,])
#these are to plot estimated yearly abundances and demographic rates 
N1jest <- array(NA,dim=c(n.simul.conv,n.years,n.samples))
N1aest <- array(NA,dim=c(n.simul.conv,n.years,n.samples))
N2jest <- array(NA,dim=c(n.simul.conv,n.years,n.samples))
N2aest <- array(NA,dim=c(n.simul.conv,n.years,n.samples))
for (s in 1:n.simul.conv) {
  for (i in 1:n.samples) {
    mcmc<-list.samples.converg[[s]][i,]
    N1jest[s,,i] = mcmc[grep('^N1j\\[', names(mcmc))]
    N1aest[s,,i] = mcmc[grep('^N1a\\[', names(mcmc))]
    N2jest[s,,i] = mcmc[grep('^N2j\\[', names(mcmc))]
    N2aest[s,,i] = mcmc[grep('^N2a\\[', names(mcmc))]
  }#i
}#s
getestimates <- function(param,trueval,obsval) {
  estimates <- numeric(6)
  estimates[1] <- trueval
  estimates[2] <- obsval
  estimates[3] <- mean(param)
  estimates[4] <- quantile(param,0.025)
  estimates[5] <- quantile(param,0.975)
  estimates[6] <- ifelse(quantile(param,0.025) < trueval&trueval < quantile(param,0.975),1,0)
  return(estimates)
}
summary_N1j <- array(NA,dim=c(n.simul.conv,n.years,6))
summary_N1a <- array(NA,dim=c(n.simul.conv,n.years,6))
summary_N2j <- array(NA,dim=c(n.simul.conv,n.years,6))
summary_N2a <- array(NA,dim=c(n.simul.conv,n.years,6))
dimnames(summary_N1j)[[3]] <- c("simul. value","obs. value","est. mean","2.5%","97.5%","coverage 95%")
dimnames(summary_N1a)[[3]] <- c("simul. value","obs. value","est. mean","2.5%","97.5%","coverage 95%")
dimnames(summary_N2j)[[3]] <- c("simul. value","obs. value","est. mean","2.5%","97.5%","coverage 95%")
dimnames(summary_N2a)[[3]] <- c("simul. value","obs. value","est. mean","2.5%","97.5%","coverage 95%")
for (t in 1:n.years){
  for (s in 1:n.simul.conv) {
    summary_N1j[s,t,] <- getestimates(N1jest[s,t,],list.simul[[s]]$N1j[t],list.simul[[s]]$N1jobs[t])
    summary_N1a[s,t,] <- getestimates(N1aest[s,t,],list.simul[[s]]$N1a[t],list.simul[[s]]$N1aobs[t])
    summary_N2j[s,t,] <- getestimates(N2jest[s,t,],list.simul[[s]]$N2j[t],list.simul[[s]]$N2jobs[t])
    summary_N2a[s,t,] <- getestimates(N2aest[s,t,],list.simul[[s]]$N2a[t],list.simul[[s]]$N2aobs[t])
}}
save(summary_N1j, summary_N1a, summary_N2j, summary_N2a,
     file = paste0("data/summary_data_abundances",parameterset,ddpriors,".Rdata"))
