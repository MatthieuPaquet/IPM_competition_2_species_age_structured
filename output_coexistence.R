library(coda)
library(viridis)
library(scatterplot3d) 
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
#select subset for which parameters on the density dependent functions
#converged and mix OK (based on Gelman diagnostic and effective sample size)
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
#extract estimated parameter values from MCMC samples
n.simul.conv <- length(list.samples.converg)
n.samples <- nrow(list.samples.converg[[1]])
n.param <- length( list.samples.converg[[1]][1,])
alpha11est <- alpha12est <- alpha21est <- alpha22est <-
  betas11est <- betas12est <- betas21est <- betas22est <-
  fert1est <- fert2est <- phi1est <- phi2est <- s1aest <- s2aest <- 
  p1est <- p2est <- 
  matrix(NA,n.simul.conv,n.samples)
N1jest <- array(NA,dim=c(n.simul.conv,n.years,n.samples))
N1aest <- array(NA,dim=c(n.simul.conv,n.years,n.samples))
N2jest <- array(NA,dim=c(n.simul.conv,n.years,n.samples))
N2aest <- array(NA,dim=c(n.simul.conv,n.years,n.samples))

for (s in 1:n.simul.conv) {
  for (i in 1:n.samples) {
    mcmc<-list.samples.converg[[s]][i,]
    alpha11est[s,i] = mcmc['alphs[1, 1]']
    alpha21est[s,i] = mcmc['alphs[2, 1]']
    alpha12est[s,i] = mcmc['alphs[1, 2]']
    alpha22est[s,i] = mcmc['alphs[2, 2]']
    betas11est[s,i] = mcmc['betas[1, 1]']
    betas21est[s,i] = mcmc['betas[2, 1]']
    betas12est[s,i] = mcmc['betas[1, 2]']
    betas22est[s,i] = mcmc['betas[2, 2]']
    fert1est[s,i] = mcmc['fert1']
    fert2est[s,i] = mcmc['fert2']
    phi1est[s,i] = mcmc['phi1']
    phi2est[s,i] = mcmc['phi2']
    s1aest[s,i] = mcmc['s1a']
    s2aest[s,i] = mcmc['s2a']
    p1est[s,i] = mcmc['p1']
    p2est[s,i] = mcmc['p2']
    N1jest[s,,i] = mcmc[grep('^N1j\\[', names(mcmc))]
    N1aest[s,,i] = mcmc[grep('^N1a\\[', names(mcmc))]
    N2jest[s,,i] = mcmc[grep('^N2j\\[', names(mcmc))]
    N2aest[s,,i] = mcmc[grep('^N2a\\[', names(mcmc))]
  }#i
}#s

# CALCULATE THE INVASION CRITERIAS FROM THE TRUE PARAMETER VALUES
#note that since gamma (stage transition probability) is set to 1, C=0
D1 <- (fert1 * phi1) / (1 - s1a)
D2 <- (fert2 * phi2) / (1 - s2a)
n1astarsingle <- ((- alphs[1,1] - betas[1,1]) + sqrt( (alphs[1,1] + betas[1,1])^2 -
                                                        4 * alphs[1,1] * betas[1,1] *
                                                        (-D1 + 1))) / (2 * alphs[1,1] * betas[1,1])
n2astarsingle <- ((- alphs[2,2] - betas[2,2]) + sqrt( (alphs[2,2] + betas[2,2])^2 -
                                                        4 * alphs[2,2] * betas[2,2] *
                                                        (-D2 + 1))) / (2 * alphs[2,2] * betas[2,2])
inv1 <- D1 / ((1 + betas[1,2] * n2astarsingle) * (1 + alphs[1,2] * n2astarsingle))
inv2 <- D2 / ((1 + betas[2,1] * n1astarsingle) * (1 + alphs[2,1] * n1astarsingle))
#estimate invasion criteria
D1est <- (fert1est * phi1est) / (1 - s1aest)
D2est <- (fert2est * phi2est) / (1 - s2aest)
n1astarsingleest <- ((- alpha11est - betas11est) + sqrt( (alpha11est + betas11est)^2 -
                                                           4 * alpha11est * betas11est *
                                                           (-D1est +1))) / (2 * alpha11est * betas11est)
n2astarsingleest <- ((- alpha22est - betas22est) + sqrt( (alpha22est + betas22est)^2 -
                                                           4 * alpha22est * betas22est *
                                                           (-D2est +1))) / (2 * alpha22est * betas22est)
inv1est <- D1est / ((1 + betas12est * n2astarsingleest) * (1 + alpha12est * n2astarsingleest))
inv2est <- D2est / ((1 + betas21est * n1astarsingleest) * (1 + alpha21est * n1astarsingleest))

#Fujiwara criteria for fecundity and survival to check coexistence outcomes
#simplified since gamma=1
#compute true values
f1 <- (1 / phi1) * (1 - s1a)
f2 <- (1 / phi2) * (1-  s2a)
Rf1 <- (fert1 / f1) - 1
Rf2 <- (fert2 / f2) - 1
Ralpha1 <- (Rf1 / Rf2) * (alphs[2,2] / alphs[1,2])
Ralpha2 <- (Rf2 / Rf1) * (alphs[1,1] / alphs[2,1])
Ralpha1
Ralpha2
s1 <- (1 - s1a) / fert1
s2 <- (1 - s2a) / fert2
Rs1 <- (phi1 / s1) - 1
Rs2 <- (phi2 / s2) - 1
Rbeta1 <- (Rs1/Rs2) * (betas[2,2] / betas[1,2])
Rbeta2 <- (Rs2/Rs1) * (betas[1,1] / betas[2,1])
Rbeta1
Rbeta2
#compute posterior (estimated) values
f1est <- (1 / phi1est) * (1 - s1aest)
f2est <- (1 / phi2est) * (1 - s2aest)
Rf1est <- (fert1est / f1est) - 1
Rf2est <- (fert2est / f2est) - 1
Ralpha1est <- (Rf1est / Rf2est) * (alpha22est / alpha12est)
Ralpha2est <- (Rf2est / Rf1est) * (alpha11est / alpha21est)

s1est <- (1 - s1aest) / fert1est
s2est <- (1 - s2aest) / fert2est
Rs1est <- (phi1est / s1est) - 1
Rs2est <- (phi2est / s2est) - 1
Rbeta1est <- (Rs1est / Rs2est) * (betas22est / betas12est)
Rbeta2est <- (Rs2est / Rs1est) * (betas11est / betas21est)

##some prior posterior overlaps
#==========================================================
# R code adapted from Book Parameter Redundancy and Identifiability
# by Diana J. Cole
# R code is for Immigration Integrated Model
# Section 9.2.2
#==========================================================
overlap <- function(data,prior,minv,maxv,freqv,xlabel,truevalue) {
  # OVERLAP calculates the proportion overlap between the
  # prior and posterior using a kernel density to approximate
  # posterior
  # Also plots a graph of prior and posterior
  # 'data' contains the posterior chain
  # 'prior' contains a vector of prior values evaluated at same interval
  # as 'minv', 'maxv' and 'freqv' values given
  
  k1 <- 0.9 # Controls the smoothness of the kernel
  
  x <- seq(minv,maxv,freqv)
  nn <- length(x)
  fK <- c(rep(0,nn))
  
  overlap<-0
  for (i in 1:nn) {
    fK[i]<-kernel(x[i],data,k1)
    if (fK[i]<prior[i]){
      overlap<-overlap+fK[i]*freqv
    }
    else {
      overlap=overlap+prior[i]*freqv
    }
  }
  
  plot(x,fK,type = "l",ylab="f",xlab=xlabel)
  lines(x,prior,lty=2)
  abline(v=truevalue)#added
  return(overlap)
}


kernel <- function(y,data,k1) {
  # KERNEL Calculates a kernel density estimate for a sample in 'data'.
  #   'y' is the value at which we want the kernel estimate.
  #   'k1' can be chosen to vary the amount of smoothing;
  #   Calls the function DELTA.
  
  n <- length(data)
  h <- k1*min(sd(data),IQR(data)/1.34)/n^0.2	

  z <- 0
  for (i in 1:n ) {
    z <- z + delta((y - data[i]) / h)
  }				            
  z <- z / (n * h);
}

delta <- function(u) {
  # DELTA calculates a normal kernel
  
  y <- (exp(-u * u / 2)) / sqrt(2 * pi);
}
minv <- 0
maxv <- 2
freqv <- 0.1#these can be lowered for final version
xx <- seq(minv,maxv,freqv)

beta.overlap <- array(NA,dim=c(2,2,n.simul.conv))
#change if the different beta[,] have different priors
if (PRIOR == "EXP") {
  betaprior <-  dexp(xx,1)
} else {
  if (PRIOR == "LOGLOW") {
    betaprior <-  dlnorm(xx,0.5, 1)
    } else {
    if (PRIOR == "LOGHIGH") {
      betaprior <-  dlnorm(xx,log(0.8)+0.05, sdlog = sqrt(0.05))
    }}}
for (i in 1:n.simul.conv) {
  if (i==1) {pdf(file=paste0("plots/example_overlap_beta",parameterset,ddpriors,".pdf"),width=8.6,height=8.6)}
  par(mfrow=c(2,2))
  beta.overlap[1,1,i]<-overlap(betas11est[i,],betaprior,minv,maxv,freqv,expression(beta11),betas[1,1])
  beta.overlap[1,2,i]<-overlap(betas12est[i,],betaprior,minv,maxv,freqv,expression(beta12),betas[1,2])
  beta.overlap[2,1,i]<-overlap(betas21est[i,],betaprior,minv,maxv,freqv,expression(beta21),betas[2,1])
  beta.overlap[2,2,i]<-overlap(betas22est[i,],betaprior,minv,maxv,freqv,expression(beta22),betas[2,2])
  dev.off()
}
summary(beta.overlap)
minv<-0
maxv<-2
freqv<-0.1
xx <- seq(minv,maxv,freqv)
alpha.overlap <- array(NA,dim=c(2,2,n.simul.conv))
#change if the different alphs[,] have different priors
if (PRIOR == "EXP") {
  alphaprior <-  dexp(xx,1)
} else {
  if (PRIOR == "LOGLOW") {
    alphaprior <-  dlnorm(xx,0.5, 1)
  } else {
    if (PRIOR == "LOGHIGH") {
      alphaprior <-  dlnorm(xx,log(0.8)+0.05, sdlog = sqrt(0.05))
    }}}
for (i in 1:n.simul.conv) {
  if (i==1) {pdf(file=paste0("plots/example_overlap_alpha",parameterset,ddpriors,".pdf"),width=8.6,height=8.6)}
  par(mfrow=c(2,2))
  alpha.overlap[1,1,i]<-overlap(alpha11est[i,],alphaprior,minv,maxv,freqv,expression(alpha11),alphs[1,1])
  alpha.overlap[1,2,i]<-overlap(alpha12est[i,],alphaprior,minv,maxv,freqv,expression(alpha12),alphs[1,2])
  alpha.overlap[2,1,i]<-overlap(alpha21est[i,],alphaprior,minv,maxv,freqv,expression(alpha21),alphs[2,1])
  alpha.overlap[2,2,i]<-overlap(alpha22est[i,],alphaprior,minv,maxv,freqv,expression(alpha22),alphs[2,2])
dev.off()
  }
summary(alpha.overlap)
minv<-0
maxv<-150
freqv<-1
xx <- seq(minv,maxv,freqv)
plot.new()
par(mfrow=c(2,1))
fert.overlap <- matrix(NA,nrow=2,ncol=n.simul.conv)
fert1prior <-  dlnorm(xx,fert1priormeanlog, sd=sdprior)
fert2prior <-  dlnorm(xx,fert2priormeanlog, sd=sdprior)
for (i in 1:n.simul.conv) {
  fert.overlap[1,i]<-overlap(fert1est[i,],fert1prior,minv,maxv,freqv,expression(fert1),fert1)
  fert.overlap[2,i]<-overlap(fert2est[i,],fert2prior,minv,maxv,freqv,expression(fert2),fert2)
}
summary(fert.overlap[1,])
summary(fert.overlap[2,])
plot.new()
minv<-0
maxv<-1
freqv<-0.01
xx <- seq(minv,maxv,freqv)
plot.new()
par(mfrow=c(2,1))
phi.overlap <- matrix(NA,nrow=2,ncol=n.simul.conv)
phiprior <-  dunif(xx,0,1)
for (i in 1:n.simul.conv) {
  phi.overlap[1,i]<-overlap(phi1est[i,],phiprior,minv,maxv,freqv,expression(phi1),phi1)
  phi.overlap[2,i]<-overlap(phi2est[i,],phiprior,minv,maxv,freqv,expression(phi2),phi2)
}
summary(as.vector(phi.overlap))
getestimates <- function(param,trueval) {
  n.simul.conv <- nrow(param)
  coverage <- higher1 <- lower1 <- numeric(n.simul.conv)
  for (s in 1:n.simul.conv){
    coverage[s] <- ifelse(quantile(param[s,],0.025) < trueval&trueval < quantile(param[s,],0.975),1,0)
    higher1[s] <- ifelse(quantile(param[s,],0.025) > 1,1,0)
    lower1[s] <- ifelse(quantile(param[s,],0.975) < 1,1,0)
  }#s
  estimates <- numeric(7)
  names(estimates) <- c("simul. value","est. mean","2.5%","97.5%","coverage 95%",
                        "prop. 2.5% Cr bond > 1","prop. 97.5% Cr bond < 1")
  estimates[1] <- trueval
  estimates[2] <- mean(param)
  estimates[3] <- quantile(rowMeans(param),0.025)
  estimates[4] <- quantile(rowMeans(param),0.975)
  estimates[5] <- mean(coverage)
  estimates[6] <- mean(higher1)
  estimates[7] <- mean(lower1)
  return(estimates)
}
summary_inv1 <- getestimates(inv1est,inv1)
summary_inv2 <- getestimates(inv2est,inv2)
summary_Ralpha1 <- getestimates(Ralpha1est,Ralpha1)
summary_Ralpha2 <- getestimates(Ralpha2est,Ralpha2)
summary_Rbeta1 <- getestimates(Rbeta1est,Rbeta1)
summary_Rbeta2 <- getestimates(Rbeta2est,Rbeta2)
summary_phi1 <- getestimates(phi1est,phi1)
summary_phi2 <- getestimates(phi2est,phi2)
summary_fert1 <- getestimates(fert1est,fert1)
summary_fert2 <- getestimates(fert2est,fert2)
summary_p1 <- getestimates(p1est,p1)
summary_p2 <- getestimates(p2est,p2)
summary_alpha <- array(NA,dim=c(2,2,5))#5 is hard coded number of estimates
summary_beta <- array(NA,dim=c(2,2,5))
dimnames(summary_alpha)[[3]] <- c("simul. value","est. mean","2.5%","97.5%","coverage 95%")
dimnames(summary_beta)[[3]] <- c("simul. value","est. mean","2.5%","97.5%","coverage 95%")

summary_alpha[1,1,] <- getestimates(alpha11est,alphs[1,1])[1:5]
summary_alpha[1,2,] <- getestimates(alpha12est,alphs[1,2])[1:5]
summary_alpha[2,1,] <- getestimates(alpha21est,alphs[2,1])[1:5]
summary_alpha[2,2,] <- getestimates(alpha22est,alphs[2,2])[1:5]
summary_beta[1,1,] <- getestimates(betas11est,betas[1,1])[1:5]
summary_beta[1,2,] <- getestimates(betas12est,betas[1,2])[1:5]
summary_beta[2,1,] <- getestimates(betas21est,betas[2,1])[1:5]
summary_beta[2,2,] <- getestimates(betas22est,betas[2,2])[1:5]

getquantiles <- function(mcmcsample) {
  n.simul.conv <- nrow(mcmcsample)
  mean.par <- rowMeans(mcmcsample)
  lower.par <- apply(mcmcsample, 1, quantile, 0.025,  na.rm = TRUE)
  higher.par <- apply(mcmcsample, 1, quantile, 0.975,  na.rm = TRUE)
   qt_out <- cbind(mean.par,lower.par,higher.par)
   colnames(qt_out) <- c("est. mean","2.5%","97.5%")
  return(qt_out)
}
qt_inv1est <- getquantiles(inv1est)
qt_inv2est <- getquantiles(inv2est)
competoutcome <- matrix(NA,n.simul.conv,2)
colnames(competoutcome) <-c("outcome_no_uncertainty","outcome_uncertainty")
#uncertain
#coexist
#1wins
#2wins
#priority
for(i in 1:n.simul.conv) {
if((qt_inv1est[i,1] > 1 ) & (qt_inv2est[i,1] > 1)) {competoutcome[i,1] <- "coexist"
} else {
  if((qt_inv1est[i,1] > 1 ) & (qt_inv2est[i,1] < 1)) {competoutcome[i,1] <- "1wins"
  } else {
    if((qt_inv1est[i,1] < 1 ) & (qt_inv2est[i,1] > 1)) {competoutcome[i,1] <- "2wins"
    } else{
      if((qt_inv1est[i,1] < 1 ) & (qt_inv2est[i,1] < 1)) {competoutcome[i,1] <- "priority"}
    }
  }
}
  if((qt_inv1est[i,2] > 1 ) & (qt_inv2est[i,2] > 1)) {competoutcome[i,2] <- "coexist"
  } else {
    if((qt_inv1est[i,2] > 1 ) & (qt_inv2est[i,3] < 1)) {competoutcome[i,2] <- "1wins"
    } else {
      if((qt_inv1est[i,3] < 1 ) & (qt_inv2est[i,2] > 1)) {competoutcome[i,2] <- "2wins"
      } else{
        if((qt_inv1est[i,3] < 1 ) & (qt_inv2est[i,3] < 1)) {competoutcome[i,2] <- "priority"}
        else {competoutcome[i,2] <- "uncertain"}
      }
    }
  }
}#i
competoutcome
save(competoutcome,qt_inv1est,qt_inv2est,summary_inv1,summary_inv2,
     summary_Ralpha1,summary_Ralpha2,summary_Rbeta1,summary_Rbeta2,
     summary_alpha,summary_beta,alpha.overlap,beta.overlap,
     summary_phi1,summary_phi2,summary_fert1,summary_fert2,
     summary_p1,summary_p2,
     file = paste0("data/summary_data",parameterset,ddpriors,".Rdata"))
sessionInfo()