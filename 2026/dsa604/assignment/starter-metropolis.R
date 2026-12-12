# DSA 604 | MCMC example starter (base R, without Stan)
# Teaching example: Beta-Binomial random-walk Metropolis on logit scale.
# Original classroom code. Modify the application and explain your decisions.
set.seed(604)
y <- 14L; n <- 100L                 # observed successes and trials
a <- 4; b <- 6                      # Beta prior parameters
N <- 15000L; warmup <- 3000L
proposal_sd <- 0.55                 # step size on the logit scale

# Target is density in z=logit(theta), including Jacobian.
logtarget <- function(z) {
  theta <- plogis(z)
  dbinom(y, n, theta, log=TRUE) + dbeta(theta, a, b, log=TRUE) +
    log(theta) + log1p(-theta)
}
z <- numeric(N); z[1] <- qlogis(0.3)
accepted <- logical(N)
for (i in 2:N) {
  candidate <- rnorm(1, mean=z[i-1], sd=proposal_sd)
  log_alpha <- logtarget(candidate) - logtarget(z[i-1])
  if (log(runif(1)) < min(0, log_alpha)) {
    z[i] <- candidate; accepted[i] <- TRUE
  } else z[i] <- z[i-1]
}
theta <- plogis(z[-seq_len(warmup)])
cat('Acceptance rate:', mean(accepted[-seq_len(warmup)]), '\n')
cat('Posterior mean:', mean(theta), '\n')
print(quantile(theta,c(.025,.5,.975)))
cat('Pr(theta < 0.2):', mean(theta < .2), '\n')
# Posterior prediction: how many successes among 20 future trials?
y_future <- rbinom(length(theta),20,theta)
cat('Predictive expected count:',mean(y_future),'\n')

# Diagnostics and validation
par(mfrow=c(2,2))
plot(theta,type='l',main='Trace',xlab='Iteration',ylab='theta')
hist(theta,probability=TRUE,breaks=35,main='Posterior',xlab='theta')
curve(dbeta(x,a+y,b+n-y),add=TRUE,col='red',lwd=2)
acf(theta,main='Autocorrelation')
hist(y_future,breaks=seq(-.5,20.5,1),main='Future successes',xlab='Count')
par(mfrow=c(1,1))

# A simple, truncated initial-positive-sequence ESS approximation.
# It is approximate; modern multi-chain ESS estimators are preferable.
r <- as.vector(acf(theta,plot=FALSE,lag.max=min(500,length(theta)-1))$acf)[-1]
cut <- which(r < 0)[1]
if (is.na(cut)) cut <- length(r)+1
rho_sum <- if (cut == 1) 0 else sum(r[seq_len(cut-1)])
ess_rough <- length(theta)/(1+2*rho_sum)
cat('Approximate ESS:',round(ess_rough),'\n')
cat('Exact Beta posterior mean:',(a+y)/(a+b+n),'\n')

# Assignment extension: run 3-4 independently initialized chains; compare traces.
# Explain why a high acceptance rate alone does not prove good mixing.
