# Comparison of methods for pooling Ruscio's A across participants, for the "Pooling Ruscio's A" article.
# Run from the package's root folder. Needs TMB and a C++ compiler.
# Takes about 7 minutes on four cores (uses forking, so set cores to 1 on Windows).

library(metafor)
library(parallel)

cores <- 4
runs <- 500
RNGkind("L'Ecuyer-CMRG")
set.seed(42)

file.copy("simulations/ruscios_A_ordinal_model.cpp", tempdir(), overwrite = TRUE)
model <- file.path(tempdir(), "ruscios_A_ordinal_model")
TMB::compile(paste0(model, ".cpp"))
dyn.load(TMB::dynlib(model))

expit <- plogis

ar <- function(n, rho) { e <- rnorm(n); if (rho > 0) for (t in 2:n) e[t] <- rho*e[t-1] + sqrt(1-rho^2)*e[t]; e }
# each scenario returns A and B scores for one participant
rate <- function(x) pmin(pmax(round(x), 0), 10)
scen <- list(
  normal_null   = list(10,10, function(nA,nB,r=0){d<-rnorm(1,0,.5);   e<-ar(nA+nB,r); list(e[1:nA], d+e[-(1:nA)])}),
  normal        = list(10,10, function(nA,nB){d<-rnorm(1,1.5,.5); list(rnorm(nA), rnorm(nB,d))}),
  normal_ar4    = list(10,10, function(nA,nB){d<-rnorm(1,1.5,.5); e<-ar(nA+nB,.4); list(e[1:nA], d+e[-(1:nA)])}),
  normal_large  = list(10,10, function(nA,nB){d<-rnorm(1,2.5,.8); list(rnorm(nA), rnorm(nB,d))}),
  rating_0_10   = list(6,12,  function(nA,nB){m<-rnorm(1,5.5,1.5); d<-rnorm(1,1.5,.5); list(rate(rnorm(nA,m,1.5)), rate(rnorm(nB,m+1.5*d,1.5)))}),
  counts        = list(6,12,  function(nA,nB){l<-exp(rnorm(1,log(3),.4)); b<-rnorm(1,.7,.3); list(rpois(nA,l), rpois(nB,l*exp(b)))}),
  unequal_sd    = list(6,12,  function(nA,nB){d<-rnorm(1,1.5,.5); list(rnorm(nA,0,1), rnorm(nB,d,2.5))}))

A_hat <- function(x, y) { o <- outer(y, x, "-"); mean((o > 0) + .5*(o == 0)) }
A_var <- function(x, y) { o <- outer(y, x, "-"); s <- (o > 0) + .5*(o == 0)   # DeLong / Sen
  var(rowMeans(s))/length(y) + var(colMeans(s))/length(x) }
# true A of each of many simulated participants, using long phases with the same generator
truth <- function(f) { v <- replicate(20000, { z <- f(150,150); r <- rank(c(z[[1]], z[[2]])); (sum(r[151:300]) - 150*151/2)/150^2 }); mean(v) }

# Bayesian zero-one inflated beta with brms's default priors, computed on a grid.
# h sets the Beta(h, h) priors on the proportion of 0s and 1s, and on the proportion of those that are 1. brms's default is 1.
gm <- seq(-5, 7, length.out = 121); gp <- seq(-2, 7, length.out = 91); G <- expand.grid(m = gm, p = gp)
zoib <- function(A, h = 1) {
  k <- sum(A == 0 | A == 1); k1 <- sum(A == 1); n <- length(A); y <- A[A > 0 & A < 1]
  phi <- exp(G$p); mu <- expit(G$m)
  lp <- dt(G$m/2.5, 3, log = TRUE) + dgamma(phi, .01, .01, log = TRUE) + G$p
  for (yi in y) lp <- lp + dbeta(yi, mu*phi, (1-mu)*phi, log = TRUE)
  i <- sample.int(nrow(G), 4000, TRUE, exp(lp - max(lp)))
  zoi <- rbeta(4000, h+k, h+n-k); coi <- rbeta(4000, h+k1, h+k-k1)
  q <- zoi*coi + (1-zoi)*mu[i]; c(mean(q), quantile(q, c(.025,.975)))
}
# ordinal (cumulative probit) mixed model of the raw scores, converted to the mean A
ordinal_A <- function(d, k) {
  y <- as.integer(factor(d$y)); K <- max(y); id <- as.integer(d$id); cp <- cumsum(tabulate(y, K))[1:(K-1)]/length(y); q0 <- qnorm(cp)
  o <- TMB::MakeADFun(list(y = y, cond = d$cond, id = id - 1L),
    list(b = 0, th1 = q0[1], lgap = log(pmax(diff(q0), .01)), lsd = c(-.5,-.7), rho_raw = 0, z = matrix(0, 2, k)),
    random = "z", DLL = "ruscios_A_ordinal_model", silent = TRUE)
  f <- nlminb(o$par, o$fn, o$gr, control = list(iter.max = 500, eval.max = 700)); r <- TMB::sdreport(o)
  b <- f$par[["b"]]; se <- sqrt(r$cov.fixed["b","b"]); if (!is.finite(se)) stop("no SE"); p <- f$par
  th <- unname(cumsum(c(p["th1"], exp(p[names(p) == "lgap"])))); s <- exp(p[names(p) == "lsd"]); rho <- tanh(p["rho_raw"])
  q <- qnorm((1:20 - .5)/20); g <- expand.grid(q, q); u0 <- s[1]*g[,1]; u1 <- s[2]*(rho*g[,1] + sqrt(1-rho^2)*g[,2])
  cdf <- function(eta) cbind(0, pnorm(outer(-eta, th, "+")), 1); dd <- function(P) P[,-1] - P[,-ncol(P)]
  toA <- function(b) { Fa <- cdf(u0); Fb <- cdf(u0 + u1 + b); pa <- dd(Fa); mean(rowSums(dd(Fb)*(Fa[,-ncol(Fa)] + pa/2))) }
  t <- qt(.975, k-1); c(toA(b), toA(b - t*se), toA(b + t*se)) }

simulate_methods <- function(i, s, k) {
  nA <- s[[1]]; nB <- s[[2]]; z <- lapply(1:k, function(j) s[[3]](nA, nB))
  A <- sapply(z, function(p) A_hat(p[[1]], p[[2]])); v <- sapply(z, function(p) A_var(p[[1]], p[[2]]))
  t <- qt(.975, k-1); m <- mean(A); se <- sd(A)/sqrt(k)
  attempt <- function(expr) tryCatch(suppressWarnings(expr), error = function(e) rep(NA_real_, 3))
  control <- list(stepadj = .5, maxiter = 1000)
  trim <- 1/(2*nA*nB); At <- pmin(pmax(A, trim), 1-trim)
  # Hedges' g as in sced_meta_analysis(), converted to the mean A
  df <- nA+nB-2; J <- exp(lgamma(df/2) - log(sqrt(df/2)) - lgamma((df-1)/2))
  g <- sapply(z, function(p) J*(mean(p[[2]])-mean(p[[1]]))/sqrt(((nA-1)*var(p[[1]])+(nB-1)*var(p[[2]]))/df)); g <- g[is.finite(g)]
  d <- do.call(rbind, lapply(1:k, function(j) data.frame(id = factor(j), cond = rep(0:1, c(nA,nB)), y = unlist(z[[j]]))))
  if (length(unique(d$y)) > 25) d$y <- cut(d$y, unique(quantile(d$y, 0:20/20)), include.lowest = TRUE) # 20 bins
  rbind("Mean A, logit t interval" = if (se == 0 || m %in% 0:1) c(m, NA, NA) else c(m, expit(qlogis(m) + c(-1,1)*t*se/(m*(1-m)))),
        "Random effects model of A" = attempt({f <- rma(A, pmax(v, 1e-6), control = control); c(f$b, f$ci.lb, f$ci.ub)}),
        "Random effects model of logit A" = attempt({f <- rma(qlogis(At), pmax(v, trim/(nA+nB))/(At*(1-At))^2, test = "knha", control = control)
          expit(c(f$b, f$ci.lb, f$ci.ub))}),
        "Zero-one inflated beta, brms default priors" = zoib(A),
        "Zero-one inflated beta, weaker priors" = zoib(A, .1),
        "Ordinal mixed model" = attempt(ordinal_A(d, k)),
        "Pooled Hedges' g, converted to A" = attempt({f <- rma(g, rep(J^2*(1/nA + 1/nB + mean(g)^2/(2*df)), length(g)), test = "knha", control = control)
          pnorm(c(f$b, f$ci.lb, f$ci.ub)/sqrt(2+f$tau2))}))
}

results <- do.call(rbind, lapply(names(scen), function(name) {
  true_A <- truth(scen[[name]][[3]])
  do.call(rbind, lapply(c(6, 15), function(k) {
    sims <- simplify2array(mclapply(seq_len(runs), simulate_methods, s = scen[[name]], k = k, mc.cores = cores))
    est <- sims[, 1, ]; lo <- sims[, 2, ]; hi <- sims[, 3, ]
    data.frame(data = name, k = k, method = rownames(sims), true_A = true_A, bias = rowMeans(est, na.rm = TRUE) - true_A,
               rmse = sqrt(rowMeans((est - true_A)^2, na.rm = TRUE)), coverage = rowMeans(lo <= true_A & hi >= true_A, na.rm = TRUE),
               width = rowMeans(hi - lo, na.rm = TRUE), no_interval = rowMeans(is.na(lo)), row.names = NULL)
  }))
}))
results[] <- lapply(results, function(x) if (is.numeric(x)) round(x, 4) else x)
write.csv(results, "simulations/ruscios_A_methods.csv", row.names = FALSE)
