n = 10^5
alpha = 2
beta = 2
x = runif(n)
eta = 1+beta*x
lambda = exp(eta)
y = rweibull(n, shape= alpha, scale= lambda^(1/-alpha))
event = rep(1,n)
strata <- sample(1:10, n, replace = TRUE)
data = list(y=y, event=event, x=x, strata = strata)
formula=inla.surv(y,event)~ x

r <- inla(formula, family ="coxph", data=data, verbose=F,
          control.fixed = list(prec = 1, prec.intercept = 1), 
          control.hazard=list(model="rw2", n.intervals=50,
                              diagonal = 1E-3, strata.name = "strata"))

INLA:::inla.my.update(b = T)

rr <- inla(formula, family ="coxph", data=data, verbose=F,
           control.fixed = list(prec = 1, prec.intercept = 1), 
           working.directory = "/dev/shm/inla", 
           control.expert = list(opt.loglike = TRUE), 
           control.hazard=list(model="rw2", n.intervals=50,
                               diagonal = 1E-3, strata.name = "strata"))

r$mlik - rr$mlik

cbind(OLD = r$cpu.used, 
      NEW = rr$cpu.used)

