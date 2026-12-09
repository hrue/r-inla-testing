n <- 10^7
y <- rnorm(n)

r <- inla(y ~ 1, 
          data = data.frame(y),
          family = "gaussian", 
          control.fixed = list(prec.intercept = 1), 
          control.inla = list(int.strategy = "eb"), 
          verbose = TRUE,
          keep = TRUE,
          working.directory = ".", 
          safe = FALSE)

              
