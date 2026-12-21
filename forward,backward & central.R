f <- function(x) x^2
  
  a <- 0
  b <- 2
  
  midpoint <- (b-a) * ((a+b) / 2)
  
  trapezoid <- (b - a) / 2 * (f(a)+ f(b))
  
  h <- (b - a) / 2
  simpson13 <- h / 3 * (f(a) + 4*f((a+b)/2) + f(b))
                      
  c(midpoint = midpoint,
    trapezoid = trapezoid,
    simpson13 = simpson13)
  
  #implementasi trapesium komposit di r
  trapezoid_comp <- function(a, b, n) {
    h <- (b - a) / n
    x <- seq(a , b, length,out = n + 1)
    y <- f(x)
    
    h/2 * (y[1] + 2*sum(y[2:n]) + y [n+1])
  } 
  
  f <- function(x) x^2
  
  trapezoid_comp(f, 0,)
  
  