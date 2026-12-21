newton_spnl <- function(F,J, x0,
                        tol = 1e-8,
                        max_iter = 100) {
  
  x <- x0
  
  for (k in 1:max_iter) {
    
    Fx <- F(x)
    Jx <- J(x)
    
    delta <- solve(Jx, -Fx)
    
    x_new <- x + delta
    
    if (sqrt(sum(F(x_new)^2)) < tol) {
      
      return(list(
        solution = x_new,
        iterations = k,
        converged = TRUE
      ))
      
      
    }
    
    x <- x_new
  }
  
  lsit(
    solution = x,
    iterations = max_iter,
    converged = FALSE
  )
}

hasil <- newton_spnl(
  F = F,
  J = J,
  x0 = c(2, 2)
)
hasil$solution
hasil$iterations
hasil$converged
