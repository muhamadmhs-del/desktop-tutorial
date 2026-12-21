x <- c(0,1,2,3)
y <- c(1,2,5,10)

interpolasi_linear <- function(x0,y0,x1,y1,x){
  y <- y0 +
    (y1 - y0)/(x1 - x0)*(x - x0)
  
  return(y)
}

interpolasi_linear(
  x0 = 0,
  y0 = 1,
  x1 = 1,
  y1 = 2,
  x = 1.5
)