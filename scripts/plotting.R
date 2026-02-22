grafica <- function(xyr, n=180){

  theta <- seq(0,2*pi,length.out=n)

  cbind(
    xyr[1] + xyr[3]*cos(theta),
    xyr[2] + xyr[3]*sin(theta)
  )
}
