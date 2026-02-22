hough_bueno <- function(p){

  angulos <- seq(0,2*pi,length.out=360)
  radios  <- seq(0.6,1.2,0.01)

  tabla <- data.frame(matrix(ncol=4,nrow=0))
  colnames(tabla) <- c("radio","repeticiones","y","x")

  convertir <- function(h){ (10*h)+3001 }
  convertir_2 <- function(ac){ (ac-3001)/10 }

  ptxy <- function(coorxy,r){
    y <- round(coorxy[2]$y + (r*sin(angulos)),1)
    x <- round(coorxy[1]$x + (r*cos(angulos)),1)
    df <- unique(data.frame(x,y))
    convertir(df)
  }

  for(l in radios){

    acumulador <- matrix(0,ncol=6001,nrow=6001)

    for(k in 1:nrow(p)){
      a <- ptxy(p[k,],l)
      for(j in 1:nrow(a)){
        acumulador[a$y[j],a$x[j]] <-
          acumulador[a$y[j],a$x[j]]+1
      }
    }

    centro <- which(acumulador==max(acumulador),arr.ind=TRUE)

    tabla[nrow(tabla)+1,] <- c(
      l,
      max(acumulador),
      convertir_2(centro[1]),
      convertir_2(centro[2])
    )
  }

  maximo <- which(tabla$repeticiones==max(tabla$repeticiones))

  r_f <- mean(tabla$radio[maximo])
  y_f <- mean(tabla$y[maximo])
  x_f <- mean(tabla$x[maximo])

  return(c(x_f,y_f,r_f))
}
