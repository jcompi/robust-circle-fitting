ransac <- function(p, porcentaje, iteraciones){

  hipotesis <- function(puntos, sigma=0.15){

    inliers <- data.frame(matrix(ncol=2, nrow=0))
    colnames(inliers) <- c("x","y")

    muestra <- puntos[sample(nrow(puntos), 3), ]

    A <- matrix(c(2*muestra$x[1],2*muestra$x[2],2*muestra$x[3],
                  2*muestra$y[1],2*muestra$y[2],2*muestra$y[3],
                  1,1,1),3,3)

    if(det(A)!=0 & rcond(A)>1e-15){

      b <- c(-muestra$x[1]^2-muestra$y[1]^2,
             -muestra$x[2]^2-muestra$y[2]^2,
             -muestra$x[3]^2-muestra$y[3]^2)

      solucion <- solve(A,b)

      radio <- sqrt(solucion[1]^2+solucion[2]^2-solucion[3])
      doughnut <- c(radio+radio*sigma, radio-radio*sigma)

      for(i in 1:nrow(puntos)){
        tempu <- puntos[i,]
        dist_t <- sqrt((tempu[1]-(-solucion[1]))^2 +
                       (tempu[2]-(-solucion[2]))^2)

        if(dist_t<=doughnut[1] & dist_t>=doughnut[2]){
          inliers[nrow(inliers)+1,] <- c(tempu[1],tempu[2])
        }
      }

      my_list <- list(
        inliers=inliers,
        solucion=c(-solucion[1],-solucion[2],radio)
      )

    } else {

      my_list <- list(
        inliers=muestra,
        solucion=c(0,0,0)
      )
    }

    return(my_list)
  }

  error_modelo <- function(lista){
    err <- 0
    for(i in 1:nrow(lista$inliers)){
      tempu <- lista$inliers[i,]
      err <- err + abs(
        lista$solucion[3] -
        sqrt((tempu[1]-lista$solucion[1])^2 +
             (tempu[2]-lista$solucion[2])^2)
      )
    }
    return(err/nrow(lista$inliers))
  }

  set.seed(1L)

  puntos <- round(nrow(p)*porcentaje)
  N <- 0

  modelos <- data.frame(matrix(ncol=4,nrow=0))
  colnames(modelos) <- c("x","y","r","error")

  while(N<iteraciones){
    N <- N+1
    valido <- FALSE

    while(!valido){
      registro <- hipotesis(p)

      if(nrow(registro$inliers)>puntos){
        registro2 <- hipotesis(registro$inliers)

        if(nrow(registro2$inliers)>puntos){
          modelos[nrow(modelos)+1,] <- c(
            registro2$solucion[1],
            registro2$solucion[2],
            registro2$solucion[3],
            error_modelo(registro2)
          )
          valido <- TRUE
        }
      }
    }
  }

  mejor <- modelos[which.min(modelos$error),]
  return(c(mejor$x, mejor$y, mejor$r))
}
