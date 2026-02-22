nelder_mead_renglon <- function(p){

  sol_nelder <- function(xy,
                         a0 = mean(xy[,1]),
                         b0 = mean(xy[,2]),
                         r0 = mean(sqrt((xy[,1]-a0)^2 + (xy[,2]-b0)^2)),
                         ...){

    SS <- function(abr){
      sum((abr[3] - sqrt((xy[,1]-abr[1])^2 + (xy[,2]-abr[2])^2))^2)
    }

    optim(c(a0, b0, r0), SS, method="Nelder-Mead", ...)
  }

  lista <- sol_nelder(p)
  return(c(lista$par[1], lista$par[2], lista$par[3]))
}
