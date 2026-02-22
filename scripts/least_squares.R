min_cua <- function(df){

  avx <- mean(df[,1])
  avy <- mean(df[,2])

  ui <- df[,1] - avx
  vi <- df[,2] - avy

  s_uu  <- sum(ui^2)
  s_uv  <- sum(ui*vi)
  s_uuu <- sum(ui^3)
  s_uvv <- sum(ui*vi^2)

  s_vv  <- sum(vi^2)
  s_vvv <- sum(vi^3)
  s_vuu <- sum(vi*ui^2)

  A <- matrix(c(s_uu, s_uv,
                s_uv, s_vv), 2, 2)

  b <- c(0.5*(s_uuu+s_uvv),
         0.5*(s_vvv+s_vuu))

  solucion <- solve(A, b)

  alpha <- solucion[1]^2 + solucion[2]^2 +
           ((s_uu+s_vv)/length(df[,1]))

  xyr <- c(solucion[1]+avx,
           solucion[2]+avy,
           sqrt(alpha))

  return(xyr)
}
