#Set parameters
dt = 0.01

X0 = 10
V <- numeric(4)


dVdx <- function(state){
  n = length(state)
  return(1/2*state[n - 2] - 2*state[n-1] + 3/2*state[n])
  
}

d2Vdx2 <- function(state){
  n = length(state)
  return(-1*state[n-3] + 4*state[n-2] -5*state[n-1] + 2*state[n])
}


d2Vdx2(X)

while (tail(X,1)<=X0){
  dV = 1 + Beta * V + log(dVdx(V))
  V <- append(V, )
  
}