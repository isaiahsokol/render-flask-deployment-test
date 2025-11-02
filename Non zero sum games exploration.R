#time parameters
T = 100
dt = 0.01 

#"empathy" coefficients
K = c(0.3, 0.005)

#cost coefficients
B_1 = c(10, 20, 33) 
B_2 = c(30, 25, 19)

#appreciation coefficients
A_1 = c(1, 0.2, 3)
A_2 = c(2,0.7, 0.4)

#initial conditions
X = c(3, -1)



compute_G <- function(state, strat_1, strat_2){
  G_1 = sum(A_1*strat_2) - sum(B_1*strat_1**2) + K[1] * state[2]
  G_2 = sum(A_2*strat_1) - sum(B_2*strat_2**2) + K[2] * state[1]

  return(c(G_1,G_2))
}

compute_strategies <- function(){
  strat_1 = K[1]/(2*(1+K[1]+K[1]*K[2])) * (A_1/B_1)
  strat_2 = K[2]/(2*(1+K[2]+K[1]*K[2])) * (A_2/B_2)
  return(list("strat_1" = strat_1, "strat_2" = strat_2))
}

strategies <- compute_strategies()
print(strategies$strat_1)
print(strategies$strat_2)

Trail_x = c(X[1])
Trail_y = c(X[2])

for (i in c(1:(T/dt))){
  X = X + dt*compute_G(X, strategies$strat_1, strategies$strat_2)
  
  Trail_x <- append(Trail_x, X[1])
  Trail_y <- append(Trail_y, X[2])
  
  
}

plot(Trail_x, Trail_y, xlab = "player 1's utility", ylab = "player 2's utility")