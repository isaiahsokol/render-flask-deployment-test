y <- 0:1 #initial conditions
last_day = 70


day <- 0:last_day


add_new_nominees <- function(y, r = 5, s = 0.8, m = 3, N = 1000000){
  t = length(y)
  y_new <- y[t] + (r * s / m) * (y[t] - y[t - 1]) * (1 - y[t] / N)
  return(y_new)
}

for(i in 0:(last_day - 2)){
  y <- append(y, add_new_nominees(y))
}

plot(day, y, type = "l", col = "blue", lwd = 2, ylab = "Number of People", main = "USC Speak Your Mind Challenge")

