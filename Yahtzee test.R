N = 100000
n = 6
p = 1/n
Q = 0


for (k in c(1:N)) {
  q = 0
  for (i in c(1:3)) {
    range = c(1:(5-q))
    for (j in range) {
      roll = sample(1:n,1)
      if (roll == 1) {
        q = q + 1
      }
    }
    if (q >= 5) {
      Q = Q + 1
    }
  }
}
  

print(100*Q/N)

