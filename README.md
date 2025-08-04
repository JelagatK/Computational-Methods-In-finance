# Computational-Methods-In-finance
Brownian Motion simulation
#sample paths of the brownian motion
set.seed(123)      
T <- 1            
n <- 1000           
n_paths <- 50   
time <- seq(0, T, length.out = n + 1)


W <- matrix(0, nrow = n + 1, ncol = n_paths)
for (j in 1:n_paths) {
  for (i in 2:(n + 1)) {
    delta_t <- time[i] - time[i - 1]
    W[i, j] <- W[i - 1, j] + sqrt(delta_t) * rnorm(1)}}

matplot(time, W, type = "l", lty = 1, col = 1:n_paths,
        main = "Sample Paths of Brownian Motion",
        xlab = "Time (t)", ylab = "W(t)")
grid()


#gaussian fit
n_sim <- 10000
W_T <- numeric(n_sim)

for (j in 1:n_sim) {
  W_T[j] <- sum(rnorm(n) * sqrt(T / n))  
}


hist(W_T, breaks = 30, freq = FALSE, col = "lightblue",
     main = "Distribution of W(T=1) vs N(0,1)",
     xlab = "W(T)", ylim = c(0, 0.4))
curve(dnorm(x, mean = 0, sd = sqrt(T)), add = TRUE, col = "red", lwd = 2)
legend("topright", legend = c("Empirical", "Theoretical N(0,1)"),
       fill = c("lightblue", "red"))
