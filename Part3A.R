# Part 3A

# Parameters
a <- 0.2
b <- 0.4
x_0 <- -0.8
y_0 <- 0.6

# The 8 cases written out with every combination of eta, r and z0
eta  <- c(0.05, 0.05, 0.05, 0.05, 0.30, 0.30, 0.30, 0.30)
r    <- c(0,    0,    0.5,  0.5,  0,    0,    0.5,  0.5)
z_0  <- c(0,    0.9,  0,    0.9,  0,    0.9,  0,    0.9)

# Time steps 
t_vals <- seq(0, 600, by = 1)

# One column per case one row per time step
x_vals <- matrix(NA, nrow = length(t_vals), ncol = 8)
y_vals <- matrix(NA, nrow = length(t_vals), ncol = 8)
z_vals <- matrix(NA, nrow = length(t_vals), ncol = 8)
x_vals[1, ] <- x_0
y_vals[1, ] <- y_0
z_vals[1, ] <- z_0

# Simulation - all three update at the same time using values from step t
for (i in 1:8) {
  for (t in 1:(length(t_vals) - 1)) {
    x_vals[t+1, i] <- (1 - eta[i]) * ((1 - a) * x_vals[t, i] + a * y_vals[t, i]) + eta[i] * z_vals[t, i]
    y_vals[t+1, i] <- (1 - eta[i]) * (b * x_vals[t, i] + (1 - b) * y_vals[t, i]) + eta[i] * z_vals[t, i]
    z_vals[t+1, i] <- (1 - r[i]) * z_vals[t, i] + (r[i] / 2) * (x_vals[t, i] + y_vals[t, i])}}

# Convergance time - first t where all three opinions change by less than 1e-6
conv_time <- rep(NA, 8)
for (i in 1:8) {
  for (t in 1:(length(t_vals) - 1)) {
    change_x <- abs(x_vals[t+1, i] - x_vals[t, i])
    change_y <- abs(y_vals[t+1, i] - y_vals[t, i])
    change_z <- abs(z_vals[t+1, i] - z_vals[t, i])
    if (change_x < 1e-6 & change_y < 1e-6 & change_z < 1e-6) {
      conv_time[i] <- t_vals[t]
      break}}}

# Plots
par(mfrow = c(2, 4))

for (i in 1:8) {
  plot(t_vals[1:101], x_vals[1:101, i], type = "l", lwd = 2,
       col = "blue",
       ylim = c(-1, 1.4),
       xlab = "Time",
       ylab = "Opinion",
       main = paste("eta =", eta[i], ", r =", r[i], ", z0 =", z_0[i]))
  lines(t_vals[1:101], y_vals[1:101, i], lwd = 2, col = "red")
  lines(t_vals[1:101], z_vals[1:101, i], lwd = 2, col = "darkgreen")
  abline(h = 0, lty = 2)
  legend("topright",
         legend = c("Person 1", "Person 2", "Person 3"),
         col = c("blue", "red", "darkgreen"),
         lty = 1, cex = 0.6)}

# Table of long term values and convergence times
last <- length(t_vals)
results <- data.frame(eta = eta, r = r, z0 = z_0,
                      x_final = round(x_vals[last, ], 4),
                      y_final = round(y_vals[last, ], 4),
                      z_final = round(z_vals[last, ], 4),
                      conv_time = conv_time)
print(results)
