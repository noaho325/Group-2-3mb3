rm(list=ls())
# ================================================================
# MATH 3MB3 - Part 2: Friedkin-Johnsen model (attachment to anchors)
#   x_{t+1} = (1-s)*((1-a)*x_t + a*y_t) + s*u
#   y_{t+1} = (1-s)*(b*x_t + (1-b)*y_t) + s*v
# ================================================================

# Simulator ----------------------------------------
simulate_fj <- function(a, b, s, u, v, x0 = u, y0 = v, T = 200) {
  x <- numeric(T + 1); y <- numeric(T + 1)
  x[1] <- x0; y[1] <- y0
  for (t in 1:T) {
    x[t + 1] <- (1 - s) * ((1 - a) * x[t] + a * y[t]) + s * u
    y[t + 1] <- (1 - s) * (b * x[t] + (1 - b) * y[t]) + s * v
  }
  list(t = 0:T, x = x, y = y, d = x - y)
}

# Theoretical predictions --------------------------
lambda_fun <- function(s, a, b) (1 - s) * (1 - a - b)
dstar_fun  <- function(s, a, b, u, v) s * (u - v) / (s + (1 - s) * (a + b))
eq_fun <- function(s, a, b, u, v) {          # equilibrium opinions
  q <- 1 - s; den <- s + q * (a + b)
  c(xstar = ((s + q * b) * u + q * a * v) / den,
    ystar = (q * b * u + (s + q * a) * v) / den)
}

# Parameters ---------------------------------------
a <- 0.2; b <- 0.4
u <- -0.8; v <- 0.6                 # anchors = initial opinions
s_cases <- c(0, 0.05, 0.25, 0.75)

#Time series for the four values of s -------------
par(mfrow = c(4, 2), mar = c(4, 4, 3, 1))
for (s in s_cases) {
  sim <- simulate_fj(a, b, s, u, v, T = 25)
  eq  <- eq_fun(s, a, b, u, v)
  ds  <- dstar_fun(s, a, b, u, v)
  
  # Opinions
  plot(sim$t, sim$x, type = "b", pch = 16, col = "blue", ylim = c(-1, 1),
       xlab = "t", ylab = "opinion", main = sprintf("s = %.2f: opinions", s))
  lines(sim$t, sim$y, type = "b", pch = 17, col = "red")
  abline(h = eq["xstar"], col = "blue", lty = 3)   # predicted x*
  abline(h = eq["ystar"], col = "red",  lty = 3)   # predicted y*
  abline(h = 0, col = "grey60", lty = 2)
  legend("topright", c("x_t", "y_t"), col = c("blue", "red"),
         pch = c(16, 17), bty = "n", cex = 0.8)
  
  # Disagreement
  plot(sim$t, sim$d, type = "b", pch = 15, col = "purple",
       ylim = c(-1.5, 0.1), xlab = "t", ylab = "d_t = x_t - y_t",
       main = sprintf("s = %.2f: disagreement", s))
  abline(h = ds, col = "darkgreen", lty = 2)       # predicted d*
  abline(h = 0, col = "grey60", lty = 2)
  legend("bottomright", "d* (theory)", col = "darkgreen",
         lty = 2, bty = "n", cex = 0.8)
}
par(mfrow = c(1, 1))

# Numerical vs theoretical table -------------------
tab <- do.call(rbind, lapply(s_cases, function(s) {
  sim <- simulate_fj(a, b, s, u, v)
  eq  <- eq_fun(s, a, b, u, v)
  data.frame(s = s, lambda = lambda_fun(s, a, b),
             x_final = tail(sim$x, 1), y_final = tail(sim$y, 1),
             x_star = unname(eq["xstar"]), y_star = unname(eq["ystar"]),
             d_final = tail(sim$d, 1), d_star = dstar_fun(s, a, b, u, v))
}))
print(tab, digits = 6, row.names = FALSE)

#  Sweep s = 0 to 1 in steps of 0.02 ----------------
s_grid <- seq(0, 1, by = 0.02)          # 51 values
d_num  <- numeric(length(s_grid))
last_change <- numeric(length(s_grid))

for (i in seq_along(s_grid)) {
  sim <- simulate_fj(a, b, s_grid[i], u, v, T = 200)
  n <- length(sim$x)
  d_num[i] <- tail(sim$d, 1)
  last_change[i] <- max(abs(sim$x[n] - sim$x[n-1]),
                        abs(sim$y[n] - sim$y[n-1]))
}
cat("Max final-step change across sweep:", max(last_change), "\n")  # << 1e-10

d_theory <- dstar_fun(s_grid, a, b, u, v)

par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
plot(s_grid, abs(d_num), pch = 16, col = "blue", ylim = c(0, 1.5),
     xlab = "s (attachment)", ylab = "|final disagreement|",
     main = "Numerical vs theoretical |d*|")
curve(abs(dstar_fun(x, a, b, u, v)), from = 0, to = 1,
      add = TRUE, col = "red", lwd = 2)
abline(h = abs(u - v), lty = 3, col = "grey40")
legend("bottomright",
       c("simulation (T = 200)", "|d*(s)| theory", "|u - v| = 1.4"),
       col = c("blue", "red", "grey40"), pch = c(16, NA, NA),
       lty = c(NA, 1, 3), lwd = c(NA, 2, 1), bty = "n", cex = 0.8)

plot(s_grid, abs(d_num - d_theory), type = "b", pch = 16, col = "darkgreen",
     xlab = "s", ylab = "||d_T| - |d*||", main = "Numerical error")
par(mfrow = c(1, 1))