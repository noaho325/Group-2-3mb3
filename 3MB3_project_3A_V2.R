#3.
#Given interaction weights between person 1 and 2
a = 0.2
b = 0.4

#Given initial opinions of person 1 and 2
x0 = -0.8
y0 = 0.6

#Parameter values for all 8 cases

#n (eta) represents the weight persons 1 and 2 give person 3's opinion
n = c(0.05, 0.05, 0.05, 0.05, 0.30, 0.30, 0.30, 0.30)

#r represents the weight person 3 gives to the mean opinion of person 1 and 2
r = c(0, 0, 0.5, 0.5, 0, 0, 0.5, 0.5)

#z0 is person 3's initial opinion
z0 = c(0, 0.9, 0, 0.9, 0, 0.9, 0, 0.9)

#Simulate the opinions over 200 rounds of discussion
t_vals = seq(0, 200, by=1)

#Initialize matrices to store each person's opinions where each row represents a
#time step and each column a case
x_vals <- matrix(NA, nrow=length(t_vals), ncol=8)
x_vals[1,] <- x0

y_vals <- matrix(NA, nrow=length(t_vals), ncol=8)
y_vals[1,] <- y0

z_vals <- matrix(NA, nrow=length(t_vals), ncol=8)
z_vals[1,] <- z0

#Calculate the opinions of all three people at each time step
#The outer loop iterates through the eight cases
#The inner loop iterates through the time steps
#The three opinions are updated simultaneously using the
#opinions from the previous time step
for(i in 1:8) {
  for(t in 1:(length(t_vals)-1)) {
    #We update person 1's opinion as a weighted average of person 1 and 2's
    #opinions and person 3's opinion
    x_vals[t+1,i] = (1-n[i])*((1-a)*x_vals[t,i] +
                                a*y_vals[t,i]) + n[i]*z_vals[t,i]
    
    #We update person 2's opinion as a weighted average of person 1 and 2's
    #opinions and person 3's opinion
    y_vals[t+1,i] = (1-n[i])*(b*x_vals[t,i] + 
                                (1-b)*y_vals[t,i]) + n[i]*z_vals[t,i]
    
    #We update person 3's opinion as a weighted average of their own opinion and
    #the mean opinion of person 1 and 2
    z_vals[t+1,i] = (1-r[i])*z_vals[t,i] + (r[i]/2)*(x_vals[t,i]+y_vals[t,i])
  }
}


#Plot the opinion iterations for all 8 cases
for(i in 1:8) {
  #Plot person 1's opinion for the given case's parameter values
  plot(t_vals, x_vals[,i], type="o",
       col="lightseagreen",
       ylim=c(-1,1),
       xlab="Time",
       ylab="Opinion",
       main=paste("Case", LETTERS[i],
                  ": n =", n[i],
                  ", r =", r[i],
                  ", z0 =", z0[i]),
       cex=0.4)
  #Add person 2's opinion
  lines(t_vals, y_vals[,i], type="o",
        col="palevioletred", cex=0.4)
  #Add person 3's opinion
  lines(t_vals, z_vals[,i], type="o",
        col="royalblue", cex=0.4)
  
  #Add a legend to distinguish between people
  legend("bottomright",
         legend=c("Person 1", "Person 2", "Person 3"),
         col=c("lightseagreen", "palevioletred", "royalblue"),
         lty=1,
         cex=0.7,
         bty="n")
}

#Create a table containing the parameter values and final opinions for each case
#Extract the final row of each matrix to obtain the final opinion after 200
#rounds of discussion (rounded to 4 decimal places)
results <- data.frame(
  Case = LETTERS[1:8],
  n = n,
  r = r,
  z0 = z0,
  Final_x = round(x_vals[length(t_vals),],4),
  Final_y = round(y_vals[length(t_vals),],4),
  Final_z = round(z_vals[length(t_vals),],4)
)

results
