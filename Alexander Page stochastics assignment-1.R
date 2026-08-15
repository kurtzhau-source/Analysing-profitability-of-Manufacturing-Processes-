
set.seed(123)  #generic seed 


#initialise matrix for my H number (H00406404)
P <- matrix( c(0.5, 0.5, 0 ,0,0 ,0,
               0.5, 0.2,0.2,0,0,0.1,
               0,0,0.8, 0.2*(0.6+4/50), 0.2*(0.2-4/100), 0.2*(0.2-4/100),
               0,0,0,1,0,0,
               0,0,0,0,1,0,
               0,0,0,0,0,1),
             nrow=6, ncol= 6, byrow=TRUE)

#select number of trials 
trials<-10000
n <- 50 #number of simulated steps

################################################################################
#so we can simulate proposal 3
z <- function() {
  if (runif(1) > 0.5) 1 else 2
}
################################################################################################


#set up markov chain simulator for the factory.

factory_sim <- function(x=NULL){
  
  #sum for ending in respective level
  sum_e <- 0   
  sum_d<- 0
  sum_s <- 0 
  
  #times for each product type
  time_t <-c() #total time
  time_ab <- c() #time spent in a or b
  time_c <- c() # time spent in c
  
  
  
  #start the sim, with a large number of trials
  for( i in 1:trials){
    
    # Use z() to select starting state for this trial if x is NULL
    if(is.null(x)){
      X <- z()      # random start 1 or 2
    } else {
      X <- x        # fixed start if specified
    }
    
    #intialising with a value so can be added to 
    time_ab[i] = 0
    time_c[i] =0
    
    
    y <- 0 #stopping indicator 
    
    
    counter <- 0  #counter for each step
    
    #while loop
    while(y!=1){
      
      
      #an or statement to count time in A or B
      if(X %in% c(1,2)){
        time_ab[i] =  time_ab[i] + 1 
      }  
      #counting time spent in c, again X must pass through if it starts in A or B
      if(X==3){
        time_c[i]= time_c[i] +1
      } 
      
      
      p<-P[X,] # calc the p values
      X<- sample(x= 1:6, size = 1, prob=p) # update the chain 
      counter = counter +1 # add to counter for each step
      
  
    
      
      
      #stopping while loop if end point hit, add to the total for each end state
      
      if(X==4){
        y = 1
        sum_e = sum_e +1
        
      }
      
      if(X==5){
        y =1
        sum_s = sum_s +1
      }
      if(X==6){
        y =1
        sum_d = sum_d +1
        
      }
      time_t[i] = counter
    }
  }
  
  
  #calculate required quantities 
  #from our given starting position 
  
  #expected time to manufacture 
  man_time <- sum(time_t)/trials
  
  
  #expected proportion of excellent products 
  prop_e <- sum_e/trials
  
  
  #expected proportion of satisfactory products
  prop_s <- sum_s/trials
  
  
  #expected proportion of defective products
  prop_d <- sum_d/trials
  
  
  #time spent in machine A and B
  avg_ab <- sum(time_ab)/trials
  
  avg_c <- sum(time_c)/trials
  
  #manufacturing cost under 
  cost <- avg_ab*0.1 + avg_c*0.2  
  
  
  #expected profit under prop 1
  exp_profit <- prop_e*9 + prop_s*6 + prop_d*0 - cost -2
  
  return(list(man_time,prop_e,prop_s,prop_d,avg_ab,avg_c,cost,exp_profit))
  
}
################################################################################################


#use func to calc values starting at C. 
C_list <- factory_sim(3)
#Prob excellent given C start
Quantity1 <- unlist(C_list[2])
#Prob defective given C start
Quantity2 <- unlist(C_list[4])
#Time in C
C_time <- unlist(C_list[6])



#use func to calc values for prop A
A_list <-factory_sim(1)
#expected manufacturing time given A start
Quantity3 <- unlist(A_list[1])
#expected proportion of excellent products given A start
Quantity5 <- unlist(A_list[2])
#Expected proportion of satisfactory products given A start
Quantity6 <- unlist(A_list[3])
#Expected proportion of defective products given A start 
Quantity7 <- unlist(A_list[4])
#Expected total time spent in A or B from A start
Quantity11 <- unlist(A_list[5])
#cost from time spent in A or B
A_cost_ab = Quantity11*0.1
#Expected manufacturing cost from A start
Quantity13 <- unlist(A_list[7])
#Expected profit from A start
Quantity15 <- unlist(A_list[8])
#Expected time in C 
A_C_time <- unlist(A_list[6])
#cost of time in C
A_C_cost <- A_C_time*0.2



#use func to calc values for prop B
B_list <-factory_sim(2)
#Expected manufacturing time given B start
Quantity4 <- unlist(B_list[1])
#Expected proportion of excellent products given B start
Quantity8 <- unlist(B_list[2])
#Expected proportion of satisfactory products given B start
Quantity9 <- unlist(B_list[3])
#Expected proportion of defective products given B start 
Quantity10 <- unlist(B_list[4])
#Expected total time spent in A or B from B start 
Quantity12 <- unlist(B_list[5])
#Cost of time in ab
B_cost_ab = Quantity12*0.1
#Expected manufacturing cost from B start 
Quantity14 <- unlist(B_list[7])
#Expected profit from B start
B_profit <- unlist(B_list[8])
#Expected time in C
B_C_time <- unlist(B_list[6])
#cost of C
B_C_cost <- B_C_time*0.2




#Find exp time to absorption from A
absorp_time_A <- Quantity11 + A_C_time

#Find exp time to absorption from B
absorp_time_B <- Quantity12 + B_C_time




################################
#combine our functions to simulate prop 3
AB_list <- factory_sim()

# Extract the quantities as before
# proportion of excellent products
AB_prop_e <- unlist(AB_list[2])
# proportion of satisfactory products
AB_prop_s <- unlist(AB_list[3])
# proportion of defective products
AB_prop_d <- unlist(AB_list[4]) 


AB_avg_absorp_time <- unlist(AB_list[5]) + unlist(AB_list[6])  # time in A/B + time in C
AB_avg_time_AB <- unlist(AB_list[5])
AB_avg_time_C <- unlist(AB_list[6])
AB_avg_cost_AB <- unlist(AB_list[5]) * 0.1
AB_avg_cost_C <- unlist(AB_list[6]) * 0.2
AB_total_cost <- AB_avg_cost_AB + AB_avg_cost_C
Quantity16 <- unlist(AB_list[8])
###############################################################################################
# Function to simulate a Markov chain from a given starting state
simulate.chain <- function(trials, n, P, X0=6){
  m <- dim(P)[1]
  levels <- matrix(0, nrow=m, ncol=n+1)
  
  for(j in 1:trials){
    X <- numeric(n+1)   
    X[1] <- X0          
    
    # Record the initial state
    levels[X[1], 1] <- levels[X[1], 1] + 1
    
    # Simulate the chain
    for(i in 1:n){
      p <- P[X[i], ]
      X[i+1] <- sample(1:m, 1, prob=p)
      levels[X[i+1], i+1] <- levels[X[i+1], i+1] + 1
    }
  }
  
  levels <- levels / trials   # proportion of simulations
  return(levels)
}
################################################################################

labels <- c("A", "B", "C", "P_e", "P_s", "P_d")


#Plot for starting state 1
levels1 <- simulate.chain(trials, n, P, X0=1)



plot(levels1[1,], type='l', xlim=c(0,n+1), ylim=c(0,1),
     xlab='Steps', ylab='Proportion', col=1, lwd=2,
     main="Proposal 1; starting at A")
for(j in 2:6){
  lines(levels1[j,], col=j, lwd=2)
}
legend("topright", legend=labels, col=1:6, lwd=2)

#Plot for starting state 2
levels2 <- simulate.chain(trials, n, P, X0=2)


plot(levels2[1,], type='l', xlim=c(0,n+1), ylim=c(0,1),
     xlab='Steps', ylab='Proportion', col=1, lwd=2,
     main="Proposal 2; starting at B")
for(j in 2:6){
  lines(levels2[j,], col=j, lwd=2)
}
legend("topright", legend=labels, col=1:6, lwd=2)

#Plot for starting at 1 or 2
levels_random <- matrix(0, nrow=6, ncol=n+1)
for(j in 1:1000){
  X <- numeric(n+1)
  X[1] <- ifelse(runif(1) > 0.5, 1, 2)
  levels_random[X[1], 1] <- levels_random[X[1], 1] + 1
  
  for(i in 1:n){
    p <- P[X[i], ]
    X[i+1] <- sample(1:6, 1, prob=p)
    levels_random[X[i+1], i+1] <- levels_random[X[i+1], i+1] + 1
  }
}
levels_random <- levels_random / 1000




plot(levels_random[1,], type='l', xlim=c(0,n+1), ylim=c(0,1),
     xlab='Steps', ylab='Proportion', col=1, lwd=2,
     main="Proposal 3; starting at A or B with equal chance")
for(j in 2:6){
  lines(levels_random[j,], col=j, lwd=2)
}
legend("topright", legend=labels, col=1:6, lwd=2)

################################################################################

