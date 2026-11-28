#----------------- declare function
prisoners.escape <- function(n){
  
  prisoners <- seq(1,n)
  
  counter <- 0 # leader counts of lamp: on
  flag <- 1 # control while-loop
  checkin.pris <- c() # vector of prisoners that have turned on the lamp
  lamp <- 0 # begin with lamp: off
  n.reps <- 0 # number of room visits
  
  while (counter < (n-1)){
    
    # if (n.reps %% 100 == 0){
    #   print(n.reps)
    # }
    
    # choose a prisoner
    idx <- sample.int(n, 1)
    
    if ((is.element(idx,checkin.pris)==F) & (idx != n)){
      
      # if prisoner has not turned on the lamp already
      if (lamp == 0){
        # if the lamp is off
        lamp <- 1 # turns on the lamp
        checkin.pris <- c(checkin.pris, idx)
      }
      
    }
    
    if (idx == n){ # when the leader gets in the room
      
      if (lamp == 1){ # if the lamp is open
        lamp <- 0 # turns off the lamp
        counter <- counter + 1 # increases the counter until it reaches (n-1)
      }
      
    }
    
    n.reps <- n.reps + 1 # count number of room visits (repetitions) 
    
  }
  
  return(n.reps)
}

#-------- dist. for n = 100
n <- 10
its <- 5000
times <- numeric(its)
for (i in 1:its){
  if (i%%100 == 0){
    print("...")
  }
  times[i] <- prisoners.escape(n)
}

plot(times)
plot(cumsum(times)/seq(1,its),type="l")
hist(times, freq = FALSE, breaks=25, col="blue", border ="white")


#-------- mean time scaling with no. of prisoners

num.pris <- seq(3,100,by=2)
means <- numeric(length(num.pris))

for (j in 1:length(num.pris)){
  
  if (j%%2 == 0){
    print("########################")
  }
  
  n <- num.pris[j]
  its <- 1000
  times <- numeric(its)
  for (i in 1:its){
    if (i%%1000 == 0){
      print("...")
    }
    times[i] <- prisoners.escape(n)
  }
  
  hist(times, freq = FALSE, breaks=25, col="blue", border ="white")
  means[j] <- mean(times)
  
}


plot(num.pris,means)
lines(num.pris,num.pris^2,col="red")





