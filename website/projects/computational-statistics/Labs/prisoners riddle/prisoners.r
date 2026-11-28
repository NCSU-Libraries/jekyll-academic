n <- 100 # number of prisoners
prisoners <- seq(1,n)

counter <- 0 # leader counts of lamp: on
flag <- 1 # control while-loop
checkin.pris <- c() # vector of prisoners that have turned on the lamp
lamp <- 0 # begin with lamp: off
n.reps <- 0 # number of room visits

while (counter < n-1){
  
  if (n.reps %% 10000 == 0){
    print(n.reps)
  }
  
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
    checkin.pris <- c(checkin.pris, idx)
    
  }
  
  n.reps <- n.reps + 1 # count number of room visits (repetitions) 
  
}

n.reps




