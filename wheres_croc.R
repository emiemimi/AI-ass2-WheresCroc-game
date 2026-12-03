library("WheresCroc")

# 5 args:
#   - moveInfo: list of information about the move: two fields
#     "moves" (vector of numbers): two moves (valid numbers are neighbouring / current / "0" (=search current))
#     "mem" (list): to store information
#   - readings: vector giving salinity, phosphate and nitrogen readings
#   - positions: vector giving positions of the tourists and yourself
#     if w tourist has just been eaten, the position will be negative, then it'll become NA
#   - edges: matrix (2 col) giving the edge paths between waterholes, they go both ways and are only given once in the matrix
#   - probs: a list of 3 matrices giving mean and std dev for salinity, phosphate and nitrogen for each waterhole
# returns the first arg, with an updated moves vector
myFunction <- function (moveInfo, readings, positions, edges, probs) {
    nb_holes = nrow(probs$salinity)

    # check for just dead tourists -> i know croc's exact location
    croc_pos = 0
    if(positions[1]<0){croc_pos = positions[1]*-1} # tourist 1 just died
    if(positions[2]<0){croc_pos = positions[2]*-1} # tourist 2 just died
    if(croc_pos!=0){
        moveInfo$moves <- calculateMove(croc_pos, positions[3], edges) # TODO
        return(moveInfo)

    # if it does not exist, initialise croc probs vector
    if(is.null(moveInfo$mem$croc_probs)){
        moveInfo$mem$croc_probs <- rep(1, times = nb_holes)
    }

    # if i just searched a waterhole and game's not over,
    # i know croc was not there (he just moved again though)
    if(moveInfo$moves[1]==0 || moveInfo$moves[2]==0){
        # TODO
    }

    # update croc probs with potential croc move/stay
    previous = moveInfo$mem$croc_probs
    for(i in nb_holes){
        # TODO
    }

    # update croc probs with new reading
    normalise(moveInfo$mem$croc_probs)
    for(i in 1:40){
        sal = calculate_norm_prob_density(probs$salinity[i,1], probs$salinity[i,2], readings[1])
        phos = calculate_norm_prob_density(probs$phosphate[i,1], probs$phosphate[i,2], readings[2])
        nitro = calculate_norm_prob_density(probs$nitrogen[i,1], probs$nitrogen[i,2], readings[3])
        moveInfo$mem$croc_probs[i] = moveInfo$mem$croc_probs[i] * phos * sal * nitro
    }
    normalise(moveInfo$mem$croc_probs)

    # if tourists are alive, croc is not there -> those positions should be prob 0
    t1 = positions[1]
    t2 = positions[2]
    if(!is.na(t1) && t1>0){moveInfo$mem$croc_probs[t1] = 0}
    if(!is.na(t2) && t2>0){moveInfo$mem$croc_probs[t2] = 0}

    goal = which.max(moveInfo$mem$croc_probs)
    moveInfo$moves = calculateMove() #TODO

    return(moveInfo)
}

calculateMove <- function(goal, curr_pos, edges) { # todo: must return (move/stay, move/stay) or (move/stay, search)
    # find best move to get closer to and/or search croc's waterhole
    # todo: find which node takes me closer to croc: DFS? manhattan distance?
    # todo: if close enough to reach it, do a search?
    # when else would i want to do a search???
    # todo: store which node i'm searching, if any
}

calculate_norm_prob_density <- function(mean, std_dev, x){
    bottom = sqrt(2*pi*std_dev**2)
    exp_top = (x - mean)**2
    exp_bottom = 2*std_dev**2
    result = (1 / bottom) * exp(- exp_top / exp_bottom)
    return(result)
}

normalise <- function(vector){
    if(sum(vector)!=1){
        vector = vector / sum(vector)
    }
}

# testWC(myFunction, verbose = 0, returnVec = FALSE, n = 500, seed = 21, timeLimit = 300)
runWheresCroc(myFunction, doPlot = T, showCroc = T, pause = 1, verbose = T, returnMem = F, mem = NA)


# hidden state: croc's position
# emissions: water readings
# initial probabilities: 1/40 for all waterholes
# transition probabilities (croc move probabilities): ???
#       can only go from previous hole to its neighbours, or not move
#       if tourist just died, we know the exact current position
#       if we just searched a hole, we know croc's not there
# emission probabilities: the water readings???
#       if croc's water readings are too far off from a waterhole's mean and std dev,
#       then croc's def not there

# each turn: calculate which node has the highest prob of croc being there
# then calculate which of your neighbouring nodes is closest to it
# move: go to node closest to croc in terms of manhattan distance?
# add a threshold?
#   if a neighbouring waterhole has a high enough threshold,
#   move there and search
#   instead of double move

# ONE TURN:
# if a tourist has a negative position, it then becomes NA,
# else it moves to a neighbouring node (or stays in place)
# croc moves neighbouring node (or stays in place)
# if croc and a tourist end up in the same hole, tourist's position becomes negative
# water readings are updated
# myFunction is called to get the ranger's two moves:
#   ie. ranger can move twice, but searching a waterhole ("0") counts as a move