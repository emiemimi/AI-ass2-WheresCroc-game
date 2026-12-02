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
    # if it does not exist, initialise croc probs matrix
    if(length(moveInfo$mem)==1){
        moveInfo$mem$croc_probs <- matrix(data = 1/40, nrow = nrow(probs[1]), ncol = ncol(probs[1]))
    }

    # check for dead tourists
    croc_pos = 0
    if(positions[1]<0){croc_pos = positions[1]*-1} # tourist 1 just died
    if(positions[2]<0){croc_pos = positions[2]*-1} # tourist 2 just died

    if(croc_pos!=0){ # if i know croc's exact position
        move_todo <- calculateMove(croc_pos, positions[3], edges)
    } else {
        # TODO
    }


    # if i just searched a waterhole and game's not over,
    # i know croc was not there (he just moved again though)
    if(moveInfo$moves[1]==0 || moveInfo$moves[2]==0){
        # TODO
    }

    return(moveInfo)
}

calculateMove <- function(goal, curr_pos, edges) {
    # find best move to get closer to and/or search croc's waterhole
    # todo: find which node takes me closer to croc, and if close enough to reach it, do a search?
    # when else would i want to do a search???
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

# use mem to store prob of croc being there for each waterhole, since they will be updated each turn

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
