## PART 1 ----------------------------------------------------------------------

map <- do.call("rbind", strsplit(readLines("inputs/input_day03_exp3.txt"), ""))

all_trees <- which(map == "#", arr.ind = TRUE)

# For every tree pair on the same row, check whether we can find two trees 
# with matching y positions in another row
tree_rows <- unique(all_trees[ , 1])

n_trees <- 0

for (tree_row in tree_rows) {
  temp_trees <- all_trees[all_trees[ , 1] == tree_row, ]
  
  for (tree in 1:(nrow(temp_trees) - 1)) {
    
    # pair with all following trees
    for (tree_pair in (tree + 1):nrow(temp_trees)) {
      
      target_cols <- c(temp_trees[tree, 2], temp_trees[tree_pair, 2])
      # can we find these cols in the row that is the same distance away 
      # as the tree pair?
      row_to_search <- tree_row + abs(diff(target_cols))
      
      n_trees <- n_trees +
        all(target_cols %in% all_trees[all_trees[ , 1] == row_to_search, 2])
      
    }
    
  }
  
}

n_trees

## PART 2 ----------------------------------------------------------------------

# Doesn't work yet

# identify rotated squares
# I don't think I have any other choice than checking all combinations of 4 
# trees? In an earlier attempt, that failed because I couldn't compute so many 
# permutations at the same time. But looping one at a time might be fine.
euclidean <- function(coord1, coord2) {
  return(
    as.numeric(sqrt(((coord2[1] - coord1[1])^2 + (coord2[2] - coord1[2])^2)))
  )
} 

# coordinates is a list of 4, but I don't check this to save one if statement :-)
is_square <- function(coordinates) {
  # 4 distances between all coordinates must be the same, and the other 2 also 
  # must be the same (diagonals)
  all_pairs <- combn(4, 2)
  distances <- vector("numeric", ncol(all_pairs))
  
  for(pair in 1:ncol(all_pairs)) {
    
    distances[pair] <- 
      euclidean(
        coordinates[[all_pairs[1, pair]]], 
        coordinates[[all_pairs[2, pair]]]
      )
    
  }
  
  # floating point precision issue?
  # round to 4 digits
  distances <- round(distances, 2)
  
  # relax constraints: at least 4 distances must be equal
  # (it does not have to be all 90 degree angles)
  return(
    max(table(distances)) >= 4  
  )
  
  # return(
  #   all(c(4, 2) %in% table(distances)) |
  #     # all distances may be the same?
  #     all(table(distances) == 6)
  # )
  
}

n_squares <- 0

tree_fours <- combn(25, 4)
all_checks <- data.frame(
  tree1 = vector("numeric", ncol(tree_fours)),
  tree2 = vector("numeric", ncol(tree_fours)),
  tree3 = vector("numeric", ncol(tree_fours)),
  tree4 = vector("numeric", ncol(tree_fours)),
  is_square = vector("logical", ncol(tree_fours))
)

counter <- 1

for (tree1 in 1:(nrow(all_trees) - 3)) {
  
  for(tree2 in (tree1 + 1):(nrow(all_trees) - 2)) {
    
    for(tree3 in (tree2 + 1):(nrow(all_trees) - 1)) {
      
      for(tree4 in (tree3 + 1):nrow(all_trees)) {
        
        all_checks$tree1[counter] <- tree1
        all_checks$tree2[counter] <- tree2
        all_checks$tree3[counter] <- tree3
        all_checks$tree4[counter] <- tree4
        
        temp_is_square <- is_square(
          list(
            all_trees[tree1, ],
            all_trees[tree2, ],
            all_trees[tree3, ],
            all_trees[tree4, ]
          )
        )
        
        n_squares <- n_squares + temp_is_square
        
        all_checks$is_square[counter] <- temp_is_square
        
        counter <- counter + 1
        
      }
      
    }
    
  }
  
}

n_squares
