day02 <- "roygbv"
day02 <- unlist(strsplit(day02, ""))

# examples
# instructions <- "roygbv"
# instructions <- "vbgyor"
# instructions <- "vvvvvv"

instructions <- readLines("./inputs/input_day02.txt")
instructions <- unlist(strsplit(instructions, ""))

## PART 1 ----------------------------------------------------------------------

temp_pos <- 1
distance_travelled <- 0

for (instruction in instructions) {
  
  new_pos <- which(day02 == instruction)
  
  # if in current "chunk": add distance
  if (temp_pos < new_pos) {
    distance_travelled <- distance_travelled + new_pos - temp_pos
    # otherwise: add remaining distance to end, plus new steps
  } else {
    distance_travelled <- distance_travelled + length(day02) - temp_pos + new_pos
  }
  
  temp_pos <- new_pos
}

distance_travelled

## PART 2 ----------------------------------------------------------------------

# examples
# instructions <- "rybryb"
# instructions <- "vrvbvg"
# instructions <- "groovyyoyo"
# instructions <- unlist(strsplit(instructions, ""))

# starting at r, the longest distance can be reached by visiting all 
c(day02[1], rev(day02[-1]))

# going from the same letter to the same letter is
length(day02)

# so, it's the number of same letter transitions * letters, plus the 
# transitions between letters
# y is actually not used - only 5 letters
table(instructions)

# table of all letters, including missing ones
all_letters <- table(instructions)[c(day02[1], rev(day02[-1]))]
all_letters[is.na(names(all_letters))] <- 0
names(all_letters) <- c(day02[1], rev(day02[-1]))

# all max steps
distance_travelled <- 
  all_letters[1] * length(day02) + sum((all_letters[-1][which(all_letters[-1] > 0)] - 1) * length(day02))

# now: transitions:
# + 5 for adjacent letters, +4 when there's gap of 1 between letters etc.
# (this is stupid, I could hardcode this for the one missing letter ...)
reduce_distance_by <- 0

for (i in 1:(length(all_letters) - 1)) {
  if (all_letters[i + 1] > 0) {
    distance_travelled <- distance_travelled + length(day02) - 1 - reduce_distance_by
    reduce_distance_by <- 0
  } else {
    # only takes effect when we reach next valid letter
    reduce_distance_by <- reduce_distance_by + 1
  }
}

distance_travelled
