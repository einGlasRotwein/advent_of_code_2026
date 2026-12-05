## FUNCTIONS -------------------------------------------------------------------

add_num <- function(a, b) {
  return(as.numeric(ifelse(a == 0, b, paste0(a, b))))
}

# [*A]
# multiply doesn't need a function

# [/A]
# divide doesn't need a function

# [A->B]
replace_num <- function(num, a, b) {
  num_string <- as.character(num)
  return(as.numeric(gsub(a, b, num_string)))
}

# [oct]
# this is "simply" (I won't waste time writing a function myself ...)
# as.numeric(sprintf("%o", 172))

# [bksp]
remove_num <- function(num) {
  split_num <- strsplit(as.character(num), "")
  return(
    sapply(split_num, function(x) {
      x <- x[-length(x)]
      ifelse(length(x) == 0, 0, as.numeric(paste0(x, collapse = "")))
    })
  )
}

# list of buttons
day05 <- readLines("inputs/input_day05.txt")
day05 <- unlist(strsplit(day05, " "))

# all combinations of 3 button presses
possible_presses <- 
  expand.grid(
    btn1 = 1:length(day05),
    btn2 = 1:length(day05),
    btn3 = 1:length(day05),
    result = NA
  )

for (i in 1:nrow(possible_presses)) {
  
  num <- 0
  
  for (btn_no in 1:(ncol(possible_presses) - 1)) {
    
    temp_button <- day05[possible_presses[i, btn_no]]
    
    if (grepl("\\[[0-9]+\\]", temp_button)) { # add
      num <- add_num(num, as.numeric(gsub("(\\[|\\])", "", temp_button)))
    } else if (grepl("\\[[*0-9]+\\]", temp_button)) { # multiply
      num <- num * as.numeric(gsub("(\\[|\\]|\\*)", "", temp_button))
    } else if (grepl("\\[[/0-9]+\\]", temp_button)) { # divide
      num <- floor(num / as.numeric(gsub("(\\[|\\]|\\/)", "", temp_button)))
    } else if (grepl("->", temp_button)) { # replace
      num <- replace_num(
        num, 
        gsub("\\[", "", sub("\\->.*", "", temp_button)), 
        gsub("\\]", "", sub('.*->', '', temp_button))
      )
    } else if (temp_button == "[oct]") {
      num <- as.numeric(sprintf("%o", num)) 
    } else if (temp_button == "[bksp]") {
      num <- remove_num(num)
    }
    
  }
  
  possible_presses$result[i] <- num
  
}

sum(unique(possible_presses$result))

## PART 2 ----------------------------------------------------------------------

# there can only be 10000 unique 0 digit numbers (0 included)
# we try the numbers we can reach with one button press - keep track of the 
# unique numbers we have, try every button press on these etc. 
# - until no more unique numbers are added

temp_nums <- 0
unique_nums <- 0

# try every button on every number

while(length(temp_nums) != 0) {
  temp_new_nums <- vector("list", length(day05))
  
  for (i in seq_along(day05)) {
    
    btn <- day05[i]
    
    if (grepl("\\[[0-9]+\\]", btn)) { # add
      temp_new_nums[[i]] <- add_num(temp_nums, as.numeric(gsub("(\\[|\\])", "", btn)))
    } else if (grepl("\\[[*0-9]+\\]", btn)) { # multiply
      temp_new_nums[[i]] <- temp_nums * as.numeric(gsub("(\\[|\\]|\\*)", "", btn))
    } else if (grepl("\\[[/0-9]+\\]", btn)) { # divide
      temp_new_nums[[i]] <- floor(temp_nums / as.numeric(gsub("(\\[|\\]|\\/)", "", btn)))
    } else if (grepl("->", btn)) { # replace
      temp_new_nums[[i]] <- replace_num(
        temp_nums, 
        gsub("\\[", "", sub("\\->.*", "", btn)), 
        gsub("\\]", "", sub('.*->', '', btn))
      )
    } else if (btn == "[oct]") {
      temp_new_nums[[i]] <- as.numeric(sprintf("%o", temp_nums)) 
    } else if (btn == "[bksp]") {
      temp_new_nums[[i]] <- remove_num(temp_nums)
    }
    
  }
  
  temp_new_nums <- unique(unlist(temp_new_nums))
  # remove all numbers with more than 4 digits
  temp_new_nums <- temp_new_nums[temp_new_nums <= 9999]
  temp_nums <- temp_new_nums[!temp_new_nums %in% unique_nums]
  unique_nums <- c(unique_nums, temp_nums)
}

sum(unique_nums)
