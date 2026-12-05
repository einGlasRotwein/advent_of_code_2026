day04 <- readLines("./inputs/input_day04.txt")
day04 <- strsplit(day04, "")

## PART 1 ----------------------------------------------------------------------

# for each instruction, check the minimum number of chunks
min_instructions <- vector("numeric", length(day04))

for (i in seq_along(day04)) {
  
  temp_barcode <- day04[[i]]
  temp_barcode[temp_barcode == "?"] <- NA
  continue_chunking <- TRUE
  n_chunks <- 1
  
  while(continue_chunking) {
    
    temp_split <- split(temp_barcode, ceiling(seq_along(temp_barcode)/n_chunks))
    
    # fill missing elements with NA
    temp_split <- 
      lapply(temp_split, function(x) {
        if (length(x) < n_chunks) {
          x <- c(x, rep(NA, n_chunks - length(x)))
        } else {
          x
        }
      })
    
    # are all chunks equal? (ignoring NAs)
    unique_chunks <- unique(do.call("rbind", temp_split))
    
    if (
      all(
        apply(unique_chunks, 2, function(x) {
          length(unique(x[!is.na(x)])) == 1 |
            all(is.na(x))
        })
      )
    ) {
      min_instructions[i] <- n_chunks
      continue_chunking <- FALSE
    } else {
      n_chunks <- n_chunks + 1
    }
    
  }
  
}

sum(min_instructions)

## PART 2 ----------------------------------------------------------------------

# If I'm lucky, I can just paste the whole thing into one barcode and the 
# code will still work ....
temp_barcode <- unlist(day04)
temp_barcode[temp_barcode == "?"] <- NA
continue_chunking <- TRUE
n_chunks <- 1

while(continue_chunking) {
  
  temp_split <- split(temp_barcode, ceiling(seq_along(temp_barcode)/n_chunks))
  
  # fill missing elements with NA
  temp_split <- 
    lapply(temp_split, function(x) {
      if (length(x) < n_chunks) {
        x <- c(x, rep(NA, n_chunks - length(x)))
      } else {
        x
      }
    })
  
  # are all chunks equal? (ignoring NAs)
  unique_chunks <- unique(do.call("rbind", temp_split))
  
  if (
    all(
      apply(unique_chunks, 2, function(x) {
        length(unique(x[!is.na(x)])) == 1 |
          all(is.na(x))
      })
    )
  ) {
    min_instructions <- n_chunks
    continue_chunking <- FALSE
  } else {
    n_chunks <- n_chunks + 1
  }
  
}

min_instructions
