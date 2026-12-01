day01 <- as.numeric(readLines("./inputs/input_day01.txt"))

## PART 1 ----------------------------------------------------------------------

prod(as.numeric(names(sort(table(day01), decreasing = TRUE)[1:3])))

## PART 2 ----------------------------------------------------------------------

prod(as.numeric(names(sort(table(day01))[1:3])))
