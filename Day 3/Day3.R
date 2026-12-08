input_file <- "input.txt"

len <- readLines(input_file, 1) |> nchar()
input <- read.table(input_file, comment.char = "") |>
  as.matrix() |>
  strsplit(split = "") |>
  unlist() |>
  matrix(ncol = len, byrow = TRUE)

dims <- dim(input)
all_trees <- which(input == "#") |> arrayInd(dims)

square_finder <- function(r, c) {
  squares <- 0
  trees <- which(input[, c] == "#")
  for (i in trees[trees > r]) {
    d <- i - r
    coords <- cbind(c(i, r, i), c(r, c + d, c + d))
    if (max(coords) <= dims[1]) {
      if (identical(input[coords], rep("#", 3))) {
        squares <- squares + 1
      }
    }
  }
  squares
}

total <- 0
for (k in seq_len(nrow(all_trees))) {
  total <- total + square_finder(all_trees[k, 1], all_trees[k, 2])
}

print(total)