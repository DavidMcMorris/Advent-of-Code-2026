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
    coords <- cbind(c(r, i), c(c + d, c + d))
    if (max(coords) <= dims[1]) {
      if (identical(input[coords], rep("#", 2))) {
        squares <- squares + 1
      }
    }
  }
  squares
}

# rotated_square_finder <- function(r, c) {
#   squares <- 0
#   trees <- all_trees[all_trees[, 2] < c & all_trees[, 1] > r, ]
#   for (i in seq_len(nrow(trees))){
#     dr <- trees[i, 1] - r
#     dc <- trees[i, 2] - r
#     coords <- cbind()
#   }
# }

total <- 0
for (k in seq_len(nrow(all_trees))) {
  total <- total + square_finder(all_trees[k, 1], all_trees[k, 2])
}

print(total)