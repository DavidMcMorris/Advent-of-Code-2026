input_file <- "input.txt"
input_lets <- readLines(input_file) |> strsplit(split = "") |> unlist()

roygbv <- "roygbv" |> strsplit(split = "") |> unlist()
input <- match(input_lets, roygbv) - 1

dist_mod <- function(x) {
  ((x - 1) %% 6) + 1
}

p1_dists <- diff(input)
non_pos <- which(p1_dists <= 0)
p1_dists[non_pos] <- dist_mod(p1_dists[non_pos])
p1_total <- (sum(p1_dists) + input[1]) |> print()

in_tab <- table(input)
in_tab <- data.frame(val = as.numeric(names(in_tab)), freq = as.numeric(in_tab))

p2_dist_mat <- NULL
while (nrow(in_tab > 1)) {
  p2_dists <- dist_mod(in_tab$val)
  ind <- which(p2_dists == max(p2_dists))
  add_on <- rbind(c(p2_dists[ind], 1), c(6, (in_tab[ind, 2]) - 1))
  p2_dist_mat <- rbind(p2_dist_mat, add_on)
  num <- in_tab[ind, 1]
  in_tab <- in_tab[-ind, ]
  in_tab$val <- in_tab$val - num
}

p2_total <- apply(p2_dist_mat, 1, prod) |> sum() |> print()