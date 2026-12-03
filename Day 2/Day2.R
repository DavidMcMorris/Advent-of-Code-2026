input_file <- "input.txt"
input <- readLines(input_file) |> strsplit(split = "") |> unlist()

roygbv <- "roygbv" |> strsplit(split = "") |> unlist()
input <- match(input, roygbv) - 1

dists <- diff(input)
neg_inds <- which(dists < 0)
dists[which(dists == 0)] <- 6
dists[neg_inds] <- dists[neg_inds] %% 6
p1_total <- (sum(dists) + input[1]) |> print()