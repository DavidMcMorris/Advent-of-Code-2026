input_file <- "input.txt"
input <- readLines(input_file) |> strsplit(split = "") |> unlist()

roygbv <- "roygbv" |> strsplit(split = "") |> unlist()
input <- match(input, roygbv) - 1

dists <- diff(input)
non_pos <- which(dists <= 0)
dists[non_pos] <- ((dists[non_pos] - 1) %% 6) + 1
p1_total <- (sum(dists) + input[1]) |> print()

dists_away <- ((input - 1) %% 6) + 1