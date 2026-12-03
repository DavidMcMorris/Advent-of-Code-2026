input_file <- "sample.txt"
input <- readLines(input_file) |> strsplit(split = "") |> unlist()

roygbv <- "roygbv" |> strsplit(split = "") |> unlist()
input <- match(input, roygbv) - 1