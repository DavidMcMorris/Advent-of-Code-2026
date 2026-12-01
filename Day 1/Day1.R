input_file <- "input.txt"
input <- scan(input_file)

freq <- input |> table() |> sort() |>  names() |> as.numeric()
len <- length(freq)
part1 <- prod(freq[(len - 2):len]) |> print()
part2 <- prod(freq[1:3]) |> print()