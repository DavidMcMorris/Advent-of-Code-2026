input_file <- "input.txt"
input <- scan(input_file)

freq <- input |> table() |> sort() |>  names() |> as.numeric()
len <- length(freq)
x <- prod(freq[(len - 2):len]) |> print()