input_file <- "input.txt"
input <- scan(input_file)

freq <- input |> table() |> sort() |> rev() |> names() |> as.numeric()
x <- prod(freq[1:3]) |> print()