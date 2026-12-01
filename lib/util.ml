let lines_to_ints path =
  let contents = In_channel.with_open_bin path In_channel.input_all in
  String.split_on_char '\n' contents
  |> List.filter (fun v -> v <> "")
  |> List.map int_of_string
