let lines_to_ints path =
  let contents = In_channel.with_open_bin path In_channel.input_all in
  String.split_on_char '\n' contents
  |> List.filter (fun v -> v <> "")
  |> List.map int_of_string

let line_to_list path =
  let contents = In_channel.with_open_bin path In_channel.input_all in
  String.fold_right (fun c acc -> c :: acc) contents []
  |> List.filter (fun v -> v <> '\n')

let lines_to_grid path =
  let contents = In_channel.with_open_bin path In_channel.input_all in
  String.split_on_char '\n' contents
  |> List.filter (fun v -> v <> "")
  |> List.map (fun line -> List.init (String.length line) (String.get line))

let time label f =
  let start = Unix.gettimeofday () in
  let result = f () in
  Printf.printf "%s: %.3f µs\n" label
    ((Unix.gettimeofday () -. start) *. 1_000_000.);
  result
