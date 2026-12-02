type color = Red | Orange | Yellow | Green | Blue | Violet

let colors = [ Red; Orange; Yellow; Green; Blue; Violet ]
let n_colors = List.length colors

let char_to_color = function
  | 'r' -> Red
  | 'o' -> Orange
  | 'y' -> Yellow
  | 'g' -> Green
  | 'b' -> Blue
  | 'v' -> Violet
  | c -> failwith (Printf.sprintf "unknown color %C" c)

let index_of color = Option.get (List.find_index (( = ) color) colors)
let lap_index index = if index = 0 then n_colors else index

let index_compare a b =
  let idx_a = index_of a |> lap_index in
  let idx_b = index_of b |> lap_index in
  compare idx_b idx_a

let solve program =
  List.fold_left
    (fun (acc, index) color ->
      let next_index = index_of color in
      let index_diff = next_index - index in
      let steps =
        if index_diff <= 0 then index_diff + n_colors else index_diff
      in
      (acc + steps, next_index))
    (0, 0) program
  |> fst

let () =
  let program = List.map char_to_color (Util.line_to_list Sys.argv.(1)) in

  let p1 = solve program in
  let p2 = solve (List.sort index_compare program) in

  Printf.printf "Part 1: %d\n" p1;
  Printf.printf "Part 2: %d\n" p2
