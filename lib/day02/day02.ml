let get_index next_char pattern =
  Option.value (List.find_index (fun a -> next_char = a) pattern) ~default:(-1)

let lap_index pattern index = if index = 0 then List.length pattern else index

let index_compare pattern a b =
  let idx_a = get_index a pattern |> lap_index pattern in
  let idx_b = get_index b pattern |> lap_index pattern in
  compare idx_b idx_a

let sort_instrs pattern program = List.sort (index_compare pattern) program

let solve_fold pattern program =
  List.fold_left
    (fun (acc, index) instr ->
      let next_index = get_index instr pattern in
      let index_diff = next_index - index in
      let steps =
        if index_diff <= 0 then index_diff + List.length pattern else index_diff
      in
      (acc + steps, next_index))
    (0, 0) program
  |> fst

let () =
  let pattern = [ 'r'; 'o'; 'y'; 'g'; 'b'; 'v' ] in
  let program = Util.line_to_list Sys.argv.(1) in

  let p1 = solve_fold pattern program in
  let p2 = solve_fold pattern (sort_instrs pattern program) in

  Printf.printf "Part 1: %d\n" p1;
  Printf.printf "Part 2: %d\n" p2
