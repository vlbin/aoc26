let get_index next_char pattern =
  match List.find_index (fun a -> next_char = a) pattern with
  | None -> -1
  | Some i -> i

let index_compare pattern a b =
  let idx_a = get_index a pattern in
  let idx_b = get_index b pattern in
  let idx_a_adj = if idx_a = 0 then idx_a + List.length pattern else idx_a in
  let idx_b_adj = if idx_b = 0 then idx_b + List.length pattern else idx_b in
  if idx_a_adj < idx_b_adj then 1 else if idx_a > idx_b_adj then -1 else 0

let sort_instrs pattern program =
  List.sort (fun a b -> index_compare pattern a b) program

let rec solve pattern index acc program =
  match program with
  | instr :: rest ->
      let next_index = get_index instr pattern in
      let steps =
        if next_index - index <= 0 then next_index - index + List.length pattern
        else next_index - index
      in
      let next_acc = acc + steps in
      solve pattern next_index next_acc rest
  | [] -> acc

let () =
  let pattern = [ 'r'; 'o'; 'y'; 'g'; 'b'; 'v' ] in
  let program = Util.line_to_list Sys.argv.(1) in

  let p1 = solve pattern 0 0 program in
  let p2 = solve pattern 0 0 (sort_instrs pattern program) in

  Printf.printf "Part 1: %d\n" p1;
  Printf.printf "Part 2: %d\n" p2
