let top_three comparator list = List.sort comparator list |> List.take 3
let product list = List.fold_left (fun acc (v, _) -> acc * v) 1 list

let count_occurrences list =
  let occs = Hashtbl.create 1000 in
  List.iter
    (fun i ->
      let count = Option.value (Hashtbl.find_opt occs i) ~default:0 + 1 in
      Hashtbl.replace occs i count)
    list;
  Hashtbl.to_seq occs |> List.of_seq

let solve comparator input =
  count_occurrences input |> top_three comparator |> product

let part1 = solve (fun (_, o1) (_, o2) -> compare o2 o1)
let part2 = solve (fun (_, o1) (_, o2) -> compare o1 o2)

let () =
  let input = Util.lines_to_ints Sys.argv.(1) in
  Printf.printf "Part 1: %d\n" (part1 input);
  Printf.printf "Part 2: %d\n" (part2 input)
