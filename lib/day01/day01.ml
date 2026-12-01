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

let solve comparator list =
  count_occurrences list |> top_three comparator |> product

let part1 = solve (fun (_, o1) (_, o2) -> compare o2 o1)
let part2 = solve (fun (_, o1) (_, o2) -> compare o1 o2)

let () =
  let input = Util.time "parse" (fun () -> Util.lines_to_ints Sys.argv.(1)) in
  let p1 = Util.time "part 1" (fun () -> part1 input) in
  let p2 = Util.time "part 2" (fun () -> part2 input) in
  Printf.printf "Part 1: %d\n" p1;
  Printf.printf "Part 2: %d\n" p2
