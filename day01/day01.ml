let top_three comparator list = List.sort comparator list |> List.take 3
let product list = List.fold_left (fun acc (v, _) -> acc * v) 1 list
let occurrences n l = List.filter (fun v -> v = n) l |> List.length

let rec count_occurrences list occs =
  match list with
  | a :: rest ->
      count_occurrences
        (List.filter (fun v -> v <> a) rest)
        ((a, occurrences a list) :: occs)
  | [] -> occs

let solve comparator input =
  count_occurrences input [] |> top_three comparator |> product

let part1 = solve (fun (_, o1) (_, o2) -> compare o2 o1)
let part2 = solve (fun (_, o1) (_, o2) -> compare o1 o2)

let () =
  let input = Util.lines_to_ints Sys.argv.(1) in
  Printf.printf "Part 1: %d\n" (part1 input);
  Printf.printf "Part 2: %d\n" (part2 input)
