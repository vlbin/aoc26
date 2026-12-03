let has_rotated_square (ri, ci) size rotation trees =
  let points =
    [
      (ri, ci);
      (ri + rotation, ci + size);
      (ri + size + rotation, ci + size - rotation);
      (ri + size, ci - rotation);
    ]
  in
  List.length (List.filter_map (fun t -> Hashtbl.find_opt trees t) points) = 4

let rec find_squares trees size max_size rotation acc =
  if size = max_size then acc
  else
    let count =
      Hashtbl.fold
        (fun (ri, ci) _ acc' ->
          if has_rotated_square (ri, ci) size rotation trees then acc' + 1
          else acc')
        trees 0
    in

    find_squares trees (size + 1) max_size rotation (acc + count)

let rec find_rotated_squares trees size max_size rotation max_rotation acc =
  if rotation = max_rotation + 1 then acc
  else
    let count = find_squares trees size max_size rotation acc in
    find_rotated_squares trees size max_size (rotation + 1) max_rotation count

let () =
  let input = Util.lines_to_grid Sys.argv.(1) in
  let tree_coordinates_list =
    List.mapi
      (fun ri r ->
        List.mapi (fun ci c -> if c = '#' then Some (ri, ci) else None) r)
      input
    |> List.flatten |> List.filter Option.is_some |> List.map Option.get
  in
  let tree_coordinates = Hashtbl.create 10000 in
  List.iter (fun t -> Hashtbl.add tree_coordinates t 1) tree_coordinates_list;

  let count1 =
    find_rotated_squares tree_coordinates 1 (List.length input) 0 0 0
  in
  let count2 =
    find_rotated_squares tree_coordinates 1 (List.length input) 0
      (List.length input) 0
  in

  Printf.printf "Part 1: %d\n" count1;
  Printf.printf "Part 2: %d\n" count2
