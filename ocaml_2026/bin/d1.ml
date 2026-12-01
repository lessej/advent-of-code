open Ocaml_2026.Lib

let filename = "input/d1.txt"

module StringMap = Map.Make(String)

let get_ordered_counts lines = List.fold_left (fun counts id ->
    let count = match StringMap.find_opt id counts with
      | None -> 0
      | Some count -> count
    in
    StringMap.add id (count + 1) counts
  ) StringMap.empty lines
      |> StringMap.bindings
      |> List.sort (fun (_, a) (_, b) -> compare b a)

let p1 lines =
  get_ordered_counts lines
    |> take 3
    |> List.fold_left (fun acc (id, _) ->
        acc * (int_of_string id)
    ) 1

let p2 lines =
  get_ordered_counts lines
    |> List.rev
    |> take 3
    |> List.fold_left (fun acc (id, _) ->
        acc * (int_of_string id)
    ) 1

let () = 
  let lines = read_lines filename in 
  let p1_res = p1 lines in
  Printf.printf "The answer for part 1 is: %d\n" p1_res;
  let p2_res = p2 lines in
  Printf.printf "The answer for part 2 is: %d\n" p2_res;
  ();
