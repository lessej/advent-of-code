open Ocaml_2026.Lib

let filename = "input/d3.txt"

let find_trees lines =
  let rec loop trees r = function
    | [] -> trees
    | curr::rest ->
        let curr = curr 
          |> String.to_seq 
          |> List.of_seq 
          |> List.mapi (fun i c -> (i, c))
          |> List.fold_left (fun acc (i, c) ->
              if c = '#' then i::acc else acc) []
          |> List.map (fun x -> (x, r))
        in
        loop (trees @ curr) (r + 1) rest
  in
  loop [] 0 lines

let rec combo_pairs = function
  | [] | [_] -> []
  | curr::rest ->
      List.map (fun el -> (curr, el)) rest
      @ combo_pairs rest

let square_from_pair (a,b) (x,y) =
  let (dx, dy) = (x - a, y - b) in
  let p3 = if (a + x - dy) mod 2 = 0 && (b + y + dx) mod 2 = 0 then 
    ((a + x - dy) / 2, (b + y + dx) / 2) 
  else (-1, -1) in
  let p4 = if (a + x + dy) mod 2 = 0 && (b + y - dx) mod 2 = 0 then
    ((a + x + dy) / 2, (b + y - dx) / 2) 
  else (-1, -1) in
  (a,b)::(x,y)::p3::p4::[]

let rec check_square grid = function
  | [] -> true
  | (x, y)::rest ->
    let rows = Array.length grid in
    let cols = Array.length grid.(0) in
    if 
      x < 0 || x >= rows || 
      y < 0 || y >= cols || 
      grid.(y).(x) <> '#' then false 
    else
      check_square grid rest

(* 
   make combos of two points
   assume they're the midpoints of a square
   calc other two points and check the four items
*)
let p2 lines =
  let grid = lines
    |> List.map (fun line ->
        line |> String.to_seq |> Array.of_seq)
    |> Array.of_list
  in

  let squares = find_trees lines
    |> combo_pairs
    |> List.map (fun (p1, p2) ->
        square_from_pair p1 p2 )
  in

  squares
    |> List.filter (fun square -> check_square grid square)
    |> List.map (fun square -> List.sort compare square)
    |> List.sort_uniq compare
    |> List.length

let p1 lines =
  let rows = List.length lines in
  let cols = lines |> List.hd |> String.length in

  let grid = lines
    |> List.map (fun line ->
        line |> String.to_seq |> Array.of_seq)
    |> Array.of_list
  in

  let rec find_squares r c count =
    if c >= cols then find_squares (r + 1) 0 count else
    if r >= rows then count else
    if grid.(r).(c) <> '#' then find_squares r (c + 1) count else
      let rec in_row j rem_count =
        if j >= cols then rem_count else
        if grid.(r).(j) <> '#' then in_row (j + 1) rem_count else
        let bx = r + (j - c) in
        if bx >= rows then rem_count else
          let rem_count = if
            grid.(bx).(c) = '#' && grid.(bx).(j) = '#' then rem_count + 1
          else rem_count in
          in_row (j + 1) rem_count
      in
      find_squares r (c + 1) (count + in_row (c + 1) 0)
    in
  
  find_squares 0 0 0

let () = 
  let lines = read_lines filename in 
  let p1_res = p1 lines in
  Printf.printf "The answer for part 1 is: %d\n" p1_res;
  let p2_res = p2 lines in
  Printf.printf "The answer for part 2 is: %d\n" p2_res;
  ();
