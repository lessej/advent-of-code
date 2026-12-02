open Ocaml_2026.Lib

let filename = "input/d2.txt"

let to_idx instr = match instr with
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | c -> failwith (Printf.sprintf "Unexpected character: %c" c)

let rec move dists dist = function
  | [] -> dist
  | curr::rest ->
      let idx = to_idx curr in
      let dist = dist + dists.(idx) in
      let dists = Array.mapi (fun i _  ->
        if i = idx then 6 else
        (6 - idx + i) mod 6
      ) dists in
      move dists dist rest

let p2 instructions =
  let (rs, rest) = List.sort (fun a b ->
    compare (to_idx a) (to_idx b)
  ) instructions
    |> List.partition (fun c -> c = 'r')
  in
  let instructions = rs @ List.rev rest in
  let dists = Array.init 6 (fun i -> if i = 0 then 6 else i) in
  move dists 0 instructions

let p1 instructions =
  let dists = Array.init 6 (fun i -> if i = 0 then 6 else i) in
  move dists 0 instructions

let () = 
  let instructions = filename
    |> read_whole_file
    |> String.to_seq
    |> List.of_seq
  in
  
  let p1_res = p1 instructions in
  Printf.printf "The answer for part 1 is: %d\n" p1_res;
  let p2_res = p2 instructions in
  Printf.printf "The answer for part 2 is: %d\n" p2_res;
  ();
