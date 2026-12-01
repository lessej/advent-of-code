open Ocaml_2015.Lib

let filename = "bin/input/d12.txt"

let is_digit_or_neg c = c = '-' || (c >= '0' && c <= '9')

let chars_to_num = function
  | [] -> 0
  | l ->
      List.rev l
        |> List.to_seq
        |> String.of_seq
        |> int_of_string

let sum_json json =
  let rec sum s n = function
    | [] -> s
    | c::rest when is_digit_or_neg c ->
        sum s (c::n) rest
    | _::rest ->
        sum (s + chars_to_num n) [] rest
  in
  sum 0 [] json

(*

sums = [(is_red, sum)]
when { -> add new sum to end of list
when } -> fold sum to next level if no red
*)

let is_red l =
  match List.nth_opt l 2 with
  | Some 'd' ->
      if List.nth l 0 = 'e' then true
      else false
  | None | Some _ -> false

let find_nums json =
  let rec sum idxs n i = function
    | [] -> idxs
    | c::rest when is_digit_or_neg c ->
        sum idxs (c::n) (i+1) rest
    | _::rest ->
        match n with
        | [] -> sum idxs [] (i + 1) rest
        | num_str ->
            sum (((i, chars_to_num num_str)::idxs)) [] (i + 1) rest
  in
  sum [] [] 0 json

let rng_red json =
  let rec find reds_i ranges prog_ranges i = function
    | [] -> (reds_i, ranges)
    (* | c::rest when is_digit_or_neg c -> *)
    (*     let (j, num) = find_num [] i (c::rest) in *)
    (*     find (((i, num)::nums)) reds_i ranges prog_ranges j rest *)
    | 'r'::rest when is_red rest ->
        find (i::reds_i) ranges prog_ranges (i + 1) rest
    | '{'::rest ->
        find reds_i ranges (i::prog_ranges) (i + 1) rest
    | '}'::rest ->
        begin match prog_ranges with
        | [] -> failwith "error"
        | rs::rest_prog_ranges ->
            find reds_i ((rs, i)::ranges) rest_prog_ranges (i + 1) rest
        end
    | _::rest ->
        find reds_i ranges prog_ranges (i + 1) rest
  in
  find [] [] [] 0 json

let p2 lines =
  let json = List.fold_left (fun acc l ->
    let l = String.to_seq l
      |> List.of_seq
    in
    acc @ l
  ) [] lines
  in
  let (reds_i, ranges) = rng_red json in
  let nums = find_nums json in

  List.iter (fun (rs,re) ->
    Printf.printf "(%d, %d)\n" rs re;
  ) ranges;

  List.iter (fun (i, num) ->
    Printf.printf "i: %d, num: %d\n" i num;
  ) nums;

  

  let ranges = List.filter (fun (rs, re) -> 
    not (List.exists (fun i -> i >= rs && i <= re) reds_i)
  ) ranges
  in

  let nums = List.filter (fun (i, _) ->
    List.exists (fun (rs, re) -> i >= rs && i <= re) ranges
  ) nums
  in

  print_endline "after: ";

  List.iter (fun (rs,re) ->
    Printf.printf "(%d, %d)\n" rs re;
  ) ranges;


  List.iter (fun (i, num) ->
    Printf.printf "i: %d, num: %d\n" i num;
  ) nums;

  let total = List.fold_left (fun acc (_, n) ->
    acc + n
  ) 0 nums
  in

  Printf.printf "Total: %d\n" total;

  total

let p1 lines =
  List.fold_left (fun acc l ->
    let l = String.to_seq l
      |> List.of_seq
    in
    acc @ l
  ) [] lines
    |> sum_json


let () =
  let lines = read_lines filename in
  let p1_res = p1 lines in
  Printf.printf "The answer for part 1 is: %d\n" p1_res;
  let p2_res = p2 lines in
  Printf.printf "The answer for part 2 is: %d\n" p2_res;
  ()
