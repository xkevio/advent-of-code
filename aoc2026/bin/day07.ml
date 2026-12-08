module StringMap = Map.Make(String)

let input = In_channel.with_open_text "day07.txt" In_channel.input_lines
type loc_instr = Direct of (int * int) | From of (string * (int * int)) | Between of (string * string)

let ( +: ) (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
let ( /: ) (x, y) d = (x / d, y / d)
let rec loc a instructions= match StringMap.find a instructions with
  | Direct (x, y) -> (x, y)
  | From (x, y) -> (loc x instructions) +: y
  | Between (x, y) -> ((loc x instructions) +: (loc y instructions)) /: 2

let parse_loc_instr input =
  let coords s = match List.map int_of_string (String.split_all ~sep:"," s) with
    | [x; y] -> (x, y)
    | _ -> invalid_arg "not a pair"
  in
  let input = input |> List.map(fun i -> match (String.split_all ~sep:" " i) with
    | name :: "is" :: "at" :: location :: _ -> (name, Direct (coords location))
    | name :: "is" :: location :: "from" :: point :: _ -> (name, From (point, coords location))
    | name :: "is" :: "between" :: p1 :: "and" :: p2 :: _ -> (name, Between (p1, p2))
    | _ -> ("_", Direct (0, 0))
  ) in 
  StringMap.of_list(input)

let () =
  let instructions = parse_loc_instr input in
  let p1 = loc "SHOVEL" instructions in
  (* let p2 = loc "X" instructions in *)
  print_int (Pair.fst p1);
  print_string ", ";
  print_int (Pair.snd p1);
  print_newline ()
  (* print_int (Pair.fst p2); *)
  (* print_string ", "; *)
  (* print_int (Pair.snd p2) *)
