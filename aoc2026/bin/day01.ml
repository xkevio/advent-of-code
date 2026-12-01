let input =
  In_channel.with_open_text "day01.txt" In_channel.input_lines
  |> List.map int_of_string

let count x list =
  List.fold_left (fun acc e -> if x = e then acc + 1 else acc) 0 list
  
let day01 sort =  
  input |> List.sort_uniq sort |> List.take 3 |> List.fold_left ( * ) 1

let () =
  print_int (day01 (fun a b -> count b input - count a input));
  print_newline ();
  print_int (day01 (fun a b -> count a input - count b input));
  print_newline ()
