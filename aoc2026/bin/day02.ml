let input =
  String.trim (In_channel.with_open_text "day02.txt" In_channel.input_all)

let day02_p1 list =
  list |> String.to_seq
  |> Seq.map (fun s -> String.index "roygbv" s)
  |> Seq.fold_left (fun acc x -> acc + (6 - (Int.erem (acc - x) 6))) 0

let day02_p2 list =
  list |> String.to_seq
  |> Seq.map (fun s -> String.index "roygbv" s)
  |> Seq.map (fun s -> if s = 0 then 6 else s)
  |> List.of_seq |> List.sort (fun a b -> b - a)
  |> List.fold_left (fun acc x -> acc + (6 - (Int.erem (acc - x) 6))) 0

let () =
  print_int (day02_p1 input);
  print_newline ();
  print_int (day02_p2 input);
  print_newline ()
