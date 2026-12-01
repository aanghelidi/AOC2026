let parse path =
  In_channel.with_open_text path In_channel.input_lines
  |> List.map int_of_string

let count ids =
  let counter = Hashtbl.create 1000 in
  List.iter
    (fun id ->
      let n = Option.value (Hashtbl.find_opt counter id) ~default:0 in
      Hashtbl.replace counter id (n + 1))
    ids;
  Hashtbl.to_seq counter |> List.of_seq

let top cmp n counts = counts |> List.sort cmp |> List.take n
let by_count_descending (_, a) (_, b) = compare b a
let by_count_ascending (_, a) (_, b) = compare a b
let score ids = List.fold_left (fun acc (id, _) -> acc * id) 1 ids

let () =
  let counts = parse "day01/input.txt" |> count in

  let ans = counts |> top by_count_descending 3 |> score in
  Printf.printf "Part 1: %d\n" ans;

  let ans2 = counts |> top by_count_ascending 3 |> score in
  Printf.printf "Part 2: %d\n" ans2
