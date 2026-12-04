type colour = Red | Orange | Yellow | Green | Blue | Violet

let colour_of_char_opt = function
  | 'r' -> Some Red
  | 'o' -> Some Orange
  | 'y' -> Some Yellow
  | 'g' -> Some Green
  | 'b' -> Some Blue
  | 'v' -> Some Violet
  | _ -> None

let parse path = In_channel.with_open_text path In_channel.input_lines

let barcode_of_line line =
  String.to_seq line |> Seq.map colour_of_char_opt |> Array.of_seq

let fits barcode size =
  let slots = Array.make size None in
  let n = Array.length barcode in
  let rec aux i =
    i = n
    ||
    match (barcode.(i), slots.(i mod size)) with
    | None, _ -> aux (i + 1)
    | Some c, None ->
        slots.(i mod size) <- Some c;
        aux (i + 1)
    | Some c, Some d -> c = d && aux (i + 1)
  in
  aux 0

let min_instructions barcode = Seq.ints 1 |> Seq.find (fits barcode)

let () =
  let lines = parse "input.txt" in
  let barcodes = lines |> List.map barcode_of_line in
  let ans =
    List.fold_left
      (fun acc b -> acc + Option.get (min_instructions b))
      0 barcodes
  in
  Printf.printf "Part 1: %d\n" ans;

  let long_barcode = lines |> String.concat "" |> barcode_of_line in
  let ans2 = Option.get (min_instructions long_barcode) in
  Printf.printf "Part 2: %d\n" ans2
