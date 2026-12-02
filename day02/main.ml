let waypoints = "roygbv"

let parse path =
  In_channel.with_open_text path In_channel.input_all |> String.trim

let ids_of_waypoint program =
  String.to_seq program |> Seq.map (String.index waypoints) |> List.of_seq

let distance from dest =
  match (dest - from + 6) mod 6 with 0 -> 6 | _ as d -> d

let move (from, total) dest = (dest, total + distance from dest)
let travel ids = List.fold_left move (0, 0) ids |> snd
let key i = (6 - i) mod 6
let cmp_wp a b = compare (key a) (key b)
let rearrange ids = List.sort cmp_wp ids

let () =
  let ids = parse "input.txt" |> ids_of_waypoint in
  Printf.printf "Part 1: %d\n" (ids |> travel);
  Printf.printf "Part 2: %d\n" (ids |> rearrange |> travel)
